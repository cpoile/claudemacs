;;; claudemacs-images.el --- Windows Codex image previews -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'claudemacs-terminal)

(declare-function claudemacs--get-current-session-buffer "claudemacs")
(declare-function claudemacs--windows-tramp-target "claudemacs" (tool))
(defvar claudemacs--cwd)
(defvar claudemacs--tool)

;; The relay writes one atomic, bounded snapshot in a private local directory.
;; No transcript, terminal escape sequences or remote shell output are parsed here.
(defvar-local claudemacs--images-dir nil)
(defvar-local claudemacs--images-timer nil)
(defvar-local claudemacs--images-revision nil)
(defvar-local claudemacs--images-pending nil)
(defvar-local claudemacs--images-paths nil)
(defvar-local claudemacs--images-buffer nil)
(defvar-local claudemacs--images-badge nil)

;; Preview-buffer state.
(defvar-local claudemacs--images-owner nil)
(defvar-local claudemacs--images-path nil)
(defvar-local claudemacs--images-request nil)
(defvar-local claudemacs--images-process nil)
(defvar-local claudemacs--images-delay nil)
(defvar-local claudemacs--images-cache nil)
(defvar-local claudemacs--images-full nil)

(defvar claudemacs-images-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "n") #'claudemacs-images-next)
    (define-key map (kbd "p") #'claudemacs-images-previous)
    (define-key map (kbd "g") #'claudemacs-images-refresh)
    (define-key map (kbd "RET") #'claudemacs-images-toggle-size)
    map))

(define-derived-mode claudemacs-images-mode special-mode "Codex PNG"
  "Browse this session's project images, newest first."
  ;; Otherwise erased image properties keep all previous PNGs alive.
  (buffer-disable-undo)
  (add-hook 'kill-buffer-hook #'claudemacs--images-cancel nil t)
  (setq-local truncate-lines t))

(defun claudemacs--images-cancel ()
  "Discard any pending preview read."
  (setq claudemacs--images-request nil)
  (when claudemacs--images-delay
    (cancel-timer claudemacs--images-delay)
    (setq claudemacs--images-delay nil))
  (when (and claudemacs--images-process (process-live-p claudemacs--images-process))
    (delete-process claudemacs--images-process))
  (setq claudemacs--images-process nil))

(defun claudemacs--images-remember (path bytes)
  "Keep up to eight recently viewed PNGs and at most 16 MiB per gallery."
  (let ((space (* 16 1024 1024)))
    (setq claudemacs--images-cache
          (cl-loop for pair in (cons (cons path bytes)
                                    (assoc-delete-all path claudemacs--images-cache))
                   repeat 8
                   while (>= (cl-decf space (length (cdr pair))) 0)
                   collect pair))))

(defun claudemacs--images-render (buffer request bytes &optional failure)
  "Render BYTES only if BUFFER still wants REQUEST."
  (when (and (buffer-live-p buffer)
             (eq request (buffer-local-value 'claudemacs--images-request buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (win (get-buffer-window buffer t)))
        (erase-buffer)
        (condition-case err
            (progn
              (when failure (user-error "%s" failure))
              (unless (and bytes (<= 24 (length bytes) (* 8 1024 1024))
                           (string-prefix-p "\211PNG\r\n\032\n\000\000\000\015IHDR" bytes)
                           ;; Check dimensions before decoding compressed image data.
                           (let ((size (lambda (offset)
                                         (cl-loop with n = 0 for i from offset below (+ offset 4)
                                                  do (setq n (+ (* n 256) (aref bytes i)))
                                                  finally return n))))
                             (<= 1 (* (funcall size 16) (funcall size 20)) 24000000)))
                (user-error "PNG missing, outside project, invalid, or over 8 MiB / 24 MP"))
              (claudemacs--images-remember claudemacs--images-path bytes)
              (insert-image
               (apply #'create-image bytes 'png t
                      (when (and win (not claudemacs--images-full))
                        (list :max-width (max 1 (- (window-body-width win t) 10))
                              :max-height (max 1 (- (window-body-height win t) 10)))))))
          (error (insert (error-message-string err) "\nPress g to retry.")))
        (goto-char (point-min))
        (when win (set-window-hscroll win 0) (set-window-start win (point-min)))))))

(defconst claudemacs--images-read-command
  ;; Only positional parameters contain input. Resolve symlinks on the source
  ;; host, then bound the read even if the file grows during transfer.
  "set -eu
d=$(pwd -P)
f=$(realpath \"./$1\")
case \"$f\" in
  \"$d\"/*) test -f \"$f\" && exec head -c 8388609 \"$f\" ;;
  *) exit 1 ;;
esac")

(defun claudemacs--images-ssh-command (root)
  "Use the relay's noninteractive SSH alias for a binary read in ROOT."
  (let* ((tool (buffer-local-value 'claudemacs--tool claudemacs--images-owner))
         (default-directory root)
         (host (car (claudemacs--windows-tramp-target tool))))
    (unless (and (stringp host) (string-match-p "\\`[[:alnum:]_][-[:alnum:]_.]*\\'" host))
      (user-error "No Windows SSH target for this session"))
    ;; Keep both paths out of the shell command. MSYS Bash receives them
    ;; as two data lines on stdin, even for names with spaces or quotes.
    (list "ssh" "-T" "-o" "BatchMode=yes" "-o" "ConnectTimeout=6" host
          (concat "IFS= read -r root && IFS= read -r file && cd -- \"$root\" && sh -c '"
                  claudemacs--images-read-command "' sh \"$file\""))))

(defun claudemacs--images-finish (preview request process)
  "Release PROCESS and deliver its output only to the current REQUEST."
  (let ((data (process-buffer process)))
    (when-let* ((timer (process-get process 'timeout))) (cancel-timer timer))
    (when (buffer-live-p data)
      (unwind-protect
          (claudemacs--images-render
           preview request
           (and (zerop (process-exit-status process)) (with-current-buffer data (buffer-string)))
           (cond ((process-get process 'timed-out) "Image download timed out")
                 ((= 127 (process-exit-status process)) "Check sh, realpath and head on the Windows SSH host")
                 ((= 255 (process-exit-status process)) "SSH connection failed")))
        (kill-buffer data)))))

(defun claudemacs--images-download (preview request root path)
  "Start a local SSH process only if PREVIEW still wants REQUEST."
  (when (and (buffer-live-p preview)
             (eq request (buffer-local-value 'claudemacs--images-request preview)))
    (with-current-buffer preview
      ;; TRAMP process creation can synchronously wait for the remote shell.
      ;; Keep both process creation and cancellation local.
      (setq claudemacs--images-delay nil)
      (let ((default-directory (expand-file-name "~/"))
            (data (generate-new-buffer " *claudemacs-png*"))
            stderr
            (inhibit-read-only t))
        (with-current-buffer data (set-buffer-multibyte nil))
        (condition-case err
            (let ((dir (file-remote-p root 'localname)))
              (unless (and (stringp dir) (string-prefix-p "/" dir)
                           (not (string-match-p "[[:cntrl:]]" (concat dir path))))
                (user-error "Invalid Windows project or image path"))
              ;; Keep SSH diagnostics out of the binary image stream.
              (setq stderr (make-pipe-process :name "claudemacs-image-errors"
                                              :filter #'ignore :noquery t)
                    claudemacs--images-process
                    (make-process
                     :name "claudemacs-png" :buffer data :noquery t
                     :coding 'binary :connection-type 'pipe :stderr stderr
                     :command (claudemacs--images-ssh-command root)
                     :sentinel
                     (lambda (p _event)
                       (when (memq (process-status p) '(exit signal failed))
                         (when (process-live-p stderr) (delete-process stderr))
                         (claudemacs--images-finish preview request p)))))
              (process-put claudemacs--images-process 'timeout
                           (run-at-time 15 nil
                                        (lambda (p)
                                          (when (process-live-p p)
                                            (process-put p 'timed-out t)
                                            (delete-process p)))
                                        claudemacs--images-process))
              (process-send-string claudemacs--images-process
                                   (encode-coding-string (concat dir "\n" path "\n") 'utf-8-unix)))
          (error
           (claudemacs--images-cancel)
           (when (and stderr (process-live-p stderr)) (delete-process stderr))
           (when (buffer-live-p data) (kill-buffer data))
           (erase-buffer)
           (insert (error-message-string err))))))))

(defun claudemacs--images-fetch (root path)
  "Display cached PATH immediately, or coalesce rapid navigation before reading."
  (claudemacs--images-cancel)
  (let ((request (list path))
        (cached (cdr (assoc path claudemacs--images-cache)))
        (inhibit-read-only t))
    (setq claudemacs--images-path path claudemacs--images-request request)
    (if cached
        (claudemacs--images-render (current-buffer) request cached)
      (erase-buffer)
      (insert "Loading " path "…")
      (setq claudemacs--images-delay
            (run-at-time 0.075 nil #'claudemacs--images-download
                         (current-buffer) request root path)))))

(defun claudemacs--images-show (session index &optional select)
  "Display image INDEX for SESSION, selecting the window only on explicit SELECT."
  (with-current-buffer session
    (unless claudemacs--images-paths (user-error "No project PNGs in this session"))
    (setq claudemacs--images-pending nil)
    (unless (buffer-live-p claudemacs--images-buffer)
      (let ((default-directory (expand-file-name "~/")))
        (setq claudemacs--images-buffer
              (generate-new-buffer (format "*Images %s*" (buffer-name))))
        (with-current-buffer claudemacs--images-buffer
          (claudemacs-images-mode)
          (setq claudemacs--images-owner session))))
    (let* ((root claudemacs--cwd)
           (count (length claudemacs--images-paths))
           (index (mod index count))
           (path (nth index claudemacs--images-paths))
           (window (or (get-buffer-window claudemacs--images-buffer)
                       (display-buffer-in-side-window
                        claudemacs--images-buffer
                        '((side . right) (slot . 1) (window-width . 0.36))))))
      (when (window-live-p window)
        (when select (select-window window))
        (with-current-buffer (window-buffer window)
          (setq header-line-format
                (list (format " %d/%d  n/p browse  RET size  q close   " (1+ index) count)
                      '(:eval (replace-regexp-in-string "%" "%%" claudemacs--images-path))))
          (claudemacs--images-fetch root path))))))

(defun claudemacs--images-session ()
  "Return the relevant session only when it has images to browse."
  (let ((session (or claudemacs--images-owner (claudemacs--get-current-session-buffer))))
    (and (buffer-live-p session)
         (buffer-local-value 'claudemacs--images-paths session)
         session)))

(defun claudemacs-images-next (&optional delta)
  "Move DELTA places through this session's images."
  (interactive "p")
  (let* ((paths (buffer-local-value 'claudemacs--images-paths claudemacs--images-owner))
         (index (cl-position claudemacs--images-path paths :test #'equal)))
    (claudemacs--images-show claudemacs--images-owner (+ (or index 0) (or delta 1)) t)))

(defun claudemacs-images-previous ()
  "Show the previous image."
  (interactive)
  (claudemacs-images-next -1))

(defun claudemacs-images-refresh ()
  "Read the displayed image again."
  (interactive)
  (setq claudemacs--images-cache
        (assoc-delete-all claudemacs--images-path claudemacs--images-cache))
  (claudemacs-images-next 0))

(defun claudemacs-images-toggle-size ()
  "Toggle between fit and natural size."
  (interactive)
  (setq claudemacs--images-full (not claudemacs--images-full))
  (claudemacs-images-next 0))

(defun claudemacs--images-click (event)
  "Open the gallery for the terminal clicked in EVENT."
  (interactive "e")
  (claudemacs--images-show (window-buffer (posn-window (event-start event))) 0 t))

(defvar claudemacs--images-badge-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'claudemacs--images-click)
    map))

(put 'claudemacs--images-badge 'risky-local-variable t)

(defun claudemacs--images-accept (snapshot)
  "Install a relay SNAPSHOT in the current terminal."
  (let ((paths (alist-get 'paths snapshot))
        (revision (alist-get 'revision snapshot)))
    (unless (and (integerp revision) (listp paths) (<= (length paths) 64)
                 (cl-every (lambda (path)
                             (and (stringp path) (<= (length path) 1024)
                                  (not (string-match-p "[[:cntrl:]:\\\\]" path))
                                  (not (string-prefix-p "/" path))
                                  (not (member ".." (split-string path "/")))
                                  (string-suffix-p ".png" path t))) paths))
      (error "Invalid Codex image list"))
    (unless (equal revision claudemacs--images-revision)
      (when (buffer-live-p claudemacs--images-buffer)
        (with-current-buffer claudemacs--images-buffer
          (claudemacs--images-cancel)
          (setq claudemacs--images-cache nil)))
      (setq claudemacs--images-pending (and paths t)
            claudemacs--images-revision revision))
    (setq claudemacs--images-paths paths
          claudemacs--images-badge
          (when paths
            (propertize (format " [Images %d] " (length paths))
                        'help-echo "mouse-1: Browse Codex images"
                        'local-map claudemacs--images-badge-map 'mouse-face 'mode-line-highlight)))
    (when (and (not paths) (buffer-live-p claudemacs--images-buffer))
      (kill-buffer claudemacs--images-buffer))
    (force-mode-line-update)))

(defun claudemacs--images-stop ()
  "Release this session's local image resources."
  (when claudemacs--images-timer (cancel-timer claudemacs--images-timer))
  (when claudemacs--images-dir
    (ignore-errors (delete-directory claudemacs--images-dir t)))
  (when (buffer-live-p claudemacs--images-buffer) (kill-buffer claudemacs--images-buffer))
  (setq claudemacs--images-timer nil claudemacs--images-dir nil
        claudemacs--images-badge nil claudemacs--images-paths nil
        claudemacs--images-pending nil claudemacs--images-revision nil))

(defun claudemacs--images-poll (session)
  "Drain the local manifest for SESSION. Never switch workspaces to show it."
  (when (buffer-live-p session)
    (with-current-buffer session
      (if (not (claudemacs--terminal-live-p))
          (claudemacs--images-stop)
        (let* ((dir claudemacs--images-dir)
               (file (expand-file-name "images.json" dir)))
          (when (file-exists-p file)
            (let ((claimed (expand-file-name "reading.json" dir)))
              (rename-file file claimed t)
              (unwind-protect
                  (claudemacs--images-accept
                   (with-temp-buffer
                     (insert-file-contents claimed)
                     (if (fboundp 'json-parse-buffer)
                         (json-parse-buffer :object-type 'alist :array-type 'list)
                       (let ((json-object-type 'alist) (json-array-type 'list)
                             (json-key-type 'symbol))
                         (json-read)))))
                (delete-file claimed)))))
        (when (and claudemacs--images-pending (display-graphic-p)
                   (not (active-minibuffer-window)) (get-buffer-window session))
          (setq claudemacs--images-pending nil)
          (claudemacs--images-show session 0))))))

(defun claudemacs--images-start (directory)
  "Watch DIRECTORY for images in this Windows Codex session."
  (claudemacs--images-stop)
  (setq-local claudemacs--images-dir directory)
  (unless (and (listp mode-line-format) (memq 'claudemacs--images-badge mode-line-format))
    (setq-local mode-line-format (list "" 'claudemacs--images-badge mode-line-format)))
  (add-hook 'kill-buffer-hook #'claudemacs--images-stop nil t)
  (add-hook 'change-major-mode-hook #'claudemacs--images-stop nil t)
  (setq-local claudemacs--images-timer
              (run-at-time 0 0.75 #'claudemacs--images-poll (current-buffer))))

(defun claudemacs--images-cleanup ()
  "Remove all private image manifests when exiting Emacs."
  (dolist (buffer (buffer-list))
    (when (and (buffer-live-p buffer) (buffer-local-value 'claudemacs--images-dir buffer))
      (with-current-buffer buffer (claudemacs--images-stop)))))

(add-hook 'kill-emacs-hook #'claudemacs--images-cleanup)

(provide 'claudemacs-images)
;;; claudemacs-images.el ends here
