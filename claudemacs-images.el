;;; claudemacs-images.el --- Windows Codex image previews -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'claudemacs-terminal)

(declare-function claudemacs--get-current-session-buffer "claudemacs")
(defvar claudemacs--cwd)

(defcustom claudemacs-codex-image-previews t
  "Automatically show project PNGs reported by new Windows Codex relays."
  :type 'boolean :group 'claudemacs)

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
  (add-hook 'kill-buffer-hook #'claudemacs--images-cancel nil t)
  (setq-local truncate-lines t))

(defun claudemacs--images-cancel ()
  "Discard any pending preview read."
  (setq claudemacs--images-request nil)
  (when (and claudemacs--images-process (process-live-p claudemacs--images-process))
    (delete-process claudemacs--images-process))
  (setq claudemacs--images-process nil))

(defun claudemacs--images-render (buffer request bytes)
  "Render BYTES only if BUFFER still wants REQUEST."
  (when (and (buffer-live-p buffer)
             (eq request (buffer-local-value 'claudemacs--images-request buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (win (get-buffer-window buffer t)))
        (erase-buffer)
        (condition-case err
            (progn
              (unless (and bytes (<= 24 (length bytes) (* 8 1024 1024))
                           (string-prefix-p "\211PNG\r\n\032\n\000\000\000\015IHDR" bytes)
                           ;; Check dimensions before decoding compressed image data.
                           (let ((size (lambda (offset)
                                         (cl-loop with n = 0 for i from offset below (+ offset 4)
                                                  do (setq n (+ (* n 256) (aref bytes i)))
                                                  finally return n))))
                             (<= 1 (* (funcall size 16) (funcall size 20)) 24000000)))
                (user-error "PNG missing, outside project, invalid, or over 8 MiB / 24 MP"))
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

(defun claudemacs--images-fetch (root path)
  "Read PATH asynchronously from the session's TRAMP ROOT."
  (claudemacs--images-cancel)
  (let ((default-directory root)
        (preview (current-buffer))
        (request (list path))
        (inhibit-read-only t))
    (setq claudemacs--images-path path claudemacs--images-request request)
    (erase-buffer)
    (insert "Loading " path "…")
    (let ((data (generate-new-buffer " *claudemacs-png*")))
      (with-current-buffer data (set-buffer-multibyte nil))
      (condition-case err
          (setq claudemacs--images-process
                (make-process
                 :name "claudemacs-png" :buffer data :noquery t :file-handler t
                 :coding 'binary :connection-type 'pipe
                 :command (list "sh" "-c" claudemacs--images-read-command "sh" path)
                 :sentinel
                 (lambda (process _event)
                   (when (and (memq (process-status process) '(exit signal failed))
                              (buffer-live-p data))
                     (unwind-protect
                         (claudemacs--images-render
                          preview request (and (zerop (process-exit-status process))
                                               (with-current-buffer data (buffer-string))))
                       (kill-buffer data))))))
        (error (kill-buffer data) (erase-buffer) (insert (error-message-string err)))))))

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
           (window (display-buffer-in-side-window
                    claudemacs--images-buffer
                    '((side . right) (slot . 1) (window-width . 0.36)))))
      (when (window-live-p window)
        (when select (select-window window))
        (with-current-buffer (window-buffer window)
          (setq header-line-format
                (list (format " %d/%d  n/p browse  RET size  q close   " (1+ index) count)
                      '(:eval (replace-regexp-in-string "%" "%%" claudemacs--images-path))))
          (claudemacs--images-fetch root path))))))

(defun claudemacs-images ()
  "Open the latest Codex image for this session."
  (interactive)
  (let ((session (or claudemacs--images-owner (claudemacs--get-current-session-buffer))))
    (unless (buffer-live-p session) (user-error "No Claudemacs session"))
    (claudemacs--images-show session 0 t)))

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
  (claudemacs-images-next 0))

(defun claudemacs-images-toggle-size ()
  "Toggle between fit and natural size."
  (interactive)
  (setq claudemacs--images-full (not claudemacs--images-full))
  (claudemacs-images-refresh))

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
                     (json-parse-buffer :object-type 'alist :array-type 'list)))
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
