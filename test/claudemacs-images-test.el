;;; claudemacs-images-test.el --- Remote Codex preview regressions -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'ert)
(require 'cl-lib)
(require 'claudemacs)
(require 'claudemacs-images)

(ert-deftest claudemacs-images-lazy-loading ()
  "A fresh Emacs can use Claudemacs without loading the gallery."
  (with-temp-buffer
    (let ((status
           (call-process
            (expand-file-name invocation-name invocation-directory) nil '(t t) nil
            "-Q" "--batch" "-L" (file-name-directory (locate-library "claudemacs"))
            "-l" "claudemacs" "--eval"
            (prin1-to-string
             '(progn
                (cl-assert (commandp 'claudemacs-images))
                (cl-assert (not (claudemacs--images-available-p)))
                (cl-assert (not (featurep 'claudemacs-images)))
                (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                          ((symbol-function 'image-type-available-p) (lambda (_) t)))
                  (let ((dir (claudemacs--prepare-images)))
                    (unwind-protect
                        (cl-assert (and dir (featurep 'claudemacs-images)))
                      (when dir (delete-directory dir))))))))))
      (unless (equal status 0) (ert-fail (buffer-string))))))

(ert-deftest claudemacs-images-context-menu ()
  "Only a session with a gallery should offer the uppercase I action."
  (let* ((entry (transient-get-suffix 'claudemacs-transient-menu "I"))
         (predicate (plist-get (cdr entry) :if)))
    (should (eq (plist-get (cdr entry) :command) 'claudemacs-images))
    (should (eq predicate 'claudemacs--images-available-p))
    (with-temp-buffer
      (let ((session (current-buffer)))
        (cl-letf (((symbol-function 'claudemacs--get-current-session-buffer)
                   (lambda () session))
                  ((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
          (should-not (funcall predicate))
          (setq claudemacs--images-paths '("one.png"))
          (should (eq session (funcall predicate)))
          (cl-letf (((symbol-function 'claudemacs--get-current-session-buffer)
                     (lambda () (error "Project unavailable"))))
            (should-not (funcall predicate)))
          (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
            (should-not (funcall predicate)))
          (with-temp-buffer
            (setq claudemacs--images-owner session)
            (should (eq session (funcall predicate)))))))))

(ert-deftest claudemacs-images-live-and-replay ()
  (save-window-excursion
    (with-temp-buffer
      (let* ((session (current-buffer))
             (dir (make-temp-file "claudemacs-preview-test" t))
             (file (expand-file-name "images.json" dir))
             (original (selected-window))
             (old-mode-line mode-line-format)
             preview requested)
        (set-window-buffer original session)
        (setq-local claudemacs--cwd "/ssh:files:/d/game/")
        (cl-letf (((symbol-function 'claudemacs--terminal-live-p) (lambda () t))
                  ((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                  ((symbol-function 'claudemacs--images-fetch)
                   (lambda (root path)
                     (should (equal root "/ssh:files:/d/game/"))
                     (setq claudemacs--images-path path)
                     (push path requested))))
          (claudemacs--images-start dir)
          (cancel-timer claudemacs--images-timer)
          (with-temp-file file
            (insert "{\"revision\":1,\"paths\":[\"a.png\",\"b.png\"]}"))
          (claudemacs--images-poll session)
          (should (eq original (selected-window)))
          (should (eq old-mode-line (car (last mode-line-format))))
          (should (string-match-p "Images 2" claudemacs--images-badge))
          (should (equal requested '("a.png")))
          (setq preview claudemacs--images-buffer)
          (should (get-buffer-window preview))
          (with-current-buffer preview
            (claudemacs-images-next 1)
            (should (eq preview (window-buffer (selected-window))))
            (should (equal claudemacs--images-path "b.png"))
            (claudemacs-images-previous)
            (should (equal claudemacs--images-path "a.png"))
            (quit-window))
          (should-not (get-buffer-window preview))
          ;; Older pages extend the list without reopening a dismissed preview.
          (with-temp-file file
            (insert "{\"revision\":1,\"paths\":[\"a.png\",\"b.png\",\"c.png\"]}"))
          (claudemacs--images-poll session)
          (should-not (get-buffer-window preview))
          (should (equal requested '("a.png" "b.png" "a.png")))
          (claudemacs--images-stop)
          (should-not (buffer-live-p preview))
          (should-not (file-exists-p dir)))))))

(ert-deftest claudemacs-images-hidden-session-and-late-results ()
  (with-temp-buffer
    (let* ((session (current-buffer))
           (dir (make-temp-file "claudemacs-preview-test" t))
           (file (expand-file-name "images.json" dir)))
      (claudemacs--images-start dir)
      (with-temp-file file (insert "{\"revision\":2,\"paths\":[\"hidden.png\"]}"))
      (cl-letf (((symbol-function 'claudemacs--terminal-live-p) (lambda () t)))
        (claudemacs--images-poll session))
      (should claudemacs--images-pending)
      (should-not claudemacs--images-buffer)
      (cl-letf (((symbol-function 'claudemacs--terminal-live-p) (lambda () nil)))
        (claudemacs--images-poll session))
      (should-not (file-exists-p dir))
      (should-not claudemacs--images-timer)
      (insert "newer")
      (claudemacs--images-render session '(stale) nil)
      (should (equal (buffer-string) "newer")))))

(ert-deftest claudemacs-images-boundaries ()
  (with-temp-buffer
    (dolist (name '("/etc/test.png" "../outside.png" "C:/bad.png" "x\\y.png"
                    "foo/../bar.png" "file.jpg" "foo\n.png"))
      (should-error (claudemacs--images-accept `((paths ,name) (revision . 1)))))
    (should-not claudemacs--images-paths)
    (setq claudemacs--images-request '(current))
    (claudemacs--images-render (current-buffer) claudemacs--images-request "not a PNG")
    (should (string-match-p "invalid" (buffer-string)))))

(ert-deftest claudemacs-images-project-symlink ()
  (skip-unless (and (memq system-type '(darwin gnu/linux)) (executable-find "realpath")))
  (let* ((outside (make-temp-file "outside" nil ".png" "outside"))
         (default-directory (file-name-as-directory (make-temp-file "project" t))))
    (unwind-protect
        (with-temp-buffer
          (make-symbolic-link outside "link.png")
          (should-not (zerop (call-process "sh" nil t nil "-c"
                                           claudemacs--images-read-command "sh" "link.png")))
          (should (equal (buffer-string) ""))
          (with-temp-file "a b.png" (insert "inside"))
          (should (zerop (call-process "sh" nil t nil "-c"
                                       claudemacs--images-read-command "sh" "a b.png")))
          (should (equal (buffer-string) "inside")))
      (delete-file outside)
      (delete-directory default-directory t))))

(ert-deftest claudemacs-images-rapid-navigation ()
  "A burst of n/p schedules just the final image without opening a connection."
  (with-temp-buffer
    (claudemacs-images-mode)
    (should (eq buffer-undo-list t))
    (let (calls)
      (cl-letf (((symbol-function 'claudemacs--images-download)
                 (lambda (_buffer _request _root path) (push path calls))))
        (dotimes (i 50)
          (claudemacs--images-fetch "/ssh:files:/d/game/" (format "%d.png" i)))
        (should-not calls)
        (sit-for 0.2)
        (should (equal calls '("49.png")))))))

(ert-deftest claudemacs-images-cache-and-refresh ()
  (with-temp-buffer
    (claudemacs-images-mode)
    (let ((preview (current-buffer)) shown)
      (dotimes (i 12)
        (claudemacs--images-remember (format "%d.png" i) "data"))
      (should (= 8 (length claudemacs--images-cache)))
      (should-not (assoc "0.png" claudemacs--images-cache))
      (cl-letf (((symbol-function 'claudemacs--images-render)
                 (lambda (_buffer _request bytes) (push bytes shown)))
                ((symbol-function 'claudemacs-images-next)
                 (lambda (_delta) (claudemacs--images-fetch "/ssh:files:/d/" "11.png"))))
        (claudemacs-images-next 0)
        (claudemacs-images-toggle-size)
        (should (equal shown '("data" "data")))
        (should-not claudemacs--images-delay)
        (claudemacs-images-refresh)
        (should (timerp claudemacs--images-delay))
        (should-not (assoc "11.png" claudemacs--images-cache))
        (with-temp-buffer
          (setq claudemacs--images-buffer preview)
          (claudemacs--images-accept '((revision . 4) (paths "new.png"))))
        (should-not claudemacs--images-delay)
        (should-not claudemacs--images-cache)))))

(ert-deftest claudemacs-images-ssh-read-is-local-and-literal ()
  "Exercise the remote shell script locally, with a warning on stderr."
  (skip-unless (and (memq system-type '(darwin gnu/linux)) (executable-find "realpath")))
  (let* ((root (make-temp-file "gallery's project " t))
         (remote (concat "/ssh:files:" root))
         (name "art $(false) 'x' ü.png")
         (claudemacs-codex-windows-tramp '(("/ssh:files:" "host" (codex :home "D:/work"))))
         (original (symbol-function 'claudemacs--images-ssh-command))
         received)
    (unwind-protect
        (with-temp-buffer
          (claudemacs-images-mode)
          (setq-local claudemacs--images-owner (current-buffer) claudemacs--tool 'codex)
          (with-temp-file (expand-file-name name root) (insert "test-data"))
          (cl-letf (((symbol-function 'claudemacs--images-ssh-command)
                     (lambda (dir)
                       (should-not (file-remote-p default-directory))
                       (let ((command (funcall original dir)))
                         (should (member "host" command))
                         (should-not (string-match-p (regexp-quote name) (car (last command))))
                         (list "sh" "-c" (concat "echo warning >&2; " (car (last command)))))))
                    ((symbol-function 'claudemacs--images-render)
                     (lambda (_buffer _request bytes &optional _error) (setq received bytes))))
            (setq claudemacs--images-request (list name))
            (claudemacs--images-download (current-buffer) claudemacs--images-request remote name)
            (let ((end (+ (float-time) 3)))
              (while (and (not received) (< (float-time) end))
                (accept-process-output nil 0.02)))
            (should (equal received "test-data"))))
      (delete-directory root t))))

(ert-deftest claudemacs-images-cancel-in-flight ()
  (skip-unless (executable-find "sleep"))
  (with-temp-buffer
    (claudemacs-images-mode)
    (setq claudemacs--images-request (list 'old))
    (cl-letf (((symbol-function 'claudemacs--images-ssh-command)
               (lambda (_) '("sleep" "10"))))
      (claudemacs--images-download (current-buffer) '(old) "/ssh:files:/d/" "old.png")
      ;; A distinct request for the same path cannot start the read.
      (should-not claudemacs--images-process)
      (claudemacs--images-download (current-buffer) claudemacs--images-request
                                   "/ssh:files:/d/" "old.png")
      (let* ((proc claudemacs--images-process)
             (data (process-buffer proc))
             (timer (process-get proc 'timeout)))
        (should (process-live-p proc))
        (claudemacs--images-fetch "/ssh:files:/d/" "next.png")
        (should-not (process-live-p proc))
        (should-not (buffer-live-p data))
        (should-not (memq timer timer-list))
        (should (string-match-p "Loading next.png" (buffer-string)))
        ;; Temporary buffers inhibit kill-buffer hooks.
        (claudemacs--images-cancel)
        (should-not claudemacs--images-delay)))))

(provide 'claudemacs-images-test)
;;; claudemacs-images-test.el ends here
