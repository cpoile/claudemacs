;;; claudemacs-images-test.el --- Remote Codex preview regressions -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'ert)
(require 'cl-lib)
(require 'claudemacs)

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

(provide 'claudemacs-images-test)
;;; claudemacs-images-test.el ends here
