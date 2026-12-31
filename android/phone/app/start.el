;;; start.el --- Org Phone entry -*- lexical-binding: t; -*-
(defconst phone-root (expand-file-name "~/phone/"))
(defconst phone-notes (expand-file-name "~/notes/"))
(defun phone-read (file)
  (when (file-readable-p file)
    (with-temp-buffer (insert-file-contents file) (string-trim (buffer-string)))))
(defun phone-write (file content)
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region content nil file nil 'silent)))
(defconst phone-test-p (file-exists-p "~/phone/bench.el"))
(defconst phone-profile (or (and phone-test-p (phone-read "~/profile")) "mobile"))
(defvar phone-start (float-time))
(setq warning-minimum-level :error)
(setq inhibit-startup-screen t inhibit-startup-message t initial-scratch-message nil
      initial-major-mode 'fundamental-mode ring-bell-function #'ignore
      use-dialog-box nil use-file-dialog nil
      make-backup-files t backup-directory-alist '(("." . "~/.emacs.d/backups/"))
      enable-local-variables :safe enable-local-eval nil
      large-file-warning-threshold nil)
(menu-bar-mode -1)
(tool-bar-mode -1)
(when (fboundp 'modifier-bar-mode) (modifier-bar-mode -1))
(scroll-bar-mode -1)
(require 'org)
(add-to-list 'load-path (expand-file-name "packages" phone-root))
(defun phone-load (name) (load (expand-file-name name phone-root) nil t))
(defun phone-diagnostic (err)
  (when phone-test-p (phone-write "~/failure" (format "%S" err)))
  (message "Org Phone: %s" (error-message-string err)))
(defun phone-open ()
  (condition-case err
      (progn
        (unless (string= phone-profile "minimal") (phone-load "mobile.el"))
        (find-file (expand-file-name "info.org" phone-notes))
        (delete-other-windows)
        (redisplay t)
        (message nil)
        (when (fboundp 'phone-state) (phone-state))
        (when phone-test-p
          (phone-write "~/started" (format "%s %s %s %.1f %s" emacs-version system-type phone-profile
                                          (* 1000 (- (float-time) phone-start))
                                          (fboundp 'inotify-add-watch)))
          (when (file-exists-p "~/measure") (phone-load "bench.el"))))
    (error (phone-diagnostic err))))
(add-hook 'emacs-startup-hook #'phone-open 90)
