;;; early.el --- Android entry point -*- lexical-binding: t; -*-
(defvar phone-start (float-time))
(defvar phone-debug (file-exists-p "~/phone/bench.el"))
(defun phone-trace (msg)
  (when phone-debug (write-region (concat msg "\n") nil "~/boot.log" t 'silent)))
(phone-trace "early")
(setq touch-screen-enable-hscroll nil)
(if (and phone-debug (file-exists-p "~/profile")
         (with-temp-buffer (insert-file-contents "~/profile") (looking-at "minimal")))
    (load "~/phone/start.el" nil t)
  (dolist (dir '("cache" "state" "etc"))
    (make-directory (expand-file-name dir "~/.emacs.d/.local/") t))
  (dolist (fn '(my/apply-theme my/android-keybar-install my/android-keybar-schedule-visibility
                my/android-keybar-apply-theme my/android-keybar-resize
                my/android-keybar-keyboard-request))
    (advice-add fn :override #'ignore))
  (when phone-debug
    (advice-add 'display-warning :before
                (lambda (type text &rest _)
                  (unless (and (listp type) (memq 'missing-lexbind-cookie type))
                    (phone-trace (format "%s %s" type text))))))
  (condition-case err
      (progn (load "~/.emacs.d/doom-early.el" nil t)
             (advice-add 'doom-startup :around
                         (lambda (f &rest args)
                           (phone-trace "doom-startup")
                           (condition-case failure
                               (prog1 (apply f args) (phone-trace "config loaded"))
                             (error (phone-trace (format "%S" failure))
                                    (signal (car failure) (cdr failure)))))))
    (error (phone-trace (format "%S" err)) (signal (car err) (cdr err)))))
