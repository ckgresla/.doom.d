;;; android-config-test.el --- Android configuration regressions -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -l tests/android-config-test.el
(require 'ert)
(require 'cl-lib)
(require 'touch-screen)
(require 'org)

(defvar jit-lock-defer-time)
(defconst android-config-test-directory
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

(defun android-config-test-single-form (file predicate)
  "Read the unique top-level form matching PREDICATE from config FILE."
  (let (matches)
    (with-temp-buffer
      (insert-file-contents (expand-file-name file android-config-test-directory))
      (goto-char (point-min))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (funcall predicate form)
                (push form matches))))
        (end-of-file nil)))
    (should (= (length matches) 1))
    (car matches)))

(defun android-config-test-apply-fontification-setting ()
  "Evaluate the real platform gate and setting without loading Doom modules."
  (let ((gate (android-config-test-single-form
               "config.el"
               (lambda (form)
                 (and (eq (car-safe form) 'when)
                      (member '(load! "+android") (cddr form))))))
        (setting (android-config-test-single-form
                  "+android.el"
                  (lambda (form)
                    (and (eq (car-safe form) 'setq)
                         (eq (cadr form)
                             'redisplay-skip-fontification-on-input)))))
        (loads 0))
    (cl-letf (((symbol-function 'load!)
               (lambda (name &rest _)
                 (should (equal name "+android"))
                 (cl-incf loads)
                 (eval setting t)))
              ;; Do not mistake a test machine's filesystem for an Android app.
              ((symbol-function 'file-directory-p) (lambda (&rest _) nil)))
      (eval gate t))
    loads))

(ert-deftest android-config-fontifies-on-input ()
  (let ((system-type 'android)
        (redisplay-skip-fontification-on-input t))
    (should (= (android-config-test-apply-fontification-setting) 1))
    (should-not redisplay-skip-fontification-on-input)))

(ert-deftest android-config-desktop-fontification-setting-untouched ()
  (dolist (platform '(darwin gnu/linux))
    (let ((system-type platform)
          (redisplay-skip-fontification-on-input t))
      (should (= (android-config-test-apply-fontification-setting) 0))
      (should redisplay-skip-fontification-on-input))))

(ert-deftest android-config-fontification-setting-is-idempotent ()
  (let ((system-type 'android)
        (redisplay-skip-fontification-on-input t))
    (dotimes (_ 2)
      (should (= (android-config-test-apply-fontification-setting) 1))
      (should-not redisplay-skip-fontification-on-input))))

(ert-deftest android-config-keeps-other-scrolling-and-jit-settings ()
  (dolist (fast-scroll '(nil t))
    (dolist (defer-time '(nil 0.25))
      (let ((system-type 'android)
            (redisplay-skip-fontification-on-input t)
            (fast-but-imprecise-scrolling fast-scroll)
            (jit-lock-defer-time defer-time))
        (should (= (android-config-test-apply-fontification-setting) 1))
        (should-not redisplay-skip-fontification-on-input)
        (should (eq fast-but-imprecise-scrolling fast-scroll))
        (should (equal jit-lock-defer-time defer-time))))))

(defun android-config-test-install-org-defaults ()
  "Register the Android Org setup without loading the rest of Doom."
  (eval (android-config-test-single-form
         "+android.el"
         (lambda (form) (and (eq (car-safe form) 'defun)
                             (eq (cadr form) 'my/android-org-writing-defaults)))))
  (eval (android-config-test-single-form
         "+android.el"
         (lambda (form)
           (and (eq (car-safe form) 'add-hook)
                (equal (nth 2 form) '(function my/android-org-writing-defaults)))))))

(ert-deftest android-config-org-precision-touch-dispatch ()
  (let ((org-mode-hook nil)
        (global-value (default-value 'touch-screen-precision-scroll))
        (touch-screen-current-tool (make-list 10 nil))
        motions)
    (android-config-test-install-org-defaults)
    (save-window-excursion
      (with-temp-buffer
        (org-mode)
        (should (local-variable-p 'touch-screen-precision-scroll))
        (should touch-screen-precision-scroll)
        (set-window-buffer (selected-window) (current-buffer))
        ;; Exercise the real touchscreen handler up to the native display.
        (cl-letf (((symbol-function 'pixel-scroll-precision-scroll-down-page)
                   (lambda (delta) (push delta motions)))
                  ((symbol-function 'pixel-scroll-precision-scroll-up-page)
                   (lambda (delta) (push (- delta) motions))))
          (dolist (delta '(1 2 7 -3 -1 -18 12))
            (touch-screen-scroll (list 'touchscreen-scroll (selected-window) 0 delta)))
          (should (equal (nreverse motions) '(1 2 7 -3 -1 -18 12))))))
    (should (eq global-value (default-value 'touch-screen-precision-scroll)))))

(ert-deftest android-config-org-soft-wrap-and-manual-fill ()
  (let ((org-mode-hook nil))
    (android-config-test-install-org-defaults)
    ;; Simulate the common 80-column setting even when registered later.
    (add-hook 'org-mode-hook (lambda () (setq-local fill-column 80) (auto-fill-mode 1)))
    (with-temp-buffer
      (org-mode)
      (should visual-line-mode)
      (should-not auto-fill-function)
      (insert (make-string 85 ?a))
      (let ((last-command-event ?\s)) (self-insert-command 1))
      (should (= (line-number-at-pos) 1))
      (call-interactively #'auto-fill-mode)
      (should auto-fill-function)
      (with-temp-buffer
        (org-mode)
        (should-not auto-fill-function))
      (should auto-fill-function)
      (call-interactively #'auto-fill-mode)
      (should-not auto-fill-function))))

(ert-deftest android-config-writing-mode-line-defaults ()
  (let ((process-environment (copy-sequence process-environment))
        (default (nth 2 (android-config-test-single-form
                         "+writing.el"
                         (lambda (form)
                           (and (eq (car-safe form) 'defcustom)
                                (eq (cadr form) 'my/writing-hide-modeline)))))))
    (setenv "DOOM_WRITING_HIDE_MODELINE" nil)
    (let ((system-type 'android))
      (should-not (eval default t))
      (setenv "DOOM_WRITING_HIDE_MODELINE" "1")
      (should (eval default t)))
    (setenv "DOOM_WRITING_HIDE_MODELINE" nil)
    (let ((system-type 'darwin))
      (should (eval default t)))))

(ert-run-tests-batch-and-exit "^android-config-")
