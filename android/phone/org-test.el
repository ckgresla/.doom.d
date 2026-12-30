;;; org-test.el --- Exercise the phone keybar with Doom Org -*- lexical-binding: t; -*-
;; Load before tests/android-keybar-test.el, which supplies the harness.
(require 'ert)
(ert-deftest android-keybar-real-doom-org ()
  (require 'org)
  (require 'org-element)
  (load (expand-file-name "modules/lang/org/autoload/org.el"
                          (or (getenv "DOOM_ROOT") "~/.emacs.d/")) nil t)
  (android-keybar-test-with-state
    (my/android-keybar-install)
    (cl-letf (((symbol-function 'frame-toggle-on-screen-keyboard) #'ignore))
      (dolist (example '(("* Work\n- Print" . "\n- ")
                         ("* Work\n- Print\n  - Proof" . "\n  - ")
                         ("* Work\n- Print\n  - [X] Proof" . "\n  - [ ] ")
                         ("* Work\n** Print" . "\n** ")
                         ("* Work\n** TODO Print" . "\n** TODO ")))
        (with-temp-buffer
          (org-mode)
          ;; Mirror the [C-return] entry from Doom's modules/lang/org/config.el.
          (use-local-map (copy-keymap org-mode-map))
          (local-set-key [C-return] #'+org/insert-item-below)
          (insert (car example))
          (backward-char 2)
          (let* ((unread-command-events '(tool-bar control return))
                 (keys (read-key-sequence-vector nil))
                 (command (key-binding keys)))
            (should (eq command #'+org/insert-item-below))
            (call-interactively command)
            (should (equal (buffer-string) (concat (car example) (cdr example))))))))))
