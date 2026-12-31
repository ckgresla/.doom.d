;;; bench.el --- Debug-only reproducible workloads -*- lexical-binding: t; -*-
(require 'json)
(phone-load "scroll-study.el")
(defvar phone-samples nil)
(defvar phone-assertions nil)
(defun phone-check (name result)
  (push (cons name (if result t :json-false)) phone-assertions))
(defun phone-measure (name count fn)
  (let (samples)
    (dotimes (_ count)
      (let ((start (current-time)))
        (funcall fn)
        (push (* 1000.0 (float-time (time-subtract (current-time) start))) samples)))
    (push (cons name (vconcat (nreverse samples))) phone-samples)))
(defvar phone-counters nil)
(defun phone-bench-pinch (mobile)
  ;; Replay 60 input samples against the current real Emacs window.
  ;; Keep the complete touch handler, redisplay and mode hooks in the timings.
  (require 'face-remap)
  (let ((count 0) (touch-screen-aux-tool (make-vector 10 nil))
        (step 0) (text-scale-mode-step 1.2)
        (tick (buffer-chars-modified-tick)))
    (let ((text-scale-mode-hook (cons (lambda () (cl-incf count)) text-scale-mode-hook)))
      (phone-measure
       'pinch_sample_ms 60
       (lambda ()
         (let* ((ratio (+ 1.0 (* 0.02 (min step (- 60 step)))))
                (pos (posn-at-x-y (/ (window-body-width nil t) 2)
                                  (/ (window-body-height nil t) 2))))
           (touch-screen-pinch (list 'touchscreen-pinch pos ratio 0 0 .01))
           (redisplay t)
           (cl-incf step)))))
    (phone-check 'pinch_returned_to_initial_scale (not text-scale-mode))
    (phone-check 'pinch_preserved_buffer (= tick (buffer-chars-modified-tick)))
    (when mobile (phone-check 'pinch_rebuilt_only_on_steps (= count 6)))
    (push (cons 'pinch_remaps count) phone-counters)))

(defun phone-run-study ()
  (condition-case err
      (let ((mobile (string= phone-profile "mobile"))
            (gc-cons-threshold (* 32 1024 1024)))
        (when mobile
          (phone-check 'doom_profile
                       (and (featurep 'doom) (modulep! :config default +bindings)
                            (not (modulep! :os macos))
                            (fboundp 'my/android-evil-sync-conversion)
                            (fboundp 'my/writing-variable-pitch)))
          (dolist (item '(("SPC f p" doom/find-file-in-private-config)
                          ("SPC f P" doom/open-private-config)
                          ("SPC f s" save-buffer) ("SPC f S" write-file)
                          ("SPC g S" my/life-sync)
                          ("SPC s s" +default/search-buffer)))
            (phone-check (cadr item) (eq (key-binding (kbd (car item))) (cadr item))))
          (phone-check 'prefix_help (and which-key-mode (< echo-keystrokes .2)))
          (phone-check 'no_sideways_drag (not touch-screen-enable-hscroll))
          (phone-check 'normal_at_start (evil-normal-state-p))
          (phone-check 'leader_mgg (and (eq (key-binding (kbd "SPC m g g")) 'consult-org-heading)
                                       (commandp 'consult-org-heading)))
          (phone-check 'ime_normal (null text-conversion-style))
          (with-temp-buffer
            (org-mode)
            (insert "* Notes\n- Parent\n  - [X] Café 🌊")
            (let ((event (my/android-keybar-apply-modifiers 13 '(control))))
              (call-interactively (key-binding (vector event))))
            (phone-check 'ctrl_enter (equal (buffer-string) "* Notes\n- Parent\n  - [X] Café 🌊\n  - [ ] "))
            (phone-check 'undo_enabled (commandp (key-binding (kbd "u"))))))
        (phone-scroll-study)
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          (phone-measure 'buffer_insert_ms 7
                         (lambda () (with-temp-buffer (insert text))))
          (phone-measure 'org_setup_ms 5
                         (lambda () (with-temp-buffer
                                      (insert text)
                                      (let ((org-startup-folded 'showall)) (org-mode)))))
          (phone-measure 'outline_scan_ms 7
                         (lambda () (save-excursion
                                      (goto-char (point-min))
                                      (cl-assert (= 6000 (how-many org-heading-regexp (point-min) (point-max)))))))
          (phone-measure 'fontify_visible_ms 7
                         (lambda () (font-lock-flush (point) (+ 1400 (point)))
                           (font-lock-ensure (point) (+ 1400 (point)))))
          (phone-measure 'redisplay_ms 12
                         (lambda () (forward-line 1) (set-window-start nil (point)) (redisplay t)))
          (let ((tick (buffer-chars-modified-tick)) headings)
            ;; Same library and input in both profiles isolates configuration overhead.
            (require 'consult-org)
            (require 'orderless)
            (phone-measure 'consult_first_ms 1
                           (lambda () (setq headings (consult-org--headings nil nil nil))))
            (phone-check 'all_headings (= (length headings) 6000))
            (let ((expected (mapcar #'substring-no-properties headings)))
              (phone-measure 'consult_repeat_ms 5
                             (lambda () (setq headings (consult-org--headings nil nil nil))))
              (phone-check 'identical_results (equal expected (mapcar #'substring-no-properties headings))))
            (phone-check 'orderless_real_matches (> (length (orderless-filter "roll 1000" headings)) 0))
            (phone-measure 'orderless_filter_ms 7 (lambda () (orderless-filter "roll 1000" headings)))
            (phone-check 'search_unchanged (= tick (buffer-chars-modified-tick))))
          (when mobile
            (with-temp-buffer
              (org-mode)
              (insert "* Old\n")
              (consult-org--headings nil nil nil)
              (goto-char (point-max))
              (insert "* New\n")
              (let ((new (consult-org--headings nil nil nil)))
                (phone-check 'cache_invalidation
                             (and (= 2 (length new)) (string-prefix-p "New" (cadr new)))))))
          (phone-scroll-study-reset)
          (redisplay t)
          (phone-bench-pinch mobile)
          (phone-scroll-study-reset)
          (redisplay t)
          (phone-write "~/results.tmp"
                       (json-encode `((profile . ,phone-profile) (runtime . ,emacs-version)
                                      (fixture_bytes . ,(string-bytes text))
                                      (fixture_sha256 . ,(secure-hash 'sha256 text))
                                      (checks . ,phone-assertions) (counters . ,phone-counters) (samples . ,phone-samples))))
          (rename-file "~/results.tmp" "~/results.json" t)))
    (error (phone-diagnostic err))))
(run-with-timer .35 nil #'phone-run-study)
