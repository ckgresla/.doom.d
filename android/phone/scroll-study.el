;;; scroll-study.el --- Disposable Org scrolling comparison -*- lexical-binding: t; -*-
(require 'org)
(require 'touch-screen)

(defvar-local phone-scroll-study--start nil)

(defun phone-scroll-study-reset (&optional toggle)
  "Repeat from the middle of the sample. With prefix TOGGLE, switch scroll paths."
  (interactive "P")
  (unless phone-scroll-study--start (user-error "Open a phone scroll study first"))
  (when toggle
    (setq-local touch-screen-precision-scroll (not touch-screen-precision-scroll)))
  (goto-char phone-scroll-study--start)
  (when (eq (current-buffer) (window-buffer))
    (set-window-vscroll nil 0 t)
    (set-window-start nil (point)))
  (message "Touch scrolling by %s" (if touch-screen-precision-scroll "pixel" "line")))

(defun phone-scroll-study-toggle ()
  "Compare the other scroll path at the same place."
  (interactive)
  (phone-scroll-study-reset t))

(defun phone-scroll-study ()
  "Create a new synthetic buffer for testing under the current Org configuration."
  (interactive)
  (switch-to-buffer (generate-new-buffer "*Org touch study*"))
  (let ((buffer-undo-list t)
        (long-line (apply #'concat (make-list 50 "Clouds moved across the bay. "))))
    (dotimes (i 2000)
      (insert (format "* Roll %04d\n** Contact sheet\n- [X] Scan negatives\n- [ ] Print proof\n" i))
      (insert "*** Exposure\nThe shadows look clearer on the second print. Try another pass on warm paper.\n")
      (when (zerop (% i 25)) (insert long-line "\n"))
      (insert "\n")))
  (let ((org-startup-folded 'showall)) (org-mode))
  (goto-char (point-min))
  (search-forward "* Roll 1000")
  (setq-local phone-scroll-study--start (line-beginning-position))
  (set-buffer-modified-p nil)
  (phone-scroll-study-reset))

(provide 'phone-scroll-study)
