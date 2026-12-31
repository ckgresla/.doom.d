;;; phone-zoom.el --- Keep Emacs pinch work proportional to scale changes -*- lexical-binding: t; -*-
(require 'touch-screen)
(require 'face-remap)
(defvar phone-pinching nil)
(defun phone-pinch (original event)
  ;; Keep the native gesture's initial scale, pan accumulators and keymap.
  (when (and (window-live-p (posn-window (cadr event)))
             (numberp (nth 2 event)) (> (nth 2 event) 0))
    (let ((phone-pinching t))
      (funcall original event))))
(defun phone-scale-step (original level)
  ;; The native handler calls text-scale-set for every sample. It rebuilds
  ;; remappings, forces redisplay and runs the scale hooks even at equal size.
  (unless (and phone-pinching
               (= (if text-scale-mode text-scale-mode-amount 0)
                  (max (text-scale-min-amount) (min level (text-scale-max-amount)))))
    (funcall original level)))
(defun phone-pinch-anchor (original position y)
  ;; The stock line-at-a-time scroll loop may rescan a wrapped Org window
  ;; repeatedly. Walk at most a screen of visual rows in one motion instead.
  (if (not phone-pinching)
      (funcall original position y)
    (when (and (integer-or-marker-p position)
               (<= (point-min) position (point-max)) (numberp y))
      (let* ((height (max 1 (window-default-line-height)))
             (rows (floor (max 0 (min y (window-body-height nil t))) height)))
        (save-excursion
          (goto-char position)
          (vertical-motion (- rows))
          (set-window-start nil (point))
          ;; Inter and mixed scripts can have different line heights.
          ;; Correct using measured geometry once, never a scroll loop.
          (let ((actual (cadr (pos-visible-in-window-p position nil t))))
            (when (and actual (> actual 0) (> rows 0))
              (let ((delta (round (* rows (- actual y)) actual)))
                (unless (zerop delta)
                  (vertical-motion (max (- rows) (min rows delta)))
                  (set-window-start nil (point)))))))
        (unless (pos-visible-in-window-p (point) nil t)
          (goto-char position))))))
(advice-add 'touch-screen-pinch :around #'phone-pinch)
(advice-add 'text-scale-set :around #'phone-scale-step)
(advice-add 'touch-screen-scroll-point-to-y :around #'phone-pinch-anchor)
