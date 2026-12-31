;;; phone-outline.el --- Reading and focusing Org on Android -*- lexical-binding: t; -*-

;; Keep Emacs's native touch translator in charge of scrolling, links and
;; controls. The keyboard predicate runs at the tap's nearest buffer point,
;; which alone cannot distinguish a character from the margin or a prefix.
(defvar phone-tap-position nil)
(defun phone-with-tap-position (original contact &rest args)
  (let ((phone-tap-position (cdr contact)))
    (apply original contact args)))
(advice-add 'touch-screen-handle-point-up :around #'phone-with-tap-position)

(defun phone-buffer-tap-p (pos)
  (and (posn-point pos) (not (posn-area pos)) (not (posn-string pos))))

(defun phone-org-folded-title-p ()
  (and (not (eolp)) (not (invisible-p (point)))
       (org-at-heading-p) (>= (point) (match-end 0))
       (org-fold-folded-p (line-end-position) 'outline)))

(defun phone-org-tap (event)
  "Place point normally, revealing a folded title on the first tap only."
  (interactive "e")
  (mouse-set-point event)
  (let ((pos (event-end event)))
    (when (and (derived-mode-p 'org-mode) (phone-buffer-tap-p pos))
      (save-excursion
        ;; Use the actual hit even if Evil moved point off a newline.
        (goto-char (posn-point pos))
        (when (phone-org-folded-title-p)
          (beginning-of-line)
          (run-hook-with-args 'org-pre-cycle-hook 'subtree)
          (org-fold-show-subtree)
          (setq org-cycle-subtree-status 'subtree)
          (run-hook-with-args 'org-cycle-hook 'subtree))))))

;; Emacs asks the keyboard predicate before dispatching mouse-1. Leave
;; mouse-2 alone so Org still handles stars, checkboxes and links itself.
(define-key org-mode-map [mouse-1] #'phone-org-tap)
(add-to-list 'touch-screen-set-point-commands #'phone-org-tap)

(defun phone-tap-text-p ()
  (or (minibufferp)
      (and (or (not phone-tap-position) (phone-buffer-tap-p phone-tap-position))
           (not (or (eolp) (invisible-p (point))
                    (get-char-property (point) 'read-only)
                    (get-char-property (point) 'button)))
           (not (and (derived-mode-p 'org-mode)
                     (or (eq (get-char-property (point) 'keymap) org-mouse-map)
                         (and (org-at-heading-p) (< (point) (match-end 0)))
                         (phone-org-folded-title-p)))))))

;; Undo the stock Android config's forced keyboard, including read-only text.
;; Explicit mode-button and minibuffer requests are independent of this path.
(setq-default touch-screen-display-keyboard nil
              touch-screen-keyboard-function #'phone-tap-text-p)

;; Org indirect buffers share text properties with the base. Override only
;; display in this view, preserving the original levels, folds and list wraps.
(defvar-local phone-outline-state nil)

(defun phone-outline-depth ()
  (when (and org-indent-mode (buffer-narrowed-p))
    (save-excursion
      (goto-char (point-min))
      (when (org-at-heading-p) (1- (org-outline-level))))))

(defun phone-outline-lines (beg end depth)
  (save-excursion
    (goto-char beg)
    (beginning-of-line)
    (remove-overlays (point) end 'phone-outline t)
    (while (< (point) end)
      (let* ((bol (point))
             (line (get-text-property bol 'line-prefix))
             (wrap (get-text-property bol 'wrap-prefix))
             (heading (and (looking-at org-outline-regexp)
                           (- (match-end 0) bol 1)))
             (skip (* depth org-indent-indentation-per-level))
             (prefix (if heading (- skip depth) skip)))
        (forward-line 1)
        (when (and (or (not heading) (> heading depth))
                   (stringp line) (stringp wrap)
                   (>= (length line) prefix) (>= (length wrap) skip))
          (let ((ov (make-overlay bol (point))))
            (overlay-put ov 'phone-outline t)
            (overlay-put ov 'evaporate t)
            (overlay-put ov 'line-prefix (substring line prefix))
            (overlay-put ov 'wrap-prefix (substring wrap skip)))
          (when heading
            (let ((ov (make-overlay bol (+ bol depth))))
              (overlay-put ov 'phone-outline t)
              (overlay-put ov 'evaporate t)
              (overlay-put ov 'display '(space :width 0)))))))))

(defun phone-outline-refresh (&optional _window)
  (let ((state (list (point-min) (point-max) (buffer-chars-modified-tick)
                     org-indent-mode)))
    (unless (equal state (cdr phone-outline-state))
      (save-match-data
        (save-restriction
          (widen)
          (remove-overlays nil nil 'phone-outline t))
        (let ((depth (phone-outline-depth)))
          (when (> (or depth 0) 0)
            ;; A user can focus before Org's idle indent agent has run.
            (unless (get-text-property (1- (point-max)) 'line-prefix)
              (org-indent-add-properties (point-min) (point-max)))
            (phone-outline-lines (point-min) (point-max) depth))
          (setq phone-outline-state (cons depth state)))))))

(defun phone-outline-change (beg end removed)
  ;; Rebuild just the changed lines for ordinary typing. If structure
  ;; changed, the following body may also need new prefixes. Redisplay
  ;; handles a changed root, widening, or edits through the original buffer.
  (save-match-data
    (let ((depth (car phone-outline-state)))
      (when (and depth (> depth 0) (= (point-min) (cadr phone-outline-state))
                 (equal depth (phone-outline-depth)))
        (save-excursion
          (goto-char end)
          (if (or (> removed 0)
                  (<= beg (line-beginning-position))
                  (and (org-at-heading-p) (<= beg (match-end 0))))
              (outline-next-heading)
            (forward-line 1))
          (phone-outline-lines beg (point) depth))
        (setq phone-outline-state
              (list depth (point-min) (point-max) (buffer-chars-modified-tick)
                    org-indent-mode))))))

(defun phone-outline-focus (&rest _)
  (when (and (buffer-base-buffer) (eq (current-buffer) org-last-indirect-buffer))
    (add-hook 'pre-redisplay-functions #'phone-outline-refresh nil t)
    (add-hook 'after-change-functions #'phone-outline-change 95 t)
    (phone-outline-refresh)))
(advice-add 'org-tree-to-indirect-buffer :after #'phone-outline-focus)

;; Take priority over Evil's jump key only on Org headings.
(defun phone-heading-tab-binding (command)
  (and (derived-mode-p 'org-mode) (org-at-heading-p)
       (memq (bound-and-true-p evil-state) '(normal insert motion emacs nil))
       command))
(defvar phone-heading-keys
  (let ((map (make-sparse-keymap)))
    (dolist (key (list (kbd "TAB") [tab]))
      (define-key map key '(menu-item "" org-cycle :filter phone-heading-tab-binding)))
    (list (cons 'org-indent-mode map))))
(add-to-list 'emulation-mode-map-alists 'phone-heading-keys)
