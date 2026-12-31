;;; reader.el --- Android directory and documentation buffers -*- lexical-binding: t; -*-
(require 'dired)
(require 'ls-lisp)
(require 'info)
(require 'help-mode)

;; Keep dired.el in charge of marks, navigation and file operations. Neither
;; GNU ls nor the desktop Git subprocess used by diff-hl is available here.
(advice-remove 'dired--find-file #'dirvish--find-entry)
(advice-remove 'dired-noselect #'dirvish-dired-noselect-a)
(remove-hook 'dired-mode-hook #'+vc-gutter-enable-maybe-h)
(remove-hook 'dired-mode-hook #'diredfl-mode)
(setq auto-revert-verbose nil)
(setq ls-lisp-use-insert-directory-program nil ls-lisp-dirs-first t
      dired-use-ls-dired nil dired-listing-switches "-Alh"
      dired-hide-details-hide-absolute-location t
      Info-use-header-line t Info-hide-note-references t)
(defun phone-reader-style (fg bg gray violet blue)
  (dolist (group
           (list (list fg '(info-title-1 info-title-2 info-title-3 info-title-4
                            helpful-heading help-key-binding))
                 (list gray '(header-line header-line-inactive info-header-node
                              info-menu-star dired-header dired-perm-write
                              dired-ignored marginalia-size marginalia-file-name))
                 (list blue '(info-xref info-xref-visited info-header-xref help-argument-name
                              button dired-directory dired-symlink link-visited))
                 (list violet '(info-node info-menu-header minibuffer-prompt
                                dired-marked dired-mark))))
    (dolist (face (cadr group))
      (when (facep face)
        (set-face-attribute face nil :inherit nil :height 1.0 :box nil
                            :foreground (car group) :background 'unspecified
                            :inverse-video nil :underline nil :overline nil
                            :weight (if (equal (car group) fg) 'bold 'normal)))))
  (set-face-attribute 'header-line nil :background bg)
  (set-face-attribute 'fill-column-indicator nil :foreground (phone-color 'rule)))
(defun phone-reader-window (buffer _action)
  ;; Info is sometimes displayed before its major mode has been selected.
  (or (string-match-p "^\\*\\(?:[Hh]elp\\|info\\*\\|Apropos\\|eldoc\\)" (buffer-name (get-buffer buffer)))
      (with-current-buffer buffer (derived-mode-p 'Info-mode 'help-mode 'helpful-mode))))
(defun phone-display-reader (buffer alist)
  (unless (window-minibuffer-p)
    (display-buffer-same-window buffer (assq-delete-all 'inhibit-same-window (copy-sequence alist)))))
(defconst phone-reader-rule '(phone-reader-window (phone-display-reader)))
(add-to-list 'display-buffer-alist phone-reader-rule)
(when (boundp '+popup--display-buffer-alist)
  (add-to-list '+popup--display-buffer-alist phone-reader-rule))
(defun phone-reader-layout ()
  (setq-local header-line-format nil mode-line-format nil truncate-lines nil
              left-margin-width 2 right-margin-width 1 touch-screen-display-keyboard nil)
  (visual-line-mode 1))
(dolist (hook '(Info-mode-hook help-mode-hook helpful-mode-hook))
  (add-hook hook #'phone-reader-layout 95))

(defun phone-directory-plain ()
  (remove-overlays nil nil 'phone-row t))
(defun phone-directory-rows ()
  ;; Decoration only. Dired still sees the unmodified listing, including
  ;; mark characters. Show raw rows in detail view and editable wdired.
  (phone-directory-plain)
  (when (and (eq major-mode 'dired-mode) dired-hide-details-mode
             (not (file-remote-p default-directory)))
    (save-excursion
      (goto-char (point-min))
      (let ((header t))
        (while (not (eobp))
          (let* ((name (dired-get-filename 'no-dir t))
                 (start (line-beginning-position)))
            (cond
             (name
              (setq header nil)
              (let* ((dir (save-excursion (beginning-of-line) (looking-at "..d")))
                     (icon (expand-file-name (if dir "folder.png" "page.png") phone-root))
                     (ov (make-overlay (1+ start) (1+ start))))
                (overlay-put ov 'phone-row t)
                (overlay-put ov 'before-string
                             (propertize " " 'display (list 'image :type 'png :file icon :ascent 'center)))))
             (header
              (let ((ov (make-overlay start (line-beginning-position 2))))
                (overlay-put ov 'phone-row t)
                (overlay-put ov 'invisible t)))))
          (forward-line 1))))))
(defun phone-directory-tap (event)
  (interactive "e")
  (mouse-set-point event)
  (when (dired-get-filename nil t) (dired-find-file)))
(defun phone-directory-highlight ()
  (save-excursion
    (let ((start (or (and (dired-move-to-filename nil) (point)) (line-beginning-position))))
      (cons start (line-beginning-position 2)))))
(defun phone-directory-ensure-entry ()
  ;; save-place can restore point on the hidden header or the trailing
  ;; newline. Leave valid selections, empty listings and WDired alone.
  (when (and (eq major-mode 'dired-mode) dired-hide-details-mode
             (evil-normal-state-p) (dired-between-files))
    (let ((entry (save-excursion
                   ;; Walk physical lines. Dired movement can skip the
                   ;; only entry when the directory header is hidden.
                   (if (eobp)
                       (while (and (not (bobp)) (dired-between-files))
                         (forward-line -1))
                     (while (and (not (eobp)) (dired-between-files))
                       (forward-line 1)))
                   (dired-move-to-filename))))
      (when entry
        (goto-char entry)
        (when (bound-and-true-p hl-line-mode) (hl-line-highlight))))))
(defun phone-directory-setup ()
  (setq-local header-line-format nil mode-line-format nil
              left-margin-width 1 right-margin-width 1
              line-spacing 0 truncate-lines t
              hl-line-range-function #'phone-directory-highlight
              dired-movement-style 'bounded-files)
  (when (and (equal default-directory (expand-file-name "~/"))
             (bound-and-true-p auto-revert-mode)) (auto-revert-mode -1))
  (when (bound-and-true-p diredfl-mode) (diredfl-mode -1))
  (setq-local touch-screen-display-keyboard nil)
  (when (equal default-directory (expand-file-name "~/"))
    (setq-local dired-auto-revert-buffer nil))
  (dired-hide-details-mode 1)
  (hl-line-mode 1)
  (add-hook 'dired-after-readin-hook #'phone-directory-rows 95 t)
  (add-hook 'post-command-hook #'phone-directory-ensure-entry -90 t)
  (add-hook 'dired-hide-details-mode-hook #'phone-directory-rows 95 t))
(add-hook 'dired-mode-hook #'phone-directory-setup 95)
(add-hook 'wdired-mode-hook #'phone-directory-plain)
(advice-add 'wdired-change-to-dired-mode :after #'phone-directory-rows)
(define-key dired-mode-map [mouse-1] #'phone-directory-tap)
(define-key dired-mode-map [mouse-2] #'phone-directory-tap)
(define-key dired-mode-map [remap dired-mouse-find-file-other-window] #'phone-directory-tap)

;; Desktop Doom puts these bindings on dirvish-mode-map. Keep normal
;; Dired, its mouse handlers, and the bindings supplied by evil-collection.
(evil-define-key 'normal dired-mode-map
  "h" #'dired-up-directory    [left] #'dired-up-directory
  "l" #'dired-find-file       [right] #'dired-find-file
  "j" #'dired-next-line       [down] #'dired-next-line
  "k" #'dired-previous-line   [up] #'dired-previous-line
  (kbd "RET") #'dired-find-file [return] #'dired-find-file)

;; Let Doom own SPC b i, filtering, sorting, marks, and all Ibuffer keys.
;; The desktop format wraps each entry across several lines on a phone.
(defun phone-ibuffer-layout ()
  (setq-local ibuffer-formats
              '((mark modified read-only " " (name 10 -1 :left :elide) " " (mode 6 12 :left :elide))
                (mark modified read-only " " name " " filename-and-process))
              truncate-lines t left-margin-width 1 right-margin-width 1
              touch-screen-display-keyboard nil))
(add-hook 'ibuffer-mode-hook #'phone-ibuffer-layout 95)
