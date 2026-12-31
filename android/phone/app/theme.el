;;; theme.el --- Shared face policy for built-in and deferred modes -*- lexical-binding: t; -*-
;; Respect inheritance, font-lock and per-span text properties. Map explicit
;; UI colors, including those declared after startup, to semantic roles.
(defconst phone-colors
  '((ink "#1e1e23" "#f4f4f5") (paper "#ffffff" "#18181b")
    (muted "#666671" "#aaaab5") (rule "#dedee8" "#454552")
    (surface "#f5f5fa" "#26262f") (active "#efedf9" "#353448")
    (region "#dedee6" "#484850") (match "#cee6fa" "#405a76")
    (accent "#675a9f" "#c9cbff") (link "#3f78b5" "#96cdfb")
    (danger "#b44b59" "#f28fad") (good "#407956" "#95d7a7")
    (warn "#915219" "#f2b27f") (added "#e4f3e9" "#23392e")
    (removed "#fae6ea" "#412a32") (changed "#e6eff9" "#253548")
    (notice "#fbf0d8" "#403729")))
(defun phone-color (role)
  (if role (nth (if phone-dark 2 1) (assq role phone-colors)) 'unspecified))

;; Each entry is (foreground background faces...). Nil keeps syntax visible.
(defconst phone-face-roles
  '((accent nil minibuffer-prompt minibuffer-nonselected completions-common-part
            marginalia-key which-key-key-face which-key-special-key-face
            font-lock-keyword-face magit-section-heading org-agenda-structure
            org-document-title org-document-info org-drawer org-footnote
            custom-group-tag custom-group-tag-1 custom-variable-tag bookmark-face)
    (ink nil helpful-heading help-for-help-header shortdoc-heading org-table
         org-block org-code org-verbatim org-latex-and-related)
    (muted nil line-number line-number-major-tick line-number-minor-tick
           vertico-group-title vertico-group-separator completions-annotations
           org-agenda-dimmed-todo-face org-time-grid org-meta-line
           org-block-begin-line org-block-end-line whitespace-newline
           whitespace-tab whitespace-space whitespace-hspace whitespace-line)
    (link nil which-func font-lock-builtin-face font-lock-type-face font-lock-number-face
          font-lock-function-name-face font-lock-function-call-face
          font-lock-constant-face font-lock-variable-name-face font-lock-string-face
          elisp-shorthand-font-lock-face org-date org-link link link-visited
          diff-hl-change dired-directory dired-symlink)
    (warn nil warning font-lock-warning-face org-upcoming-deadline org-scheduled-previously
          flymake-warning flycheck-warning compilation-warning)
    (danger nil error org-todo org-headline-todo org-checkbox-statistics-todo
            dired-flagged dired-broken-symlink diff-hl-delete compilation-error
            magit-process-ng evil-ex-info isearch-fail custom-invalid)
    (good nil success org-done org-headline-done org-scheduled org-scheduled-today
          org-agenda-done org-checkbox-statistics-done diff-hl-insert magit-process-ok)
    (ink surface tooltip corfu-default tab-line tab-bar custom-button widget-field
         widget-single-line-field diff-header diff-file-header org-table-header org-column-title)
    (muted surface tab-bar-tab-inactive line-number-current-line)
    (nil surface hl-line hl-line-nonselected consult-preview-line magit-section-highlight
         org-column mode-line-highlight mouse-drag-and-drop-region)
    (nil region region secondary-selection)
    (nil match embrace-help-pair-face diff-hl-reverted-hunk-highlight)
    (ink active highlight vertico-current corfu-current completions-highlight
         org-dispatcher-highlight org-clock-overlay org-date-selected tab-bar-tab
         custom-button-mouse custom-button-pressed which-key-highlighted-command-face)
    (ink match match lazy-highlight isearch isearch-group-1 isearch-group-2
         consult-preview-match consult-highlight-match show-paren-match
         evil-ex-search evil-ex-lazy-highlight elisp-symbol-at-mouse)
    (nil added diff-added diff-hl-insert-highlight magit-diff-added magit-diff-added-highlight)
    (good added diff-refine-added magit-diff-added-indicator transient-enabled-suffix)
    (nil removed diff-removed diff-hl-delete-highlight magit-diff-removed magit-diff-removed-highlight
         whitespace-trailing trailing-whitespace)
    (danger removed diff-refine-removed diff-error show-paren-mismatch transient-disabled-suffix
            whitespace-empty whitespace-big-indent org-mode-line-clock-overrun)
    (nil changed diff-changed diff-hl-change-highlight)
    (link changed diff-refine-changed)
    (warn notice whitespace-space-before-tab whitespace-space-after-tab whitespace-indentation
          whitespace-missing-newline-at-eof)))
(defvar phone-face-map (make-hash-table :test 'eq))
(defvar phone-seen-faces (make-hash-table :test 'eq))
(dolist (entry phone-face-roles)
  (dolist (face (cddr entry)) (puthash face (list (car entry) (cadr entry)) phone-face-map)))

(defun phone-content-face-p (face)
  ;; Preserve terminal color protocol, previews of actual color values,
  ;; tiny separators and the frame elements owned by Emacs itself.
  (or (memq face '(default cursor fringe border mouse menu scroll-bar
                   glyphless-char whitespace-page-delimiter log-edit-headers-separator))
      (string-match-p "^\\(?:ansi-color-\\|term-color-\\|rainbow-\\|color-\\|tty-\\|font-lock-regexp-grouping-\\)"
                      (symbol-name face))))
(defun phone-fallback-roles (face)
  ;; Remember semantic choices once so light/dark switches are reversible.
  (let ((fg (face-attribute face :foreground))
        (bg (face-attribute face :background)))
    (when (or (stringp fg) (stringp bg))
      (list (when (stringp fg)
              (cond ((string-match-p "error\\|fail\\|invalid\\|red\\|firebrick" fg) 'danger)
                    ((string-match-p "green" fg) 'good)
                    ((string-match-p "orange\\|gold\\|brown" fg) 'warn)
                    ((string-match-p "purple\\|violet\\|magenta" fg) 'accent)
                    ((string-match-p "blue\\|cyan" fg) 'link)
                    ((string-match-p "gr[ae]y" fg) 'muted)
                    (t 'ink)))
            (when (stringp bg) 'surface)))))
(defun phone-theme-faces (&optional refresh)
  (dolist (face (face-list))
    (unless (or (phone-content-face-p face)
                (and (not refresh) (gethash face phone-seen-faces)))
      (puthash face t phone-seen-faces)
      (unless (gethash face phone-face-map)
        (when-let* ((roles (phone-fallback-roles face)))
          (puthash face roles phone-face-map)))
      (when-let* ((roles (gethash face phone-face-map)))
        (set-face-attribute face nil :foreground (phone-color (car roles))
                            :background (phone-color (cadr roles))
                            :inverse-video nil :box nil))
      (when (numberp (face-attribute face :height))
        (set-face-attribute face nil :height 1.0)))))
(defvar phone-theme-timer nil)
(defun phone-new-faces (&rest _)
  ;; Loading one major mode may load dozens of files. Coalesce the pass.
  (unless phone-theme-timer
    (setq phone-theme-timer
          (run-with-idle-timer .05 nil
            (lambda () (setq phone-theme-timer nil) (phone-theme-faces))))))
(add-hook 'after-load-functions #'phone-new-faces)
