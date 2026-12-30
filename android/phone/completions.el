;;; completions.el --- Sample M-x sessions for the phone study -*- lexical-binding: t; -*-
(require 'json)
(require 'org)
(require 'orderless)
(require 'vertico-sort)

;; Exercise the installed sorter without reading savehist or user files.
(defvar phone-sample-history
  '("auto-fill-mode" "org-toggle-checkbox" "visual-line-mode" "org-capture"
    "org-toggle-heading" "org-todo" "org-toggle-link-display" "org-toggle-tags-groups"
    "org-toggle-inline-images" "org-toggle-comment"))
(defun phone-sample-candidate (candidate)
  "Serialize the runs to which Orderless has added match faces."
  (let ((start 0) runs)
    (while (< start (length candidate))
      (let ((end (next-single-property-change start 'face candidate (length candidate))))
        (push (vector (substring-no-properties candidate start end)
                      (get-text-property start 'face candidate)) runs)
        (setq start end)))
    (vconcat (nreverse runs))))

(defun phone-sample-query (query)
  "Return the first visible candidates, matched runs and Vertico count."
  (let* ((minibuffer-history-variable 'phone-sample-history)
         (vertico--base "")
         (vertico--index 0)
         (matches (orderless-filter query obarray #'commandp))
         (vertico--total (length matches))
         (visible (seq-take (vertico-sort-history-length-alpha matches) 6)))
    (list (cons 'query query)
          (cons 'count (string-trim (vertico--format-count)))
          (cons 'items (vconcat (mapcar #'phone-sample-candidate
                                        (orderless-highlight-matches query visible)))))))
(princ (json-encode
        (mapcar #'phone-sample-query '("" "org" "org tog" "fill mode"))))
