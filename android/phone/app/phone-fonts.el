;;; phone-fonts.el --- Script-specific Android fallback -*- lexical-binding: t; -*-

;; The Doom profile already installs its CJK mapping when the bundled
;; TrueType collection is available. Leave Latin, symbols and emoji alone.
(when (fboundp 'my/android-setup-cjk-font) (my/android-setup-cjk-font))

;; Android provides many usable Noto faces that sfnt-android enumerates
;; but Emacs's default fontset doesn't select, particularly for Indic text.
;; Register by script so that shaping uses the same face for combining marks.
(let ((families (font-family-list)))
  (dolist (item '((devanagari "Devanagari") (bengali "Bengali")
                  (gurmukhi "Gurmukhi") (gujarati "Gujarati")
                  (oriya "Oriya") (tamil "Tamil") (telugu "Telugu")
                  (kannada "Kannada") (malayalam "Malayalam")
                  (sinhala "Sinhala") (burmese "Myanmar")
                  (khmer "Khmer") (thai "Thai") (lao "Lao")
                  (tibetan "Tibetan") (mongolian "Mongolian")
                  (hebrew "Hebrew") (armenian "Armenian")
                  (georgian "Georgian") (ethiopic "Ethiopic")))
    (let ((family (concat "Noto Sans " (cadr item))))
      (when (member family families)
        (set-fontset-font t (car item) (font-spec :family family) nil 'prepend)))))
