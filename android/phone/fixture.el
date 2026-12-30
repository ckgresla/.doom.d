;;; fixture.el --- Synthetic Org lines for the phone study -*- lexical-binding: t; -*-
(require 'org)
(require 'org-indent)
(require 'json)
(setq org-todo-keywords
      '((sequence "TODO(t)" "PROJ(p)" "LOOP(r)" "STRT(s)" "WAIT(w)" "HOLD(h)" "IDEA(i)" "|" "DONE(d)" "KILL(k)")
        (sequence "[ ](T)" "[-](S)" "[?](W)" "|" "[X](D)")
        (sequence "|" "OKAY(o)" "YES(y)" "NO(n)"))
      org-hide-leading-stars t org-tags-column 0 org-log-done nil)
(defun sample-rows ()
  (org-indent-indent-buffer)
  (goto-char (point-min))
  (let (rows)
    (while (not (eobp))
      (push (vector (length (get-text-property (point) 'line-prefix))
                    (buffer-substring-no-properties (point) (line-end-position))) rows)
      (forward-line))
    (vconcat (nreverse rows))))
(with-temp-buffer
  (insert "* Studio notes :film:
The fog lifted just before dusk.
Frame 12 has the cleanest horizon.

** Contact sheets [1/3]
- [X] Scan the negatives
- [ ] Star the keepers
- [ ] Print a small proof

** Print tests
*** Cotton rag
Softer blacks. More detail
under the pier.
*** Pearl
Harder edges and deeper blacks.

** TODO Order samples
SCHEDULED: <2026-12-23 Wed>
Ask about the deckled edge.

* Field notes
Walk the north path at low tide.

** Point Reyes
The last mile was all fog.
** Muir Beach
Take the path down from the overlook.
** Pacifica
- [X] Check the tide chart
- [ ] Pack the 50 mm lens
- [ ] Bring a spare roll

* Reading
** The Negative
Ansel Adams, chapter 4.
** Ways of Seeing
Revisit the opening essay.

* Ideas
** Pairs of pictures
A study of the same view at noon
and in the last light of the day.

* Archive
** Winter
** Spring
** Summer
")
  (org-mode)
  (org-indent-mode 1)
  (princ (json-encode (sample-rows))))
