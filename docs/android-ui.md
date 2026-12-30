# Android dashboard and keyboard row

These modules are guarded by `system-type` and do not alter the desktop UI.

## Keyboard row

`+android-keybar.el` follows native **outer-frame** resizing when a docked
keyboard opens or closes. Both native toolbar modes are disabled when hidden,
so no empty row remains. Manual Hide stays in effect until the keyboard is
closed and opened again; another request to show an already-open keyboard does
not override it. Reshowing reinstalls the input decoders without clearing locks.

The six keys are Esc, Tab, Ctrl, Shift, Meta and Alt. Tap a modifier for
one key, double-tap to lock it and tap a locked modifier to release it.
Meta+x opens the command prompt. Alt remains the distinct Emacs Alt modifier.
The chevron hides the row. Scaled 102 px images and variable vertical
padding keep the Galaxy touch row at approximately 190 px.

The decoder emits GUI events for modified Enter and Tab. In Doom Org,
Ctrl+Enter runs `+org/insert-item-below`, continuing a list, checkbox or
heading at the same level. Ctrl+Shift+Enter inserts above. Ctrl+Meta+Enter
inserts a subheading. Plain Enter keeps its buffer binding and Shift+Tab
cycles the outline. These behaviors come from the active keymaps.

The PNG assets are tracked. To regenerate them with ImageMagick, run:

```sh
bash scripts/generate-keybar-assets.sh assets/android-keybar /path/to/JetBrainsMonoNL-Regular.ttf
```

The generator preserves every button width, the 37 px label font, flat edges,
and existing light/dark idle, blue armed, and black/white locked colors. It does
not stretch an existing image vertically.

Emacs 31 does not expose Android IME visibility directly to Lisp. The resize
signal works for docked keyboards in the normal full-screen phone layout.
Floating keyboards do not resize the frame, and split-screen resizing can
resemble a keyboard transition; these cases need native IME-insets support for
reliable detection. No background shell polling is used.

## Home screen

`+android-dashboard.el` keeps the two-line wordmark and adds up to five saved
Emacs bookmarks as flat text buttons. “Recent” means most recently created or
edited (`last-modified`), not most recently visited. Older records without
timestamps retain their existing creation order. No bookmark records are
created or changed by the dashboard. With no bookmarks, only the wordmark is
shown. Use the normal Emacs bookmark commands to add entries.

Buttons inherit the current font and theme colors. Their full names remain
available to the bookmark handler even when a long visible label is shortened.
The complete group is centered using its rendered pixel height, accounting for
text scaling and the space left by the keyboard. The dashboard modeline is
hidden locally, including when Doom reapplies its own modeline after startup.

Three blank lines separate the wordmark from the bookmarks (customizable with
`my/android-dashboard-bookmark-gap`). Centering uses ordinary blank lines rather
than an oversized display-space glyph: the latter misaligned Android's touch
coordinates at reduced text scale. Each block forwards its actual touch event
to Emacs's button handler, so it opens the touched bookmark rather than the one
at the old cursor position. Background taps show the keyboard on release;
bookmark taps navigate without opening the keyboard mid-gesture.

The dashboard resize hook is also confined to the dashboard buffer. Doom's
point-restoration code must not move an unrelated editing buffer to the saved
dashboard position when a keyboard resize occurs.

## Initial syntax highlighting

`+android.el` restores `redisplay-skip-fontification-on-input` to Emacs's default
of `nil`. Doom enables this optimization, but an Android IME action can leave
a newly displayed buffer unfontified until another command. This can make Org
look partly initialized: raw stars/links and ordinary-weight headings become
styled only after cursor movement, even though `org-mode` was already active.

The Galaxy test reproduced this with Samsung keyboard's Done action and a fresh
synthetic Org buffer. With the override, highlighting appeared on initial
display; a real Org file opened through `SPC SPC` did too. The change is Android
only. It does not eagerly fontify entire files, add timers, change themes, or
alter `fast-but-imprecise-scrolling` / `jit-lock-defer-time`.

## Backspace during keyboard composition

On native Emacs 31.1 with Samsung Keyboard, typing a new word, pressing
Backspace, and continuing could replace the beginning of the file. A live
trace showed the raw Evil Backspace deleting at the correct position, then
the next native composition update deleting a range at the start of the
buffer while point was still in the original paragraph. This was data
corruption, not a visual-wrap or cursor-restoration problem; it also occurred
inside a bullet. The exact native request responsible has not been traced.

`+android.el` resets the IME after an interactive
`evil-delete-backward-char-and-join`, using the supported
`set-text-conversion-style` API with the **unchanged** style. Normal composition
and suggestions remain enabled. The workaround is Android-only, does not run
for noninteractive deletions, and respects disabled conversion and explicit
overrides such as the modifier row. Other Backspace command paths are unchanged.

Resetting may discard queued IME edits, so rapid-typing checks must verify the
resulting text as well as cursor position. To opt out, set
`my/android-ime-reset-after-backspace` to `nil`. This is a targeted workaround
for the reproduced input interaction, not a claim that every possible cursor
jump has the same cause.

## Regression checks

```sh
emacs --batch -Q -l tests/android-keybar-test.el
emacs --batch -Q -l tests/android-dashboard-test.el
emacs --batch -Q -l tests/android-config-test.el
emacs --batch -Q -l tests/android-ime-backspace-test.el
```

These suites also run with native Android Emacs. Live acceptance checks cover
keyboard open/Back dismissal, complete row reclamation, manual Hide/reopen,
touches in the enlarged Esc target, bookmark touch activation, and a fresh
Emacs launch. Temporary bookmark previews are not saved as real bookmarks.
