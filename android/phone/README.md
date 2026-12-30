# Android phone UI

The [keybar](../../+android-keybar.el) is loaded by the Android Doom profile.
The theme, mode line, menus and command sheet shown here are design previews.
They do not require an APK, network access, Git credentials, or access to any personal notes.

## Rebuild locally

From the Doom repository root, use Emacs with the installed Vertico, Orderless and Compat packages, Python 3.10+ and Pillow
(tested with 12.1.1). The renderer expects JetBrainsMonoNL-Regular.ttf,
JetBrainsMonoNL-Medium.ttf, JetBrainsMonoNL-SemiBold.ttf,
JetBrainsMonoNL-Bold.ttf and InterVariable.ttf in a single directory.

```sh
python3 android/phone/render.py /tmp/doom-screens --fonts "$HOME/Library/Fonts"
emacs -Q --batch -l tests/android-keybar-test.el
emacs -Q --batch -l tests/android-config-test.el
# Optional integration test using the installed Doom packages
build="$HOME/.emacs.d/.local/straight/build-$(emacs -Q --batch --eval '(princ emacs-version)')"
emacs -Q --batch -L "$build/hide-mode-line" -L "$build/visual-fill-column" \
  -l android/phone/writing-test.el -l tests/android-config-test.el
emacs -Q --batch -l android/phone/org-test.el -l tests/android-keybar-test.el
```

The renderer calls Emacs to measure the Org indentation of [a synthetic buffer](fixture.el),
then draws ten pairs of screenshots. The keyboard and touch states are simulated.
Pairs 03, 04 and 06 use [Emacs completion data](completions.el) with synthetic history.
Orderless supplies the match faces and Vertico sorts candidates and formats counts.
The command table comes from a clean batch session with Org loaded. The total
can differ from a live Doom session. Shortcut annotations are examples from this profile.
Set `DOOM_BUILD` to the package build directory if it differs from
`~/.emacs.d/.local/straight/build-<emacs-version>`. Set
`EMACS` to select a different Emacs executable. Set `DOOM_ROOT` if the Doom
installation used by the integration test is outside `~/.emacs.d`. To test with a
particular Org version, put `-L /path/to/org` before the first `-l`.

The integration test feeds toolbar events through Emacs's key reader and runs the installed
Doom command with its Org binding in a temporary buffer. Android IME delivery must
still be tested on the device. See [keyboard details](../../docs/android-ui.md).

## Editor design

**Org layout.** Keep Doom's indented view and hide the leading stars. Each level shows its last star, followed by a space and the heading. The body and its wrapped lines start under the heading text. Nested stars sit one indent farther in. For example, “Cotton rag” belongs inside “Print tests,” which belongs inside “Studio notes.” The other headings at the same depth share the same left edge. The faint guides sit inside the indentation. They are display-only. Editing, copying, saving and unfolding operate on the original Org text.

**Text grid.** Use JetBrains Mono NL at a single size throughout the Org buffer, including every heading level, stars, tags, TODO states, checkboxes and timestamps. Use weight and color to show the hierarchy. Keep one space between the TODO keyword and title. Keep each blank line in the file as exactly one empty row. Use the default line metrics, with zero added space above and below headings. Switch both buffer and mode line to Inter with `SPC t n` and back to JetBrains Mono NL with `SPC t x`. Keep indentation on the Org grid in either face.

The 1080 × 2340 source frames use 37 px type with a 50 px baseline step from the font's measured ascent and descent. With the current menu and mode line, the reference grid shows 37 rows with the keyboard closed and 24 with it open. On the phone, use the actual Emacs frame metrics at the selected zoom. Let Org supply the two-cell indentation and wrap prefixes. Verify that bold and regular faces have the same advance and that Android taps map to the correct character across all indent levels.

Follow the Android system theme through the existing Doom appearance hook. Use white and graphite (`#FFFFFF` and `#18181B`), charcoal and light gray for text, restrained periwinkle and sky for hierarchy, rose for TODO and mint for completion. Use a single low-contrast rule between editor and modeline. Keep Org tags, cookies, checkboxes, scheduled timestamps and fold ellipses inline.

**Menu and mode line.** The top-left drawer contains recent files and open buffers. Tap the top-right ellipsis for Quick commands directly below the button. The mode line is 42 dp tall above a 50 dp modifier row. Small monochrome icons represent the block cursor, insertion caret and visual selection. Keep a generous touch area around the wand. Show sparkles only during its press. Align the buffer name and nearest Org heading on the left. Tap the buffer name to switch buffers, the heading to search, or the wand for M-x. A dot marks unsaved changes. Hide the entire row when Emacs hides the mode line.

**Phone writing defaults.** In Android Org buffers, soft wrapping fits text to the window. Auto Fill starts off, leaving the stored line breaks alone. Turning it on restores the existing 80-column policy. The writing views follow mode line visibility across font changes by default. An explicit `DOOM_WRITING_HIDE_MODELINE` setting still takes precedence.

**Minibuffer.** Keep Vertico and Consult. M-x shows the current index and total before the prompt. Use the active command history and Orderless highlights. Keep the prompt stationary as results narrow. Pass selection, Return and cancellation to Emacs. Search results and buffer candidates expand from the echo area above the keyboard. A selected row gets a faint background and a slim marker. Match text and parent headings help distinguish identically named entries. Keep the note visible while typing. Return restores the selected editor window and reveals the chosen heading. Cancel restores the prior point. Keep actual Emacs splits, window navigation and popup dismissal.

## Bindings and gestures

These are the intended phone bindings. Confirm the active maps on the target Doom revision at build time. Leader sequences start in Evil Normal. The Org local leader is `SPC m`.

| Action | Keys or touch |
| --- | --- |
| Open a bookmark | Tap the name on the Doom dashboard |
| Find a heading in the current file | `SPC m g g` → `consult-org-heading`. Type to narrow, then `RET` or tap a result |
| Cycle the subtree at point | `Tab` on a heading, or tap its visible star |
| Toggle a checkbox and refresh its parent count | `SPC m x` runs `org-toggle-checkbox` on the list item |
| Change the TODO state | `SPC m t` runs `org-todo`. Choose `d` for DONE in the fast selector |
| Cycle the whole outline | `Shift` then `Tab` |
| Move through the document | Drag vertically to scroll, tap to place point, or use `C-d` and `C-u` in Normal |
| Enter or leave Insert | `i` at point, `A` at end of line, `Esc` to finish |
| Switch buffers | `SPC b b`, then type or tap a match |
| Find a notes file or capture | `SPC n f` or `SPC n n` |
| Save | `SPC f s` or `C-x C-s` |
| Sync Life or inspect the current run | `SPC g S` opens `*Life sync*`. Use `q` to restore your windows |
| Run a command | Tap the wand or use `Meta` then `x` |
| Toggle the mode line for this buffer | `SPC t m` |
| Toggle Auto Fill for this buffer on Android | `SPC t a` |
| Toggle soft wrapping | `SPC t w` |
| Insert an Org sibling below | `Ctrl` then Enter sends `[C-return]` to `+org/insert-item-below` |
| Insert above or add a subheading | `Ctrl+Shift+Enter` or `Ctrl+Meta+Enter` |
| Quit a prompt | `C-g`, or the existing two-stage Evil Escape behavior |
| Hide the accessory row | Tap the down chevron. Reopen the keyboard to restore it |

Keep **Esc · Tab · Ctrl · Shift · Meta · Alt** and a collapse chevron. Tap to arm a modifier, double-tap to lock and tap again to release. Alt remains distinct from Meta. Respect manual hiding until the keyboard reopens. Preserve touch target height and restore the editor area when the keyboard closes. Keep Android Back available to dismiss the keyboard.

## Touch scrolling acceptance test

The Android Org hook enables `touch-screen-precision-scroll` locally. The test covers signed pixel deltas through the Emacs touch dispatcher. Frame delivery, fling behavior and input latency remain unmeasured.

1. Load `android/phone/scroll-study.el` from the Doom repository with `M-x load-file`. Run `M-x phone-scroll-study`. This creates a disposable buffer of 2,000 synthetic sections, including nested headings, checkboxes, soft wraps and long lines. It does not visit a notes file.
2. Run `M-x phone-scroll-study-toggle` to switch between line and pixel movement from the same heading. Use `M-x phone-scroll-study-reset` to repeat the current path. Discard the buffer when done.
3. Compare slow one-finger tracking, rapid reversals, short flicks, flings and immediate stops. Repeat with the keyboard open and closed and while crossing folded text. Check that taps still place point correctly, selection handles remain attached, no input arrives late and scrolling never edits text.
4. On the same phone at the same refresh rate, capture frame timelines for five matching passes per path. Separate cold fontification from warmed runs. Measure time to first motion, missed frame deadlines and the longest run of late frames. Compare the same gestures in a known smooth app. Treat repeated stalls, visible stepping and delayed stops as release blockers. If frame deadlines slip, separate touch delivery, Lisp redisplay and fontification, bitmap transfer and Android drawing before tuning. Keep buffer contents out of traces.

## Implementation recipe

1. **Establish the build and baseline.** The [GNU Emacs mirror](https://github.com/emacs-mirror/emacs/tree/76cfe701693b5adb45bdf9f911c9141c7756b985) baseline is on `emacs-31` at `76cfe701693b5adb45bdf9f911c9141c7756b985`. Compare that branch to the version currently on the Galaxy before pinning the release base. Build an upstream ARM64 APK first using the instructions in `java/INSTALL`, SDK 36, Android Build Tools 36, OpenJDK, and NDK r27 or newer. Use the Mac if the baseline builds. Use a reproducible GNU/Linux build if the host toolchain is the blocker. Keep the source fork and the user configuration as distinct changes so upstream fixes are easy to merge. Install a separately signed build under its own application ID alongside stock Emacs. Check manifest authorities, intent actions, JNI class names, asset paths, and upgrade behavior before settling the package-name change.
2. **Reproduce the two input problems independently.** Generate a long-line Org fixture with comparable size and heading counts. Measure cold and warm visit to usable input, time to first paint, and time from the last leader key to first heading results. Exercise Samsung Keyboard, Gboard, and a physical keyboard. Log durations, sizes, selection offsets, and focus generations, with no buffer text in traces. Separate file I/O, Org fontification, heading lookup, startup hooks, and IME work. The inspected upstream branch already has a special case for a zero-hint, unmonitored extract request. Establish which request and code path the Galaxy actually hits before changing the extraction policy.
3. **Fix input correctness before tuning speed.** Reuse existing Android input-connection generation checks and test for stale callbacks after a buffer or focus change. Establish the intended Evil state after major-mode setup, before accepting hardware keys. Route taps through Emacs and confirm the minibuffer owns input while Consult is active. If extraction is still expensive, bound or avoid the relevant request while preserving the IME's expected selection and UTF-16 offsets, monitored updates, and composing range. Add regression checks for emoji, accents, paste, backspace at a distant point, rapid switching, and composition across rotation. For the reported leader issue, assert the first line and buffer modification tick remain unchanged after the query and jump.
4. **Style existing Emacs surfaces.** Apply the phone faces and spacing through a small Android-only Doom module. Use Org indentation and fontification, a compact Doom modeline, and the existing Vertico minibuffer. Keep point, selection, undo, bookmarks and folds under Emacs control. Check the baseline and cell width for every Org face, including the leading star and inline TODO keyword, at normal and enlarged text scales. Bind taps on Org stars to the normal Org cycle command. A drag cancels tap dispatch. Verify touch hit testing at each text scale. Profile the existing scroll path and tune frame pacing using measured traces. Limit native changes to issues that need Android integration, including IME generation, keyboard visibility and touch delivery.
5. **Trim the phone configuration.** Retain Doom's Org, Evil, Consult, Vertico, dashboard, writing faces, keybar and Life sync modules. Carry over the info.org long-line exemption, initial fontification override, post-visit conversion reconciliation and targeted Backspace reset until each replacement passes its regression tests. Skip PDF and development tooling on the phone. Keep desktop configuration independent. Use native IME insets where available to drive keybar visibility, including floating keyboards and split screen.
6. **Integrate Git with the phone sandbox.** The current Doom setup uses a shared UID to call Termux binaries. A separately signed fork needs its own Git integration. Validate an app-owned Git backend in a throwaway clone. Prefer a packaged Git executable if the Android process, HTTPS and certificate checks, and 16 KB page requirements pass. Keep credentials in platform-protected storage, with access scoped to the selected private repo. Port the existing Life sync semantics before enabling unattended sync. The current workflow checkpoints tracked edits, rebases onto the fetched upstream, preserves the local checkpoint on conflict, and pushes without force.
7. **Make sync live while the app is in use.** Save locally first. Coalesce saved edits and run one asynchronous sync per repository, with manual `SPC g S` and a best-effort retry after reconnection or resume. Fetch and prepare a candidate off the editor's working files. Apply it only against the same local revision and after rechecking affected buffers and disk contents. If the user has edited since the snapshot, keep the newer edit and retry. Never reload a dirty buffer over its contents. Show transient sync status in the echo area and details in the existing `*Life sync*` buffer. If a run is active, `SPC g S` should show that log. On conflict keep both revisions available and let the user open a merge buffer. Push only after a clean merge or explicit resolution. Test this against a fixture remote before connecting Life. Keep existing `.gpg` files as opaque Git blobs in sync. A credential-storage review is a separate follow-up.
8. **Verify before moving to the daily install.** Run targeted Lisp and Android regression tests, exercise a clean and conflicting round trip against a disposable Git remote, and smoke-test the signed APK on an emulator. On the Galaxy, compare baseline and fork using the same fixture and keyboard. Capture cold/warm timings, first-keystroke correctness, IME transfer size, and frame pacing. Compare median and tail latency over repeated runs. The first acceptance gates are zero unexpected edits in the focus regressions, bounded extraction in the slow Samsung path, and no synchronous Git work on the editor thread. Test offline edit → reconnect → remote verification, denied credentials, two-device conflicts, rotation, light/dark changes, back navigation, and split windows with the IME visible. Only start using Life after the fixture workflow passes and the clone, sync scope, and recovery path are verified.
