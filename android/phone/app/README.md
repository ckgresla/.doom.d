# Phonemacs

This directory builds the app. The parent directory contains the original visual
studies. The installed package is `dev.ckg.orgphone`. It has its own Android
home and signing key. Updating the same package preserves notes. Uninstalling
it or clearing its data removes the private home, including local Git history.

## Using it

With Life installed the first buffer is `~/life/org/info.org`. An unprovisioned
installation starts in a disposable `~/notes/info.org` example. The sample
is copied only when absent. The left panel groups Commands above Recent files.
The upper right menu holds Escape, Open keyboard, and display settings. Tap the file name
to switch buffers or the heading beside it to jump. The left cursor icon
toggles insert and normal state. The star starts the real Emacs minibuffer.
Use Files → Bookmarks to jump to a saved location or set a bookmark.
The upper right menu's Escape sends C-g even during single-key prompts
and resets the window layout, preserving open buffers. Touch scrolling is
vertical with momentum by default. Touch again to brake. Toggle gliding
with `M-x phone-momentum-mode`. Customize `touch-screen-enable-hscroll` to opt in.
Tap an accessory modifier once for one key, twice to lock it, or Esc to reset.
A locked modifier is underlined. Idle mode information shares space with the
Emacs echo area. The native minibuffer expands for completion and takes over
the row while active. Inter uses fixed-width structural markers in Org.
The down chevron collapses the accessory keys until the keyboard reopens.
Use **⋯ → Open keyboard** to request it without changing Evil state.
The toolbar order is Esc, Tab, collapse, Alt, Meta, Shift, Ctrl. One-shot
and locked modifier states stay visible while using Consult.
**Files → Dashboard** opens Doom's start page, with the main note,
project search, recent files and bookmarks. The JetBrains Mono NL title
stacks DOOM above EMACS. The four Emacs buttons sit lower on the page
and move up when the keyboard opens. Android follows system appearance
from the launch window onward. A solid editor background covers the initial
Emacs drawing surface until the first editor state arrives, with an eight
second fallback so startup errors remain visible.

Tap a folded title to reveal its subtree with the keyboard closed. Tap the
expanded title or body to bring up the keyboard. Tap the star to close the
section. Stars retain Org's visibility cycle. Checkboxes, virtual indentation
and blank space keep the keyboard closed. The mode icon and minibuffer still
request it explicitly.

| Normal state | Action |
| --- | --- |
| `SPC m g g`, `SPC s s` | Search headings or lines using Consult |
| `SPC b i`, `SPC b d` | Ibuffer list of all buffers, close current buffer |
| `SPC b b`, `SPC f r`, `SPC .` | Buffers, recent files, find file |
| `SPC SPC`, `SPC p f`, `SPC p p` | Projectile file picker, same picker, switch projects |
| `SPC n n`, `SPC n a` | Capture to inbox, agenda |
| `SPC m t`, `SPC m x`, Tab | TODO, checkbox, fold |
| Shift then Tab | Org global visibility, cycling Overview → Contents → Show All → Overview |
| `z n` | Open an Org subtree in an indirect buffer with level-one spacing |
| Dired `h` / `l`, ← / → | Parent directory / open entry |
| Dired `j` / `k`, ↓ / ↑, Enter | Next / previous entry, open entry |
| Ctrl + Enter, Ctrl + Shift + Enter | Insert an Org sibling below or above |
| `SPC t n`, `SPC t x` | Inter, JetBrains Mono NL for editor and mode line |
| `SPC t m`, `SPC t a`, `SPC t w` | Mode line, Auto Fill (initially off), visual wrapping |
| `SPC t c` | Doom global fill column indicator |
| `SPC z +`, `SPC z -`, `SPC z 0` | Change or reset the default text scale |
| `SPC f p`, `SPC f P` | Find a private config file or browse the phone config |
| `SPC f s`, `SPC f S` | Save, save as |
| `SPC g S` | Sync Life under ~/life, local checkpoint under ~/notes |

Keep the Doom maps authoritative. The phone uses Doom's actual commands
for keyboard input, including normal command remapping. In Ibuffer, the
compact table is a presentation change. Marks, filters and commands remain
Ibuffer's own. A second `z n` inside a focused subtree drills down to a child.

The ellipsis menu follows the selected buffer. Pinching or using its zoom
controls changes that buffer's scale. The percentage combines local and
default scale. Tap the percentage between the zoom buttons to reset both.
During a pinch the native gesture handler still computes scale and pan.
`phone-zoom.el` skips repeated changes within a single zoom step. It
uses a bounded visual-line movement to keep the text under the fingers,
with one correction for varying line heights. The column guide in this menu is local. The fill column defaults to 80.
A guide beyond the visible width appears when you zoom out.
Soft wrapping, the guide and Auto Fill are independent.
Org uses symmetric page margins. Deeper levels take space from the left,
keeping a common right edge for soft wraps. Existing line breaks stay intact.
`phone-outline.el` adjusts indentation inside the focused view with overlays.
Edits go to the original note and retain the real number of stars.

The Android profile registers Life and the sample notes directory as
Projectile projects and uses its native Lisp indexer. Shell-dependent
commands such as building a project still require the relevant tools.

### Multilingual fallback

JetBrains Mono NL and Inter stay primary. The APK includes the full
[Noto Sans CJK JP](https://github.com/notofonts/noto-cjk) TrueType font
expected by Doom's `+android-fonts.el`, plus Noto Sans Devanagari and
Myanmar. Shared Han characters use Japanese regional shapes, including
when the surrounding text is Chinese. There is no per-sentence language
detector. `phone-fonts.el` also registers available Android Noto faces for
Indic, Southeast Asian and other scripts. Coverage outside the bundled
fonts depends on the device. These fontsets leave symbols, emoji, and
Latin text alone. The font licenses ship in the app's `~/licenses`.

### Samsung cursor control

With Samsung Keyboard's spacebar action set to cursor control, hold the
spacebar and drag. Single horizontal steps remain precise. Repeated fast
virtual arrow events accelerate to at most four characters or two visual
lines per event and are coalesced per animation frame. Hardware keyboards,
modifier chords and minibuffer navigation keep their ordinary behavior.
This is a custom curve. Samsung controls gesture recognition and thresholds.

The pinned GNU 31.1 EmacsView normally returns null for command-mode input.
That prevents Samsung from moving the caret. The build tool
`tools/CommandMode.java` replaces only that null return with a call to
`CommandInput.create`. This uses a blank virtual selection for Samsung
Keyboard and falls back to the original null result for other keyboards.
In command mode, Samsung can send the full composing sequence with each
keystroke. Only forward the new suffix, including on the final commit.
Replaying an earlier b can turn `SPC b i` into `SPC b b` and a search.
Emacs retains its native input connections for text editing and prompts.
Recheck the instruction layout and device tests before changing runtimes.

## PDF and EPUB files

Open **Files → Open from Android** to import a PDF or EPUB through Android's
picker. This stores a private copy under `~/books`, outside Life. Long-press
its Recent files entry to remove that copy. Local files opened with Emacs
`find-file` or Dired are read in place. Reading positions are saved.
Back returns to Emacs. Imported files appear by name in Recent files.

Use **Find** or Ctrl+F to search, submit with Enter, then use the arrows.
Space and Shift+Space page forward and back. PDF text search uses Android
15's PdfRenderer. Image-only scans need an OCR text layer. Pinch or
double-tap to zoom. Tap the page count to go to a page. Dark mode inverts
PDF pages including photos. **Aa** switches appearance for both formats.

EPUBs reflow continuously in an offline WebView. The reader sanitizes the
spine, omits publisher scripts and styles, and uses local images. Tap the
progress label for sections. Adjust the typeface, spacing and margins in
**Aa**, and the font size with −/+. EPUB positions are scroll fractions,
so reflow can move the exact line. The reader targets unencrypted books,
with a 2 MiB limit per XHTML section and a 20-million-character text budget.

**Mark** or `m` records a location locally and sends it to Emacs bookmarks.
Return via **Marks**, the apostrophe key, or Files → Bookmarks. These
bookmarks point to files on this installation. Keep the book available.

Browse directory opens Dired. Tap a file or directory to visit it and use the
top path to go up. Local listings use ls-lisp and leave marks, keyboard
commands, detailed listings and editable Dired under Emacs control. The home
directory contains the app's own changing state files. Refresh it manually.
Info, Help and Helpful reuse the selected window. Use the top label to return.
The mode line opens headings in Org, symbols in code and search elsewhere.

`theme.el` assigns roles to Emacs faces and maps unrecognized explicit
colors after package loading. Frame internals, literal ANSI and color
previews, and functional separator glyphs are exempt. This applies to named
faces. Packages that draw images, set inline colors or use their own native
UI can bypass it. `reader.el` contains Dired and documentation layout.
`momentum.el` continues vertical motion using device timestamps and native
Emacs pixel scrolling. The Android hooks leave desktop Doom unchanged.

## Life

Use **Files → Life directory** for Dired and **Dashboard → Open info.org**
for the main note. In a Life buffer
`SPC g S` and **Sync Life** use Doom's `my/life-sync` and its full-window
`*Life sync*` buffer. Press `q` or tap the top label to restore the previous
layout. The worker continues if the log is closed.

The phone loads Life's `org-config.el` through the existing Doom config.
Life supplies the agenda files, ID search and lifelog keys. Mobile note capture
targets the tracked `org/things.org`. Only the separate sample directory gets
automatic local Git checkpoints. Life saves stay local until an explicit sync.

The Android adapter in `life.el` asks to save modified buffers, prevents a
second simultaneous sync, and temporarily makes Life file buffers read-only.
It uses JGit and SSH in the app instead of the stock Emacs/Termux shell script.
The worker requires the configured origin and main branch, refuses a staged
index or a pending operation, fetches main and commits tracked edits only.
`my/life-sync-include-new` enables confirmation for adding untracked files.
It rebases, aborts conflicts and preserves the local checkpoint. A push runs
only with `my/life-sync-push` enabled and outgoing commits, without force.
Read the log before retrying a failure. A failed push can leave a local commit.
Changes in the separate stock Emacs checkout and other devices must be synced
independently. No personal files or SSH secrets are bundled into the APK.

The release has Internet access. SSH is pinned to the published GitHub ECDSA
host key and the Life repository in the built-in sync command. The imported
SSH identity retains its existing GitHub permissions. Its encrypted copy lives
in Android's no-backup storage, wrapped with an Android Keystore AES-GCM key.
App code can use the identity. Only install trusted builds and trusted Lisp,
including Life's own config. Git history and working files are ordinary files
inside app-private storage. GPG files remain encrypted and require a separate
working GPG configuration. External desktop tools like Magit may be unavailable.

### One-time setup

Use a private build directory and the same signing key. Build a temporary
APK with `--setup` to add the shell-only `dev.ckg.orgphone.setup` provider.
Install it in place. The provider accepts a single identity and a single
main-branch bundle. It refuses to overwrite either. On the phone, pipe the
existing unlocked OpenSSH Ed25519 identity directly from the authorized stock
Emacs account to `content write --uri content://dev.ckg.orgphone.setup/identity`.
Never print the key or transfer it over the host connection. Write an empty
stream to `/check` and poll `content read` on `/status` for `remote-<commit>`.
Use a fresh single-branch clone of origin and `git bundle create life.bundle
refs/heads/main`. Stream that private bundle to `/bundle/<commit>`. The importer
verifies the branch, HEAD, tracking ref, clean status and main note before
moving the checkout into place. Wait for `checkout-<commit>`, then install
the ordinary signed build without `--setup` and remove temporary private
bundles. Routine updates only need the ordinary build.

After a short idle period, the Android Git worker compares the current note
to HEAD or, before its first commit, the saved copy. Added lines are green,
modified lines blue and deletions red. Marks disappear after a checkpoint.
Regular top-level .org buffers under ~/notes or ~/life/org below 2 MiB use this path. The app
exchanges a temporary plaintext copy in private app storage, removes it on read
and sweeps leftovers at startup. The UI draws up to 1,200 markers per buffer.
This provides change indicators, not hunk staging or remote synchronization.

## Build on this Mac

Use JDK 17 on PATH, Python 3.11+ with fonttools, Android SDK platform 35 and Build Tools
35.0.0. Set ANDROID_HOME to the SDK. Set RUNTIME to the local ARM64 GNU
Emacs 31.1 APK. The builder rejects a different digest. It reuses the APK's
resources, classes, native editor and Lisp with the command-mode change
described above. The new manifest, launcher and
Android controls are compiled separately. There is no C fork. Phone.java
depends on this exact runtime's initialization methods.

### Doom and Android

The builder uses the local Emacs on PATH, Doom in `~/.emacs.d`, synced
autoloads in `.local/etc/@` and straight package sources in
`.local/straight/build-30.2`. Run your usual Doom sync after changing modules
or dependencies. The APK contains the selected private Lisp sources, including
`init.el`, `config.el`, `packages.el` and their companion files. Treat it as
private. It omits desktop state, custom.el, history, credentials files, native
Mac libraries and environment exports. Check the source list in
`phone_sources.py` before adding new dependencies.

`tools/modules.el` uses Doom's own module generator with the Android feature.
The real Doom early init, default bindings, active modules and user config run
on the device. `tools/early.el`, `start.el` and `mobile.el` apply phone-specific
overrides. These include native controls instead of the duplicate toolbar,
the bundled compiled Org, editor faces, a local capture destination, uncompressed
undo, and disabling the Mac reader's native save-place hooks. Package/module
changes require a rebuild. Edits to config files made on the phone survive
upgrades. When both copies change the phone keeps its edited version.
There is no automatic two-way sync of config files.

Fonts come from Inter.ttc and JetBrains Mono NL in `~/Library/Fonts`.
The launcher uses the Finder custom icon of `/Applications/Emacs.app`.
Pass `--icon /path/to/Emacs.icns` when building without that resource fork.

Run from a private build workspace outside Git. Keep the release key and
password files in builds/ private and backed up together. Future updates need
the same key. Never install the debug variant on a personal device.

```sh
app="$HOME/.doom.d/android/phone/app"
mkdir -p work/deps work/host-deps work/fallback builds
while read -r digest name url; do
  dest="work/fallback/$name"
  [ -f "$dest" ] || curl -fsSL "$url" -o "$dest" || exit 1
  printf '%s  %s\n' "$digest" "$dest" | shasum -a 256 -c - || exit 1
done < "$app/tools/fallback.txt"
for list in "$app/deps.txt" "$app/tools/host-deps.txt"; do
  dir=$(basename "$list" .txt)
  while read -r digest path; do
    dest="work/$dir/${path##*/}"
    [ -f "$dest" ] || curl -fsSL "https://repo.maven.apache.org/maven2/$path" -o "$dest"
    printf '%s  %s\n' "$digest" "$dest" | shasum -a 256 -c - || exit 1
  done < "$list"
done
python3 "$app/build.py" --runtime "$RUNTIME" --out builds/Phonemacs.apk
adb -s "$PHONE_SERIAL" install --user 0 --no-incremental -r builds/Phonemacs.apk
adb -s "$PHONE_SERIAL" shell am start --user 0 -n dev.ckg.orgphone/.Launch
```

## Regression checks

Use a disposable ARM64 Android emulator with the screen awake. The runner
installs the debug APK, stops and relaunches it and generates swipe gestures.
It requires an explicit emulator serial and checks the Android emulator flag.
The release APK omits the study files.

```sh
sh "$app/tests/git.sh" work/deps
python3 "$app/build.py" --debug --runtime "$RUNTIME" --out builds/Phonemacs-debug.apk
python3 "$app/verify.py" --serial "$EMULATOR_SERIAL" --apk builds/Phonemacs-debug.apk --out builds/bench
```

Each run records the APK digest, runtime, device, host conditions, workload
digest, assertions and timing samples in runs.json. Review summary.md for
medians and ranges. Retain failed samples. Compare like devices and workloads.
The minimal profile still loads Org and the same search packages during the
study. The mobile profile adds Evil, styling, the UI bridge and cached
heading candidates. Check cold collection separately from repeat calls. The
renderer distribution includes swipes and gives no direct measure of IME or
input-to-display latency. Reproduce a slow case with both profiles and inspect
a trace before deciding whether the fault is in Lisp, Android or native code.

The 60-sample pinch replay records `pinch_sample_ms` and
`counters.pinch_remaps`. The mobile profile must apply exactly six scale
changes and return to the initial zoom without editing any text.

After timing, the runner starts a separate debug session. The audit compares
leader bindings in Org, text and Emacs Lisp with the actual loaded Doom
leader map before command remapping. It exercises nested Org focus, Ibuffer,
killing the child, and script coverage in both fonts. On Samsung, also
test the soft keys in a new empty buffer. Use `SPC b i`, `q` and `SPC b d`,
then check that the buffer no longer exists. Hardware key events alone
cannot exercise the phone keyboard's composition path.

The `ui` object in
`runs.json` records which modes initialized, exemptions, light/dark face
violations, and the start position, speed in px/s, end position and horizontal
offset for a coast and a tap to brake. These checks exercise a sample of major
modes and all loaded named faces. Loading a mode does not test every command
or its external dependencies.

Before a release, verify the first leader sequence leaves the file unchanged,
a nested checkbox gets a sibling through the actual soft keyboard, filtered
M-x results are tappable, both fonts track the mode line and the same sample
survives an in-place install. Use synthetic notes only. Never reset an existing
personal installation to make a test pass.

With the signed app open in normal state at the start of the bundled sample,
keyboard closed, use the disposable OrgPhone AVD at 1080x2400 and 420 dpi.
This Pillow test switches the system theme temporarily, switches fonts, and
captures both surfaces. It checks contrast, text presence and changed pixels.
Inspect the saved images for typography. These thresholds assume the sample
and screen dimensions above.

```sh
python3 "$app/tests/appearance.py" --serial "$EMULATOR_SERIAL" --out builds/appearance
```

On macOS, check cold starts on the disposable OrgPhone AVD with its dark
wallpaper and synthetic files. This checks median brightness in every captured
frame. The light test allows the transition from the launcher. The test also
checks the final background. Confirm the app opens successfully using the
keyboard test below.

```sh
(
  set -e
  phone_adb() { adb -s "$EMULATOR_SERIAL" "$@"; }
  test "$(phone_adb shell getprop ro.kernel.qemu | tr -d '\r')" = 1
  test "$(phone_adb emu avd name | head -1 | tr -d '\r')" = OrgPhone
  original=$(phone_adb shell cmd uimode night | tr -d '\r' | awk '{print $NF}')
  trap 'phone_adb shell cmd uimode night "$original"' EXIT
  swiftc "$app/tests/startup.swift" -o builds/check-startup
  for mode in dark light; do
    if test "$mode" = dark; then night=yes; else night=no; fi
    phone_adb shell cmd uimode night "$night"
    phone_adb shell am force-stop dev.ckg.orgphone
    phone_adb shell input keyevent HOME
    sleep 1
    phone_adb shell 'screenrecord --size 540x1200 --time-limit 7 /data/local/tmp/start.mp4 & pid=$!; sleep .7; am start -n dev.ckg.orgphone/.Launch; wait "$pid"'
    phone_adb pull /data/local/tmp/start.mp4 "builds/start-$mode.mp4"
    builds/check-startup "$mode" "builds/start-$mode.mp4"
  done
)
```

For keyboard parity, start from the same fresh sample with the standard
English Gboard layout on this AVD. The test checks the two centered
title lines and four lower dashboard rows, then opens the note by touch without
raising the keyboard. It then compares the visible buffer
after repeated accessory Shift then Tab with Android Shift+Tab key events.
It checks actual keyboard visibility for controls and text, visits Dired
with Gboard, arrows and Enter, and compares star positions after `z n`.
The batch tests cover editing in the focused view and restoring indentation.

```sh
emacs -Q --batch -l "$app/tests/outline.el" -f ert-run-tests-batch-and-exit
python3 "$app/tests/keyboard.py" --serial "$EMULATOR_SERIAL" --out builds/keyboard
```
