# Phonemacs

This directory builds the app. The parent directory contains the original visual
studies. The installed package is `dev.ckg.orgphone`. It has its own Android
home and signing key. Updating the same package preserves notes. Uninstalling
it or clearing its data removes the private home, including local Git history.

## Using it

The first buffer is a disposable `~/notes/info.org` example. Its text is copied
only when the file is absent. Use the left button for buffers, recent files,
agenda and capture, and the upper right menu for shortcuts. Tap the file name
to switch buffers or the heading beside it to jump. The left cursor icon
toggles insert and normal state. The star starts the real Emacs minibuffer.
The full-screen Files panel lists local bookmarks and recent files across
modes. Use Set bookmark to add one. The upper right menu's Escape sends C-g even during single-key prompts
and resets the window layout, preserving open buffers. Touch scrolling is
vertical with momentum by default. Touch again to brake. Toggle gliding
with `M-x phone-momentum-mode`. Customize `touch-screen-enable-hscroll` to opt in.
Tap an accessory modifier once for one key, twice to lock it, or Esc to reset.
A locked modifier is underlined. Idle mode information shares space with the
Emacs echo area. The native minibuffer expands for completion and takes over
the row while active. Inter uses fixed-width structural markers in Org.
The down chevron collapses the accessory keys until the keyboard reopens.

| Normal state | Action |
| --- | --- |
| `SPC m g g`, `SPC s s` | Search headings or lines using Consult |
| `SPC b b`, `SPC f r`, `SPC .` | Buffers, recent files, find file |
| `SPC n n`, `SPC n a` | Capture to inbox, agenda |
| `SPC m t`, `SPC m x`, Tab | TODO, checkbox, fold |
| Shift then Tab | Org global visibility, cycling Overview → Contents → Show All → Overview |
| Dired `h` / `l`, ← / → | Parent directory / open entry |
| Dired `j` / `k`, ↓ / ↑, Enter | Next / previous entry, open entry |
| Ctrl + Enter, Ctrl + Shift + Enter | Insert an Org sibling below or above |
| `SPC t n`, `SPC t x` | Inter, JetBrains Mono NL for editor and mode line |
| `SPC t m`, `SPC t a`, `SPC t w` | Mode line, Auto Fill (initially off), visual wrapping |
| `SPC t c` | Doom global fill column indicator |
| `SPC z +`, `SPC z -`, `SPC z 0` | Change or reset the default text scale |
| `SPC f p`, `SPC f P` | Find a private config file or browse the phone config |
| `SPC f s`, `SPC f S` | Save, save as |
| `SPC g S` | Local Git checkpoint in ~/notes, Life command elsewhere |

The ellipsis menu follows the selected buffer. Pinching or using its zoom
controls changes that buffer's scale. The percentage combines local and
default scale. Tap the percentage between the zoom buttons to reset both.
The column guide in this menu is local. Set fill column uses Emacs’s
`set-fill-column`. A guide beyond the visible width appears when you zoom
out or lower the column. The two Doom writing views still target 80 columns.
Soft wrapping, the guide and Auto Fill are independent.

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

Saved top-level Org files are checkpointed together after one second. No
network permission, remote, credentials, personal notes or external storage
access are configured. Encrypted files, nested directories, lock files, and
backups are excluded. This history is local and cannot protect against device
loss. The full desktop `+life-sync.el` workflow needs
an actual Git executable, a checkout and credentials. None are provisioned.
Doom packages that launch external tools, including Magit, may be unavailable.
No stock Emacs bookmarks or other user data are imported.

After a short idle period, the Android Git worker compares the current note
to HEAD or, before its first commit, the saved copy. Added lines are green,
modified lines blue and deletions red. Marks disappear after a checkpoint.
Only regular top-level .org buffers below 2 MiB use this path. The app
exchanges a temporary plaintext copy in private app storage, removes it on read
and sweeps leftovers at startup. The UI draws up to 1,200 markers per buffer.
This provides change indicators, not hunk staging or remote synchronization.

## Build on this Mac

Use JDK 17 on PATH, Python 3.11+ with fonttools, Android SDK platform 35 and Build Tools
35.0.0. Set ANDROID_HOME to the SDK. Set RUNTIME to the local ARM64 GNU
Emacs 31.1 APK. The builder rejects a different digest. It reuses the APK's
resources, classes, native editor and Lisp. The new manifest, launcher and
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
mkdir -p work/deps builds
while read -r digest path; do
  dest="work/deps/${path##*/}"
  [ -f "$dest" ] || curl -fsSL "https://repo.maven.apache.org/maven2/$path" -o "$dest"
  printf '%s  %s\n' "$digest" "$dest" | shasum -a 256 -c - || exit 1
done < "$app/deps.txt"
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

After timing, the runner starts a separate debug session. The `ui` object in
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

For keyboard parity, start from the same fresh sample with the standard
English Gboard layout on this AVD. The test compares the visible buffer
after repeated accessory Shift then Tab with Android Shift+Tab key events.
It also visits Dired and navigates with Gboard, arrows and Enter.

```sh
python3 "$app/tests/keyboard.py" --serial "$EMULATOR_SERIAL" --out builds/keyboard
```
