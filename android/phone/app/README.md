# Org Phone

This directory builds the app. The parent directory contains the original visual
studies. The installed package is `dev.ckg.orgphone`. It has its own Android
home and signing key. Updating the same package preserves notes. Uninstalling
it or clearing its data removes the private home, including local Git history.

## Using it

The first buffer is a disposable `~/notes/info.org` example. Its text is copied
only when the file is absent. Use the left button for buffers, recent files,
agenda and capture, and the upper right menu for shortcuts. Tap the file name
to switch buffers or the heading beside it to jump. The left cursor icon
toggles insert and normal state. The wand starts the real Emacs minibuffer.
Tap an accessory modifier once for one key, twice to lock it, or Esc to reset.
The down chevron collapses the accessory keys until the keyboard reopens.

| Normal state | Action |
| --- | --- |
| `SPC m g g`, `SPC s s` | Search headings or lines using Consult |
| `SPC b b`, `SPC f r`, `SPC .` | Buffers, recent files, find file |
| `SPC n n`, `SPC n a` | Capture to inbox, agenda |
| `SPC m t`, `SPC m x`, Tab | TODO, checkbox, fold |
| Ctrl + Enter, Ctrl + Shift + Enter | Insert an Org sibling below or above |
| `SPC t n`, `SPC t x` | Inter, JetBrains Mono NL for editor and mode line |
| `SPC t m`, `SPC t a`, `SPC t w` | Mode line, Auto Fill (initially off), visual wrapping |
| `SPC f s`, `SPC g S` | Save, local Git checkpoint |

Saved top-level Org files are checkpointed together after one second. No
network permission, remote, credentials, personal notes or external storage
access are configured. Encrypted files, nested directories, lock files, and
backups are excluded. This history is local and cannot protect against device
loss. The full desktop `+life-sync.el` workflow is separate.

## Build on this Mac

Use JDK 17 on PATH, Python 3.11+ with fonttools, Android SDK platform 35 and Build Tools
35.0.0. Set ANDROID_HOME to the SDK. Set RUNTIME to the local ARM64 GNU
Emacs 31.1 APK. The builder rejects a different digest. It reuses the APK's
resources, classes, native editor and Lisp. The new manifest, launcher and
Android controls are compiled separately. There is no C fork. Phone.java
depends on this exact runtime's initialization methods.

The builder reads the installed Doom Org autoload definitions from
`~/.emacs.d/modules` and the IME and keybar helpers from this checkout.
It reads Evil, goto-chg, Compat, Orderless, Consult and Vertico source from
`~/.emacs.d/.local/straight/build-30.2` and Inter.ttc and JetBrains Mono NL fonts from `~/Library/Fonts`.
Use `--packages` and `--fonts` to change those roots. They are local inputs
and can change between builds. Treat the APK as a personal local build.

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
python3 "$app/build.py" --runtime "$RUNTIME" --out builds/OrgPhone.apk
adb -s "$PHONE_SERIAL" install --user 0 --no-incremental -r builds/OrgPhone.apk
adb -s "$PHONE_SERIAL" shell am start --user 0 -n dev.ckg.orgphone/.Launch
```

## Regression checks

Use a disposable ARM64 Android emulator with the screen awake. The runner
installs the debug APK, stops and relaunches it and generates swipe gestures.
It requires an explicit emulator serial and checks the Android emulator flag.
The release APK omits the study files.

```sh
sh "$app/tests/git.sh" work/deps
python3 "$app/build.py" --debug --runtime "$RUNTIME" --out builds/OrgPhone-debug.apk
python3 "$app/verify.py" --serial "$EMULATOR_SERIAL" --apk builds/OrgPhone-debug.apk --out builds/bench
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
