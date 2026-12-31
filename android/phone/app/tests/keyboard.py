"""Exercise the actual Android accessory buttons and Gboard on OrgPhone."""
import argparse
import io
import subprocess
import time
from pathlib import Path

from PIL import Image, ImageChops, ImageStat

parser = argparse.ArgumentParser()
parser.add_argument("--serial", required=True)
parser.add_argument("--out", type=Path, required=True)
args = parser.parse_args()
args.out.mkdir(parents=True, exist_ok=True)


def adb(*parts):
    return subprocess.check_output(["adb", "-s", args.serial, *parts], timeout=20)


def shell(cmd):
    return adb("shell", cmd).decode().strip()


def snapshot(label, action):
    if "dev.ckg.orgphone" not in shell("dumpsys window | grep mCurrentFocus="):
        raise RuntimeError("Phonemacs must be in front")
    shell(action)
    time.sleep(.75)
    data = adb("exec-out", "screencap", "-p")
    (args.out / (label + ".png")).write_bytes(data)
    return Image.open(io.BytesIO(data)).convert("L")


def difference(a, b, box):
    return ImageStat.Stat(ImageChops.difference(a.crop(box), b.crop(box))).mean[0]


if (not args.serial.startswith("emulator-") or shell("getprop ro.kernel.qemu") != "1"
        or adb("emu", "avd", "name").splitlines()[0] != b"OrgPhone"
        or not shell("wm size").endswith("1080x2400")
        or not shell("wm density").endswith("420")):
    raise SystemExit("Requires disposable OrgPhone AVD, 1080x2400 at 420 dpi")

# Start in the unmodified bundled note with the keyboard closed. Compare
# actual buffer pixels, excluding clock, blinking cursor, echo area and IME.
baseline = snapshot("initial", "input tap 321 290")
body = (65, 308, 1010, 1190)
tab = "input tap 250 1452"
shift_tab = "input tap 542 1452; sleep .12; " + tab
physical = "input keycombination 59 61"
overview = snapshot("overview", shift_tab)
contents = snapshot("contents", shift_tab)
full = snapshot("all", shift_tab)
again = snapshot("overview-again", shift_tab)
if (difference(full, baseline, body) > 1 or difference(again, overview, body) > 1
        or min(difference(a, b, body) for a, b in
               [(overview, full), (contents, full), (overview, contents)]) < 4):
    raise AssertionError("Expected Overview → Contents → Show All → Overview")
for name, expected in [("contents", contents), ("all", full), ("overview", overview)]:
    if difference(snapshot("keyboard-" + name, physical), expected, body) > 1:
        raise AssertionError("Hardware Shift+Tab disagrees at " + name)
print("Toolbar and hardware Shift+Tab cycled the same three views")

# Open notes via the Files panel, then navigate using real Gboard taps.
notes = snapshot("notes", "input tap 78 195; sleep .5; input tap 218 385")
parent = snapshot("parent", "input tap 640 1875")  # h
directory = (30, 264, 1015, 1140)
if difference(parent, notes, directory) < 2:
    raise AssertionError("Dired h did not go up")
for name, action, expected in [
    ("reopen", "input keyevent K J L", notes),
    ("left", "input keyevent DPAD_LEFT", parent),
    ("right", "input keyevent DPAD_RIGHT", notes),
    ("up", "input keyevent H", parent),
    ("gboard-l", "input tap 920 1875", notes),
    ("last-entry", "input keyevent J J", notes),
    ("enter", "input keyevent ENTER", overview),
]:
    actual = snapshot(name, action)
    if difference(actual, expected, body if name == "enter" else directory) > 1:
        raise AssertionError("Dired failed at " + name)
print("Dired navigation and Enter returned to the folded note")
