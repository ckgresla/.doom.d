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


def check_ime(expected):
    if "mInputShown=" + str(expected).lower() not in shell("dumpsys input_method"):
        raise AssertionError(f"Expected keyboard visible={expected}")


if (not args.serial.startswith("emulator-") or shell("getprop ro.kernel.qemu") != "1"
        or adb("emu", "avd", "name").splitlines()[0] != b"OrgPhone"
        or not shell("wm size").endswith("1080x2400")
        or not shell("wm density").endswith("420")):
    raise SystemExit("Requires disposable OrgPhone AVD, 1080x2400 at 420 dpi")

# Find ink bands instead of relying on theme-specific colors or font metrics.
def bands(values):
    result = []
    for i, value in enumerate(values):
        if value:
            if not result or i > result[-1][1] + 1:
                result.append([i, i])
            else:
                result[-1][1] = i
    return result


def dashboard_layout(home):
    bg = home.getpixel((12, 670))
    mask = home.point(lambda v: 255 if abs(v - bg) > 55 else 0)
    title = mask.crop((0, 260, 1080, 980))
    words = bands(title.getprojection()[1])
    if len(words) != 2:
        raise AssertionError("Expected DOOM above EMACS")
    center = 260 + (words[0][0] + words[1][1]) / 2
    if not 0.23 <= center / home.height <= 0.31:
        raise AssertionError("Expected the title near the top quarter")
    for (top, bottom), letters in zip(words, (4, 5)):
        glyphs = bands(title.crop((0, top, 1080, bottom + 1)).getprojection()[0])
        if len(glyphs) != letters or abs((glyphs[0][0] + glyphs[-1][1]) / 2 - 540) > 6:
            raise AssertionError("Expected centered, spaced letters on each title line")
        if glyphs[-1][1] - glyphs[0][0] < home.width / 4:
            raise AssertionError("Dashboard lettering is too small")
    # The horizontal inset varies with the device's font metrics.
    buttons = mask.crop((0, 980, home.width, home.height - 140))
    bounds = buttons.getbbox()
    if not bounds:
        raise AssertionError("No dashboard actions")
    icons = buttons.crop((bounds[0], 0, bounds[0] + 65, buttons.height))
    rows = bands(icons.getprojection()[1])
    if len(rows) != 4 or rows[0][0] + 980 < 1320:
        raise AssertionError("Expected all four buttons in the lower half")
    return 980 + sum(rows[0]) // 2


def check_dashboard():
    before = snapshot("before-dashboard", "true")
    check_ime(False)
    snapshot("commands", "input tap 79 192")
    home = snapshot("dashboard", "input tap 186 354; sleep 1.4")
    check_ime(False)
    first_row = dashboard_layout(home)
    after = snapshot("open-main", f"input tap 366 {first_row}")
    check_ime(False)
    if difference(before, after, (80, 275, 950, 1400)) > 1:
        raise AssertionError("Dashboard did not return to the sample file")
    print("Stacked dashboard title, lower actions, Open info.org and hidden keyboard verified")


# Start in the unmodified bundled note with the keyboard closed.
check_dashboard()
for name, coords in [("blank", "320 426"), ("indent", "77 332"), ("past-text", "980 333")]:
    expanded = snapshot(name, "input tap " + coords)
    check_ime(False)
for target, star, title, top in [("leaf", "151 765", "310 765", 794),
                                 ("parent", "108 714", "250 714", 744)]:
    box = (85, top, 909, 1100)
    folded = snapshot(target + "-fold", "input tap " + star)
    check_ime(False)
    if difference(folded, expanded, box) < 3:
        raise AssertionError("Star failed to close " + target)
    for action in ("first", "second"):
        tapped = snapshot(target + "-" + action, "input tap " + title)
        check_ime(action == "second")
        if difference(tapped, expanded, box) > 1:
            raise AssertionError(f"{target} should be expanded after {action} tap")
    snapshot(target + "-dismiss", "input keyevent BACK")
    check_ime(False)
    closed = snapshot(target + "-close", "input tap " + star)
    check_ime(False)
    if difference(closed, folded, box) > 1:
        raise AssertionError("Star failed to reclose " + target)
    snapshot(target + "-restore", "input tap " + title)
    check_ime(False)
print("Folded titles opened without IME, second taps allowed editing, stars closed both subtrees")
snapshot("body", "input tap 246 332")
check_ime(True)
snapshot("dismiss", "input keyevent BACK")
check_ime(False)
print("Org controls and whitespace stayed quiet, visible body text opened the keyboard")

tab = "input tap 250 1452"
contact = snapshot("contact", "input tap 273 476")
check_ime(True)
local = (65, 507, 1010, 1170)
for name, command in [("accessory", tab), ("hardware", "input keyevent TAB")]:
    folded = snapshot(name + "-local-fold", command)
    restored = snapshot(name + "-local-open", command)
    if (difference(contact, folded, local) < 3
            or difference(contact, folded, (80, 315, 950, 435)) > 1
            or difference(contact, restored, local) > 1):
        raise AssertionError(name + " Tab must cycle only the current entry")
print("Toolbar and hardware Tab toggled a single heading")

# Compare buffer pixels, excluding clock, blinking cursor, echo area and IME.
baseline = snapshot("initial", "input tap 321 290")
check_ime(True)
body = (65, 308, 1010, 1190)
shift_tab = "input tap 842 1452; sleep .12; " + tab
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
notes = snapshot("notes", "input tap 78 195; sleep .5; input tap 218 480")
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

# Restore Show All, focus the second-level Print tests heading and compare
# the star positions to the top two levels of the original page.
# Returning from Dired interrupts the Shift+Tab sequence. Use Doom's zR
# to expand all levels regardless of the previous cycle state.
restored = snapshot("restore", "input keyevent Z; input keycombination 59 46")
if difference(baseline, restored, body) > 1:
    raise AssertionError("Expected the expanded sample before testing z n")
focused = snapshot("focus", "input tap 250 714; sleep .45; input keyevent Z N")


def star_x(img, y):
    bg = img.getpixel((38, y))
    return min(x for x in range(45, 198)
               if any(abs(img.getpixel((x, row)) - bg) > 65 for row in range(y-13, y+14)))


for original_y, focused_y in [(282, 282), (475, 330)]:
    if abs(star_x(baseline, original_y) - star_x(focused, focused_y)) > 2:
        raise AssertionError("z n failed to rebase the heading hierarchy")
print("z n moved the subtree to level-one spacing and retained child indentation")

# Drill down a second time, visit the real Ibuffer, then close the child.
# A Consult minibuffer or a warning covering the mode line is a failure.
def current_buffer():
    import xml.etree.ElementTree as ET
    xml = adb("exec-out", "uiautomator", "dump", "/dev/tty").split(b"</hierarchy>")[0]
    root = ET.fromstring(xml + b"</hierarchy>")
    return next((n.get("text", "") for n in root.iter("node")
                 if n.get("content-desc") == "Switch buffer"), "")


nested = snapshot("nested", "input keyevent J Z N")
child = current_buffer()
if "Cotton rag" not in child or abs(star_x(nested, 282) - star_x(baseline, 282)) > 2:
    raise AssertionError("Nested z n did not expose Cotton rag as the root")
snapshot("ibuffer", "input keyevent SPACE B I; sleep 1.5")
if current_buffer() != "*Ibuffer*":
    raise AssertionError("SPC b i must open Ibuffer")
snapshot("return-child", "input keyevent Q")
if current_buffer() != child:
    raise AssertionError("Ibuffer q must restore the focused buffer")
snapshot("close-child", "input keyevent SPACE B D")
if current_buffer() != "info.org":
    raise AssertionError("SPC b d must close the focused child and return to its base")
print("Nested focus, Ibuffer, q and closing the current buffer passed")
