"""Visual smoke test for a disposable 1080x2400, 420dpi OrgPhone AVD."""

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
pkg = "dev.ckg.orgphone"


def adb(*command):
    return subprocess.check_output(["adb", "-s", args.serial, *command], timeout=25)


def shell(*command):
    return adb("shell", *command).decode().strip()


def focused():
    if pkg not in shell("dumpsys window | grep mCurrentFocus="):
        raise RuntimeError("Editor must be in front")


def snapshot(label, dark, key):
    focused()
    shell("input", "keyevent", "KEYCODE_SPACE", "KEYCODE_T", key)
    time.sleep(1)
    focused()
    data = adb("exec-out", "screencap", "-p")
    (args.out / f"{label}.png").write_bytes(data)
    im = Image.open(io.BytesIO(data)).convert("L")
    # These rectangles include the once-gray fringes, between Org lines.
    for strip in [(38, 385, 52, 400), (1044, 385, 1078, 400)]:
        if (
            ImageStat.Stat(im.crop(strip)).extrema[0][1]
            - ImageStat.Stat(im.crop(strip)).extrema[0][0]
            > 4
        ):
            raise AssertionError(f"Fringe differs from page {label} {strip}")
    centers = []
    for left, right in ((0, 160), (920, 1080)):
        area = im.crop((left, 135, right, 250))
        mask = area.point(lambda px: 255 if (px > 195 if dark else px < 36) else 0)
        bounds = mask.getbbox()
        if not bounds:
            raise AssertionError(f"Missing high contrast menu control {label}")
        centers.append((bounds[1] + bounds[3]) / 2)
    if abs(centers[0] - centers[1]) > 1:
        raise AssertionError(f"Menu icon centers differ {centers}")
    crops = []
    for rect in [(54, 255, 874, 395), (140, 2215, 720, 2327)]:
        region = im.crop(rect)
        background = ImageStat.Stat(region).median[0]
        if (background < 65 if dark else background > 200) is False:
            raise AssertionError(f"Wrong theme in {label} at {rect}")
        amount = sum(
            n for i, n in enumerate(region.histogram()) if abs(i - background) > 80
        )
        if amount < (6800 if rect[1] == 255 else 800):
            raise AssertionError(
                f"Check for blank text or missing glyphs in {label} at {rect}"
            )
        crops.append(region)
    return crops


if (
    not args.serial.startswith("emulator-")
    or shell("getprop", "ro.kernel.qemu") != "1"
    or adb("emu", "avd", "name").splitlines()[0] != b"OrgPhone"
    or not shell("wm", "size").endswith("1080x2400")
    or not shell("wm", "density").endswith("420")
):
    raise SystemExit("Requires the disposable OrgPhone AVD")
focused()
original = shell("cmd", "uimode", "night").split()[-1]
if original not in ("yes", "no", "auto"):
    raise SystemExit("Unexpected night mode")
try:
    for mode in ("no", "yes", "no"):
        shell("cmd", "uimode", "night", mode)
        time.sleep(1)
        mono = snapshot(mode + "-mono", mode == "yes", "KEYCODE_X")
        inter = snapshot(mode + "-inter", mode == "yes", "KEYCODE_N")
        for a, b in zip(mono, inter):
            if ImageStat.Stat(ImageChops.difference(a, b)).mean[0] < 4:
                raise AssertionError("Font switch did not change rendered text")
    shell("input", "swipe", "1020", "929", "100", "929", "480")
    time.sleep(0.65)
    focused()
    after = Image.open(io.BytesIO(adb("exec-out", "screencap", "-p"))).convert("L")
    if (
        ImageStat.Stat(
            ImageChops.difference(after.crop((54, 255, 874, 395)), inter[0])
        ).mean[0]
        > 3
    ):
        raise AssertionError("Sideways swipe displaced editor text")
    # Keep a screenshot of a real selected TODO, including its indent.
    shell("input keyevent SPACE T X; sleep .5; input keyevent KEYCODE_1 KEYCODE_7; input text G")
    time.sleep(2)
    for mode in ("no", "yes"):
        shell("cmd", "uimode", "night", mode)
        time.sleep(1)
        focused()
        data = adb("exec-out", "screencap", "-p")
        (args.out / (mode + "-todo.png")).write_bytes(data)
        im = Image.open(io.BytesIO(data)).convert("RGB")
        pixels = im.crop((135, 1025, 235, 1070)).getcolors(maxcolors=5000)
        red = sum(n for n, (r, g, b) in pixels if r - g > 55 and r - b > 40)
        if red < 120 or im.getpixel((920, 1045)) == im.getpixel((920, 1095)):
            raise AssertionError("Selected TODO lost its color or row highlight")
    shell("input", "text", "gg")
    print("TODO and row highlight coexisted in light and dark themes")
    print("Menu alignment, contrast, fringe and horizontal swipe checks passed")
    print("Both surfaces changed fonts and followed the theme in both directions")
finally:
    shell("cmd", "uimode", "night", original)
