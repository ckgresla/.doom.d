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
    print("Both surfaces changed fonts and followed the theme in both directions")
finally:
    shell("cmd", "uimode", "night", original)
