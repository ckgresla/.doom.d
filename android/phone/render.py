"""Render phone UI studies from an Org fixture, without opening personal notes."""

import argparse
import json
import os
import re
import subprocess
from functools import lru_cache
from pathlib import Path
from types import SimpleNamespace

from PIL import Image, ImageDraw, ImageFilter, ImageFont

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("output", type=Path)
parser.add_argument("--fonts", type=Path, default=Path.home() / "Library/Fonts")
args = parser.parse_args()
base = args.fonts
out = args.output
out.mkdir(exist_ok=True, parents=True)
fixture = Path(__file__).with_name("fixture.el")
rows = json.loads(
    subprocess.check_output(
        [os.environ.get("EMACS", "emacs"), "-Q", "--batch", "-l", str(fixture)]
    )
)
# Query the same completion engines used by the Doom profile.
emacs = [os.getenv("EMACS", "emacs"), "-Q", "--batch"]
version = subprocess.check_output(
    emacs + ["--eval", "(princ emacs-version)"], text=True
).strip()
build = Path(
    os.getenv(
        "DOOM_BUILD", Path.home() / ".emacs.d/.local/straight" / f"build-{version}"
    )
)
loads = [
    arg
    for package in ("compat", "orderless", "vertico")
    for arg in ("-L", str(build / package))
]
sessions = json.loads(
    subprocess.check_output(
        emacs + loads + ["-l", str(fixture.with_name("completions.el"))]
    )
)
mx = dict(zip(("recent", "org", "multi", "fill"), sessions, strict=True))
S = 2.5


def px(v):
    return round(v * S)


def coords(*v):
    return tuple(map(px, v))


W, H = 432, 936
width, height = coords(W, H)


@lru_cache(None)
def face(size, w, fam):
    if fam == "m":
        weight = {400: "Regular", 500: "Medium", 600: "SemiBold", 700: "Bold"}[w]
        return ImageFont.truetype(str(base / f"JetBrainsMonoNL-{weight}.ttf"), px(size))
    f = ImageFont.truetype(str(base / "InterVariable.ttf"), px(size))
    f.set_variation_by_axes(
        [w if a["name"] == b"Weight" else a["default"] for a in f.get_variation_axes()]
    )
    return f


def color(dark):
    if dark:
        return SimpleNamespace(
            bg="#18181B",
            fg="#F4F4F5",
            body="#D4D4DA",
            muted="#AAAAB5",
            faint="#8F8F9C",
            rule="#313137",
            model="#222226",
            cast="#24242B",
            hint="#C9CBFF",
            sky="#96CDFB",
            good="#95D7A7",
            red="#F28FAD",
            accent="#ABA6EC",
            focus="#2E2D3D",
            kb="#222225",
            keys="#38383E",
            other="#303036",
            keyrow="#28282E",
            cursor="#C9CBFF",
            link="#96CDFB",
        )
    return SimpleNamespace(
        bg="#FFFFFF",
        fg="#1E1E23",
        body="#36363D",
        muted="#666671",
        faint="#767680",
        rule="#E6E6EB",
        model="#F6F6F8",
        cast="#F9F9FB",
        hint="#675A9F",
        sky="#3F78B5",
        good="#407956",
        red="#B44B59",
        accent="#8278B8",
        focus="#F1F0FA",
        kb="#EDEDF0",
        keys="#FFFFFF",
        other="#DDDEE4",
        keyrow="#F2F2F5",
        cursor="#6B5CA6",
        link="#3F78B5",
    )


def write(x, y, s, size=15, c=None, w=400, fam="m", a="l"):
    ft = face(size, w, fam)
    D.text(coords(x, y), s, fill=c or p.body, font=ft, anchor=a + "s")
    return x + ft.getlength(s) / S


def measure(s, size=15, w=400, fam="m"):
    return face(size, w, fam).getlength(s) / S


def rect(x, y, u, v, c, r=0):
    if r:
        D.rounded_rectangle(coords(x, y, u, v), px(r), fill=c)
    else:
        D.rectangle(coords(x, y, u, v), fill=c)


def line(x, y, u, v, c, w=1):
    D.line(coords(x, y, u, v), fill=c, width=max(1, px(w)))


def circle(x, y, r, c):
    D.ellipse(coords(x - r, y - r, x + r, y + r), fill=c)


def ring(x, y, r, c, w=1.2):
    D.ellipse(coords(x - r, y - r, x + r, y + r), outline=c, width=px(w))


def path(points, c, w=1.3):
    D.line([coords(x, y) for x, y in points], fill=c, width=px(w), joint="curve")


def system():
    rect(0, 0, W, 39, p.bg)
    write(24, 26, "9:41", 14, p.fg, 620, "i")
    for i in range(4):
        rect(348 + i * 3.8, 24 - i * 2.8, 350 + i * 3.8, 26, p.fg, 0.7)
    for r in [4, 7, 10]:
        D.arc(coords(375 - r, 26 - r, 375 + r, 26 + r), 223, 317, fill=p.fg, width=4)
    circle(375, 25, 1, p.fg)
    D.rounded_rectangle(coords(391, 16, 410, 26), px(2.5), outline=p.fg, width=3)
    rect(393, 18, 405, 24, p.fg, 1)
    rect(411, 19, 412, 23, p.fg, 0.45)


def nav(k):
    if k == 0:
        rect(0, 911, W, H, p.bg)
    rect(160, 924, 272, 928, p.faint, 2)


size = 14.8
cell = measure("0", size)
left = 18
assert all(abs(measure("0", size, w) - cell) < 0.001 for w in (400, 500, 600, 700))


def gx(column):
    return left + column * cell


def mono(col, y, s, c, w=400):
    return write(gx(col), y, s, size, c, w)


def keyboard(y, press, visible=True):
    rect(0, y, W, H, p.kb)
    if visible:
        rect(0, y, W, y + 50, p.bg)
        x = 6
        for label, ww in zip(
            ["Esc", "Tab", "Ctrl", "Shift", "Meta", "Alt", "hide"],
            [62, 62, 62, 62, 62, 62, 48],
        ):
            active = label == press
            col = p.bg if active else p.fg
            rect(
                x + 1.8,
                y + 5,
                x + ww - 1.8,
                y + 45,
                p.cursor if active else p.keyrow,
                7,
            )
            if label == "hide":
                mid = x + ww / 2
                path([(mid - 5, y + 23), (mid, y + 28), (mid + 5, y + 23)], col, 1.4)
            else:
                write(x + ww / 2, y + 29.4, label, 13.3, col, 500, "m", "m")
            x += ww
        y += 50

    def key(x, b, w, s, other=False):
        active = (
            press == s
            or press == "SPC"
            and s == "English"
            or press == "RET"
            and s == "enter"
        )
        col = p.bg if active else p.fg
        rect(
            x + 2.4,
            b,
            x + w - 2.4,
            b + 45,
            p.cursor if active else p.other if other else p.keys,
            7,
        )
        mid = x + w / 2
        if s == "shift":
            path(
                [
                    (mid - 9, b + 23),
                    (mid, b + 14),
                    (mid + 9, b + 23),
                    (mid + 4, b + 23),
                    (mid + 4, b + 31),
                    (mid - 4, b + 31),
                    (mid - 4, b + 23),
                    (mid - 9, b + 23),
                ],
                col,
                1.45,
            )
        elif s == "del":
            path(
                [
                    (mid - 10, b + 22),
                    (mid - 4, b + 15),
                    (mid + 9, b + 15),
                    (mid + 9, b + 29),
                    (mid - 4, b + 29),
                    (mid - 10, b + 22),
                ],
                col,
            )
            line(mid - 1, b + 19, mid + 5, b + 25, col)
            line(mid - 1, b + 25, mid + 5, b + 19, col)
        elif s == "enter":
            path([(mid + 8, b + 16), (mid + 8, b + 24), (mid - 8, b + 24)], col, 1.7)
            path([(mid - 3, b + 19), (mid - 8, b + 24), (mid - 3, b + 29)], col, 1.7)
        elif len(s) > 1:
            write(mid, b + 27.4, s, 13.5, col if active else p.muted, 510, "i", "m")
        else:
            write(mid, b + 29, s, 21, col, 440, "i", "m")

    for i, row in enumerate(["qwertyuiop", "asdfghjkl", "zxcvbnm"]):
        left = (W - 42 * len(row)) / 2
        for j, s in enumerate(row):
            key(
                left + 42 * j,
                y + 7 + i * 52,
                42,
                s.upper() if press.isupper() and len(press) == 1 else s,
            )
    key(6, y + 111, 56, "shift", True)
    key(370, y + 111, 56, "del", True)
    for x, w, s in [
        (6, 61, "?123"),
        (67, 44, ","),
        (111, 206, "English"),
        (317, 43, "."),
        (360, 66, "enter"),
    ]:
        key(x, y + 163, w, s, s in ("?123", "enter"))
    path([(30, y + 223), (36, y + 229), (42, y + 223)], p.muted, 1.4)


def ui(x, y, s, sz=14, c=None, w=500, align="l"):
    return write(x, y, s, sz, c or p.fg, w, "i", align)


def faceText(x, y, s, sz=14, c=None, w=500, align="l"):
    return write(x, y, s, sz, c or p.body, w, family, align)


def roundedStroke(x, y, w, h, r, c, stroke=1.55):
    D.rounded_rectangle(coords(x, y, x + w, y + h), px(r), outline=c, width=px(stroke))


def ico(name, x, y, c=None, w=1.65, scale=1):
    c = c or p.fg

    def L(*points):
        path([(x + i * scale, y + j * scale) for i, j in points], c, w)
        for i, j in (points[0], points[-1]):
            circle(x + i * scale, y + j * scale, 0.5 * w, c)

    def R(i, j, r):
        ring(x + i * scale, y + j * scale, r * scale, c, w)

    if name == "menu":
        roundedStroke(x - 10, y - 8, 20, 16, 3.5, c, w)
        L((-3, -7), (-3, 7))
    if name == "more":
        for j in [-6, 0, 6]:
            circle(x + j, y, 1.6, c)
    if name == "down":
        L((-4, -2), (0, 2), (4, -2))
    if name == "close":
        L((-5, -5), (5, 5))
        L((-5, 5), (5, -5))
    if name == "search":
        R(-1.8, -1.7, 6)
        L((3, 3), (8, 8))
    if name == "file":
        L((-6, -9), (1, -9), (7, -3), (7, 9), (-6, 9), (-6, -9))
        L((1, -9), (1, -3), (7, -3))
        L((-3, 1), (3, 1))
        L((-3, 5), (1, 5))
    if name == "folder":
        L((-9, -7), (-3, -7), (0, -4), (9, -4), (9, 7), (-9, 7), (-9, -7))
    if name == "buffer":
        roundedStroke(x - 9, y - 5, 14, 13, 2.5, c, w)
        L((-5, -9), (7, -9), (9, -7), (9, 3))
    if name == "bookmark":
        L((-6, -8), (6, -8), (6, 9), (0, 4), (-6, 9), (-6, -8))
    if name == "history":
        D.arc(coords(x - 8, y - 8, x + 8, y + 8), 190, 493, fill=c, width=px(w))
        L((-9, -7), (-9, -1), (-4, -1))
        L((0, -4), (0, 0), (4, 2))
    if name == "plus":
        L((0, -7), (0, 7))
        L((-7, 0), (7, 0))
    if name == "pen":
        L((-8, 8), (-7, 3), (5, -9), (9, -5), (-3, 7), (-8, 8))
        L((2, -6), (6, -2))
    if name == "save":
        L((-8, -8), (4, -8), (8, -4), (8, 8), (-8, 8), (-8, -8))
        L((-4, 7), (-4, 1), (4, 1), (4, 7))
        L((-4, -8), (-4, -3), (2, -3), (2, -8))
    if name == "check":
        L((-6, 0), (-2, 4), (6, -4))
    if name == "task":
        roundedStroke(x - 8, y - 8, 16, 16, 4, c, w)
        L((-4, 0), (-1, 3), (4, -3))
    if name == "org":
        for j, l in [(-6, 8), (0, 4), (6, 7)]:
            L((-3, j), (l, j))
            circle(x - 8, y + j, 1.1, c)
    if name == "git":
        R(-4, -6, 2)
        R(-4, 6, 2)
        R(5, -5, 2)
        L((-4, -4), (-4, 4))
        L((5, -3), (5, -1), (3, 1), (-2, 1), (-4, 3))
    if name == "go":
        L((-3, -5), (2, 0), (-3, 5))
    if name == "return":
        L((6, -5), (6, 2), (-6, 2))
        L((-2, -2), (-6, 2), (-2, 6))
    if name == "pin":
        L(
            (-1, -8),
            (8, 1),
            (5, 1),
            (1, 5),
            (1, 8),
            (-8, -1),
            (-5, -1),
            (-1, -5),
            (-1, -8),
        )
        L((-4, 4), (-8, 8))
    if name == "cmd":
        L((-7, -6), (-1, 0), (-7, 6))
        L((1, 6), (8, 6))
    if name == "time":
        R(0, 0, 8)
        L((0, -4), (0, 0), (4, 2))
    if name == "calendar":
        roundedStroke(x - 8, y - 7, 16, 15, 3, c, w)
        L((-4, -9), (-4, -5))
        L((4, -9), (4, -5))
        L((-8, -2), (8, -2))
    if name == "sync":
        D.arc(coords(x - 8, y - 8, x + 8, y + 8), 196, 348, fill=c, width=px(w))
        D.arc(coords(x - 8, y - 8, x + 8, y + 8), 16, 168, fill=c, width=px(w))
        L((8, -7), (8, -1), (2, -1))
        L((-8, 7), (-8, 1), (-2, 1))
    if name == "type":
        L((-9, 6), (-3, -8), (3, 6))
        L((-7, 2), (1, 2))
        L((3, -2), (10, -2))
        L((6.5, -2), (6.5, 6))

    if name == "wand":
        wand(x, y, c)
    if name == "wrap":
        L((-8, -6), (8, -6))
        L((-8, 0), (5, 0), (8, 2), (8, 4), (5, 6), (0, 6))
        L((2.5, 3.5), (0, 6), (2.5, 8.5))
        L((-8, 6), (-5, 6))
    if name == "bar":
        roundedStroke(x - 9, y - 7, 18, 14, 3, c, w)
        L((-8, 2), (8, 2))


def wand(x, y, ink, active=False):
    """Draw the rounded tool at 12x before sampling to the phone grid."""
    k = 12
    icon = Image.new("RGBA", (32 * k, 32 * k))
    draw = ImageDraw.Draw(icon)
    paper = p.bg

    def cap(a, b, r, color):
        a, b, r = round((16 + a) * k), round((16 + b) * k), round(r * k)
        draw.rounded_rectangle((a, 16 * k - r, b, 16 * k + r), r, fill=color)

    cap(-10.7, 10.7, 2.35, ink)
    cap(3.3, 9.45, 1.08, paper)
    draw.rectangle(
        (round(19.35 * k), round(14.92 * k), round(22 * k), round(17.08 * k)),
        fill=paper,
    )
    icon = icon.rotate(46, resample=Image.Resampling.BICUBIC)
    if active:
        draw = ImageDraw.Draw(icon)
        for cx, cy, r in [(-5, -6.5, 4), (4.1, -12.4, 2.1), (9, 3.5, 3)]:
            draw.polygon(
                [
                    ((16 + cx + u * r) * k, (16 + cy + v * r) * k)
                    for u, v in [
                        (0, -1),
                        (0.27, -0.27),
                        (1, 0),
                        (0.27, 0.27),
                        (0, 1),
                        (-0.27, 0.27),
                        (-1, 0),
                        (-0.27, -0.27),
                    ]
                ],
                fill=ink,
            )
    icon = icon.resize(coords(32, 32), Image.Resampling.LANCZOS)
    im.paste(icon, coords(x - 16, y - 16), icon)


def cursor_icon(x, y, mode, ink):
    """A block cursor, insertion caret and selection with two handles."""
    if mode == "normal":
        rect(x - 7.5, y - 8, x + 7.5, y + 8, ink, 4)
        for dx in (-2.6, 2.6):
            rect(x + dx - 0.9, y - 2, x + dx + 0.9, y + 1.6, p.bg, 0.85)
    elif mode == "insert":
        # Flared ends of the text caret.
        for sign in (-1, 1):
            path(
                [
                    (x - 5, y + sign * 8),
                    (x - 2, y + sign * 8),
                    (x, y + sign * 6),
                    (x + 2, y + sign * 8),
                    (x + 5, y + sign * 8),
                ],
                ink,
                1.75,
            )
            for dx in (-5, 5):
                circle(x + dx, y + sign * 8, 0.8, ink)
        line(x, y - 6, x, y + 6, ink, 1.9)
    else:
        rect(x - 7, y - 5.5, x + 7, y + 5.5, "#525257" if night else "#D9D9DE", 1)
        for sign in (-1, 1):
            line(x + sign * 7, y - sign * 5.5, x + sign * 7, y + sign * 7, ink, 1.5)
            circle(x + sign * 7, y + sign * 7, 2.25, ink)
            rect(x + sign * 2.3 - 0.8, y - 1.7, x + sign * 2.3 + 0.8, y + 1.7, ink, 0.8)


def toolbar():
    # Both actions have transparent 48 dp hit regions.
    ico("menu", 30, 62, p.fg, 1.7)
    ico("more", 402, 62, p.fg, 1.8)


def modebar(mode, y, heading, dirty=False, active=False):
    ink = "#FFFFFF" if night else "#000000"
    line(16, y - 21, W - 16, y - 21, p.rule, 0.65)
    cursor_icon(30, y, mode, ink)
    if active:
        circle(W - 30, y, 18, p.model)
    wand(W - 30, y, ink, active)
    start = 57
    end = faceText(start, y + 5, "info.org", 14, p.fg, 600)
    if dirty:
        circle(end + 7, y, 2, ink)
    ico("go", end + 19, y, p.faint, 1.35, 0.8)
    left = end + 36
    while measure(heading, 14, 400, family) > W - 62 - left:
        heading = heading.rstrip("…")[:-1] + "…"
    faceText(left, y + 5, heading, 14, p.muted, 400)


def orgtext(kind, limit):
    document = list(rows)
    at = 13
    if kind == "armed":
        at = 8
    if kind == "continued":
        document[4] = [1, "** Contact sheets [1/4]"]
        document.insert(8, [4, "- [ ] "])
        at = 9
    heading = next(
        line.lstrip("* ").split(" [")[0]
        for _, line in reversed(document[:at])
        if line.startswith("*")
    )
    skip = {15, 25, 27, 45, 46, 47}
    if kind == "continued":
        skip = {n + 1 for n in skip}

    start = 117 - (100 if kind in mx else 0)
    for rownum, (n, pre, txt) in enumerate(
        [(i, a, b) for i, (a, b) in enumerate(document, 1) if i not in skip]
    ):
        y = start + rownum * 20
        if y + 6 > limit:
            break
        depth = len(txt) - len(txt.lstrip("*"))
        if depth:
            lev = depth
        if not txt or y < 110:
            continue
        if n == at and kind in ("normal", "pressed"):
            rect(0, y - 15, W, y + 4, p.cast)
        for i in range(lev - int(bool(depth))):
            x = gx(i * 2 + 0.5)
            line(x, y - 15, x, y + 5, p.rule, 0.65)
        if depth:
            col = 2 * (lev - 1)
            mono(col, y, "*", [p.hint, p.accent, p.sky][lev - 1], 700)
            x = gx(col + 2)
            title = txt[lev + 1 :]
            if title.startswith("TODO "):
                x = faceText(x, y, "TODO ", size, p.red, 700)
                title = title[5:]
            split = re.split(r"( :film:| \[\d+/\d+\])", title)
            x = faceText(x, y, split[0], size, p.fg, 700 if lev < 3 else 600)
            if len(split) > 1:
                faceText(x, y, split[1], size, p.muted, 400)
            if (n - int(kind == "continued")) in (14, 24, 26, 44):
                write(x, y, " …", size, p.muted)
        elif txt.startswith("- ["):
            checked = txt[3] == "X"
            mono(pre, y, "-", p.muted)
            mono(pre + 2, y, txt[2:5], p.good if checked else p.muted, 500)
            end = faceText(
                gx(pre + 6), y, txt[6:], size, p.muted if checked else p.body, 400
            )
            if at == n and kind in ("armed", "continued"):
                rect(end + 0.5, y - 14, end + 2, y + 3, p.cursor)
        elif txt.startswith("SCHEDULED"):
            mono(pre, y, "SCHEDULED:", p.muted)
            mono(pre + 11, y, txt.split(" ", 1)[1], p.sky)
        else:
            if kind == "visual" and n in (12, 13):
                offset = measure("Softer blacks. ", size, 400, family) if n == 12 else 0
                rect(
                    gx(pre) + offset,
                    y - 15,
                    gx(pre) + measure(txt, size, 400, family),
                    y + 5,
                    "#41414B" if night else "#DEDFE5",
                    2,
                )
            if n == at and kind == "edit":
                txt += " Try matte."
            block = n == at and kind in ("normal", "pressed")
            end = faceText(gx(pre), y, txt[:-1] if block else txt, size, p.body, 400)
            if block:
                rect(
                    end,
                    y - 14.5,
                    end + measure(".", size, 400, family),
                    y + 4,
                    p.cursor,
                )
                faceText(end, y, ".", size, p.bg, 400)
            if n == at and kind == "edit":
                rect(end + 0.5, y - 14, end + 2, y + 3, p.cursor)

    return heading


def floatbox(x, y, x2, y2, r, fill):
    shadow = Image.new("L", im.size)
    ImageDraw.Draw(shadow).rounded_rectangle(
        coords(x, y + 2, x2, y2 + 3), px(r), fill=50 if night else 24
    )
    im.paste(
        "#06050E", (0, 0, width, height), shadow.filter(ImageFilter.GaussianBlur(px(7)))
    )
    rect(x, y, x2, y2, fill, r)
    roundedStroke(x, y, x2 - x, y2 - y, r, p.rule, 0.65)


def dim():
    im.paste(
        Image.blend(im, Image.new("RGB", im.size, "#05050C"), 0.44 if night else 0.23)
    )


def sheet(y):
    floatbox(-1, y, W + 1, H + 44, 28, p.bg)
    rect(195, y + 10, 237, y + 14, p.rule, 2)


def group(x, y, text):
    ui(x, y, text, 13, p.muted, 580)


def action(x, y, icon, label, key="", right=408, selected=False):
    if selected:
        rect(x - 17, y - 22, right + 10, y + 22, p.focus, 13)
    ico(icon, x, y, p.hint if selected else p.muted, 1.55)
    ui(
        x + 29,
        y + 5,
        label,
        15.2,
        p.hint if selected else p.fg,
        570 if selected else 490,
    )
    if key == "go":
        ico("go", right - 5, y, p.muted)
    elif key:
        write(right, y + 4, key, 12.4, p.muted, 400, "m", "r")


def drawer():
    dim()
    rect(-40, 0, 344, H, p.bg, 28)
    write(24, 26, "9:41", 14, p.fg, 620, "i")
    ui(23, 75, "Life", 23, p.fg, 650)
    circle(307, 67, 18, p.model)
    ico("close", 307, 67, p.muted)
    rect(17, 103, 327, 149, p.model, 23)
    ico("search", 41, 126, p.muted)
    ui(61, 131, "Find a file", 15, p.muted, 460)
    write(304, 130, "SPC .", 12, p.muted, 400, "m", "r")
    for i, row in enumerate(
        [
            ("buffer", "Open buffers", "SPC b b"),
            ("bookmark", "Bookmarks", "go"),
            ("calendar", "Agenda", "SPC n a"),
        ]
    ):
        action(37, 188 + 49 * i, *row, right=305)
    line(22, 323, 320, 323, p.rule, 0.65)
    group(23, 365, "Recent files")
    write(305, 365, "SPC f r", 12.4, p.muted, 400, "m", "r")
    for i, name in enumerate(
        [
            "info.org",
            "inbox.org",
            "projects.org",
            "journal.org",
            "reading.org",
            "prints.org",
        ]
    ):
        action(37, 402 + 49 * i, "file", name, right=315, selected=i == 0)
    action(37, 870, "plus", "Capture", "SPC n n", right=305)


def actions():
    dim()
    # Anchor the menu to its trigger so the editor remains visible.
    circle(402, 62, 19, p.bg)
    ico("more", 402, 62, p.fg, 1.8)
    floatbox(68, 91, 420, 614, 22, p.bg)
    for i, row in enumerate(
        [
            ("org", "Find a heading", "SPC m g g"),
            ("search", "Search buffer", "SPC s s"),
            ("task", "Change TODO state", "SPC m t"),
            ("pen", "Capture", "SPC n n"),
            ("save", "Save buffer", "SPC f s"),
            ("sync", "Sync Life", "SPC g S"),
            ("type", "Writing font", "go"),
            ("bar", "Hide mode line", "SPC t m"),
            ("wrap", "Turn on Auto Fill", "SPC t a"),
            ("wand", "All commands", "M-x"),
        ]
    ):
        cy = 124 + i * 48 + 10 * (i >= 4) + 10 * (i >= 6) + 10 * (i >= 9)
        if i in (4, 6, 9):
            line(86, cy - 29, 402, cy - 29, p.rule, 0.7)
        action(96, cy, *row, right=400)


def command_prompt(state):
    """Keep the Vertico prompt, count, history order and match faces."""
    data = mx[state]
    y = 296  # Keep the prompt still while candidates narrow.
    rect(0, y, W, 650, p.bg)
    line(0, y, W, y, p.rule, 1)
    write(18, y + 33, data["count"], 13, p.muted, 500)
    x = write(94, y + 34, "M-x ", 15, p.hint, 600)
    x = write(x, y + 34, data["query"], 15, p.fg)
    rect(x + 1, y + 19, x + 2.6, y + 37, p.cursor)
    ico("close", 402, y + 28, p.muted)
    line(16, y + 54, W - 16, y + 54, p.rule, 0.65)
    keys = {
        "auto-fill-mode": "SPC t a",
        "visual-line-mode": "SPC t w",
        "org-toggle-checkbox": "SPC m x",
        "org-capture": "SPC n n",
        "org-todo": "SPC m t",
        "org-toggle-inline-images": "C-c C-i",
    }
    for i, runs in enumerate(data["items"]):
        label = "".join(chunk for chunk, _ in runs)
        binding = keys.get(label, "")
        cy = y + 83 + 48 * i
        if not i:
            rect(9, cy - 22, W - 9, cy + 22, p.focus, 10)
        x = 20
        for chunk, face_id in runs:
            ink = (
                (p.hint if face_id == "orderless-match-face-0" else p.sky)
                if face_id
                else p.fg
            )
            x = write(x, cy + 5, chunk, 14.6, ink, 700 if face_id else 400)
        if binding and x + 15 + measure(binding, 12.3) < W - 20:
            write(W - 20, cy + 4.5, binding, 12.3, p.muted, 400, "m", "r")
        assert x < W - 12, label
    keyboard(650, "")


def prompt(variant):
    dim()
    y = 318
    sheet(y)
    rect(16, y + 30, 416, y + 78, p.model, 24)
    lead, query, key, section = {
        "jump": ("Heading", "co", "SPC m g g", "info.org"),
        "switch": ("Buffer", "", "SPC b b", "Open buffers"),
    }[variant]
    x = write(34, y + 60, lead, 15, p.hint, 600)
    x = write(x + 13, y + 60, query, 15, p.fg, 400)
    rect(x + 1, y + 44, x + 2.5, y + 63, p.cursor)
    if not query:
        ui(
            x + 10,
            y + 59,
            "Find a buffer",
            14,
            p.muted,
            440,
        )
    ico("close", 392, y + 54, p.muted)
    group(26, y + 109, section)
    write(404, y + 109, key, 12, p.muted, 400, "m", "r")
    items = {
        "jump": [("Contact sheets", "5"), ("Cotton rag", "11")],
        "switch": [
            ("inbox.org", "Org"),
            ("projects.org", "Org"),
            ("journal.org", "Org"),
            ("*Life sync*", "Log"),
        ],
    }[variant]
    if variant == "jump":
        for j, (label, position) in enumerate(items):
            cy = y + 153 + j * 69
            if j == 0:
                rect(14, cy - 29, 418, cy + 30, p.focus, 14)
            ico("org", 37, cy, p.hint if j == 0 else p.muted)
            faceText(61, cy - 2, label, 15, p.fg, 600)
            ui(
                61,
                cy + 18,
                "Studio notes" if j == 0 else "Studio notes  ›  Print tests",
                12.5,
                p.muted,
                470,
            )
            write(401, cy + 4, position, 12, p.muted, 400, "m", "r")
        keyboard(650, "")
        return
    for i, (label, binding) in enumerate(items):
        cy = y + 145 + i * 48
        if i == 0:
            rect(14, cy - 22, 418, cy + 22, p.focus, 14)
        c = p.hint if i == 0 else p.muted
        ico("file", 37, cy, c, 1.5)
        write(
            61,
            cy + 5,
            label,
            13.6 if len(label) > 21 else 14.2,
            p.fg,
            600 if i == 0 else 400,
        )
        write(401, cy + 4, binding, 12, c, 500 if i == 0 else 400, "m", "r")
    keyboard(650, "")


def fonts():
    dim()
    sheet(573)
    ui(25, 630, "Writing font", 19, p.fg, 650)
    circle(392, 623, 17, p.model)
    ico("close", 392, 623, p.muted)
    for i, (label, binding, fam) in enumerate(
        [("JetBrains Mono NL", "SPC t x", "m"), ("Inter", "SPC t n", "i")]
    ):
        cy = 685 + i * 66
        if family == fam:
            rect(15, cy - 29, 417, cy + 29, p.focus, 16)
        if family == fam:
            ico("check", 38, cy, p.hint, 2)
        write(62, cy + 5, label, 15, p.fg, 600, fam)
        write(397, cy + 5, binding, 12.5, p.muted, 400, "m", "r")
    line(24, 803, 408, 803, p.rule, 0.7)
    action(37, 844, "type", "Restore buffer view", "", right=400)


def tasks():
    dim()
    sheet(392)
    ui(25, 448, "Order samples", 19, p.fg, 650)
    circle(392, 441, 17, p.model)
    ico("close", 392, 441, p.muted)
    group(25, 490, "Change TODO state")
    write(401, 490, "SPC m t", 12.5, p.muted, 400, "m", "r")
    for i, (label, key) in enumerate(
        [("TODO", "t"), ("STRT", "s"), ("WAIT", "w"), ("HOLD", "h"), ("DONE", "d")]
    ):
        y = 534 + 54 * i
        color = p.red if i == 0 else p.good if i == 4 else p.body
        if i == 0:
            rect(15, y - 24, 417, y + 24, p.focus, 15)
        if i == 0:
            ico("check", 37, y, p.hint)
        write(62, y + 5, label, size, color, 600)
        write(398, y + 5, key, 14, p.muted, 400, "m", "r")
    line(24, 785, 408, 785, p.rule, 0.65)
    action(37, 827, "org", "All states", "go", right=402)


def shot(fam, dark, kind, show_mode_line=True):
    global family, night, p, im, D
    family = fam
    night = dark
    p = color(night)
    im = Image.new("RGB", (width, height), p.bg)
    D = ImageDraw.Draw(im)
    edit = kind in ("edit", "armed", "continued")
    toolbar()
    bottom = 650 if edit else 911
    limit = 284 if kind in mx else bottom - (54 if show_mode_line else 12)
    heading = orgtext(kind, limit)
    if show_mode_line and kind not in mx:
        modebar(
            "insert" if edit else "visual" if kind == "visual" else "normal",
            bottom - 21,
            heading,
            dirty=kind in ("edit", "continued"),
            active=kind == "pressed",
        )
    if edit:
        keyboard(650, "Ctrl" if kind == "armed" else "")
    system()
    if kind == "drawer":
        drawer()
    if kind == "actions":
        actions()
    if kind == "fonts":
        fonts()
    if kind == "tasks":
        tasks()
    if kind in mx:
        command_prompt(kind)
    if kind in ("switch", "jump"):
        prompt(kind)
    nav(1 if edit or kind in mx or kind in ("switch", "jump") else 0)
    return im


def pair(a, b, name):
    pad = 60
    canvas = Image.new("RGB", (2 * width + pad * 3, height + pad * 2), "#EAEAED")
    mask = Image.new("L", (width, height), 0)
    ImageDraw.Draw(mask).rounded_rectangle(
        (0, 0, width - 1, height - 1), radius=66, fill=255
    )
    for i, frame in enumerate([shot(*a), shot(*b)]):
        x = pad + i * (width + pad)
        canvas.paste(frame, (x, pad), mask)
    canvas.resize((1560, 1640), Image.Resampling.LANCZOS).save(out / (name + ".png"))


pair(("m", False, "normal"), ("m", False, "edit"), "01-cursors")
pair(("i", True, "visual"), ("i", True, "edit"), "02-selection")
pair(("m", False, "pressed"), ("m", False, "recent"), "03-wand")
pair(("m", True, "org"), ("m", True, "multi"), "04-orderless")
pair(("m", False, "drawer"), ("m", False, "actions"), "05-menus")
pair(("m", False, "recent"), ("m", False, "fill"), "06-fill")
pair(("m", False, "armed"), ("m", False, "continued"), "07-ctrl-enter")
pair(("m", False, "edit"), ("m", False, "edit", False), "08-toggle")
pair(("m", False, "switch"), ("i", False, "fonts"), "09-buffers-and-type")
pair(("i", True, "jump"), ("m", True, "tasks"), "10-org")
