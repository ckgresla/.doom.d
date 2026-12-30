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
        L((-7, 6), (2, -3), (4, -1), (-5, 8), (-7, 6))
        L((0, -1), (2, 1))
        for cx, cy, r in [(-3.8, -4.6, 3.3), (6, -6.5, 2.1), (5.7, 4.5, 2.5)]:
            D.polygon(
                [
                    coords(x + cx + a * r, y + cy + b * r)
                    for a, b in [
                        (0, -1),
                        (0.26, -0.26),
                        (1, 0),
                        (0.26, 0.26),
                        (0, 1),
                        (-0.26, 0.26),
                        (-1, 0),
                        (-0.26, -0.26),
                    ]
                ],
                fill=c,
            )
    if name == "wrap":
        L((-8, -6), (8, -6))
        L((-8, 0), (5, 0), (8, 2), (8, 4), (5, 6), (0, 6))
        L((2.5, 3.5), (0, 6), (2.5, 8.5))
        L((-8, 6), (-5, 6))
    if name == "bar":
        roundedStroke(x - 9, y - 7, 18, 14, 3, c, w)
        L((-8, 2), (8, 2))
    if name == "nib":
        L((-9, 9), (-6, -2), (4, -6), (7, -3), (3, 6), (-9, 9))
        L((2, -7), (5, -10), (10, -5), (7, -2))
        R(-1, 1, 2.3)
        L((-8, 8), (-2.5, 2.5))


def toolbar():
    # Both actions have transparent 48 dp hit regions.
    ico("menu", 30, 62, p.fg, 1.7)
    ico("more", 402, 62, p.fg, 1.8)


def modebar(mode, y, heading, dirty=False):
    ink = "#FFFFFF" if night else "#000000"
    symbol = {"normal": "file", "insert": "nib", "visual": "search"}[mode]
    line(18, y - 25, 414, y - 25, p.rule, 0.65)
    ico(symbol, 37, y, ink, 1.45, 0.83)
    ico("wand", W - 37, y, ink, 1.4)

    # Center both labels as one breadcrumb, leaving equal margins at the ends.
    filename = "info.org"
    text_size = 14
    gap = 34
    name_width = measure(filename, text_size, 600, family)
    max_heading = W - 2 * 76 - name_width - gap
    while measure(heading, text_size, 400, family) > max_heading:
        heading = heading.rstrip("…")[:-1] + "…"
    heading_width = measure(heading, text_size, 400, family)
    start = (W - name_width - heading_width - gap) / 2
    end = faceText(start, y + 5, filename, text_size, p.fg, 600)
    if dirty:
        circle(start - 9, y, 2.2, ink)
    ico("go", end + gap / 2, y, p.faint, 1.35, 0.8)
    faceText(end + gap, y + 5, heading, text_size, p.muted, 400)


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

    start = 117
    for rownum, (n, pre, txt) in enumerate(
        [(i, a, b) for i, (a, b) in enumerate(document, 1) if i not in skip]
    ):
        y = start + rownum * 20
        if y + 6 > limit:
            break
        depth = len(txt) - len(txt.lstrip("*"))
        if depth:
            lev = depth
        if not txt:
            continue
        if n == at and kind == "normal":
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
            block = n == at and kind == "normal"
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
    sheet(245)
    ui(25, 302, "Quick commands", 19, p.fg, 650)
    circle(392, 296, 17, p.model)
    ico("close", 392, 296, p.muted)
    for i, row in enumerate(
        [
            ("org", "Find a heading", "SPC m g g"),
            ("search", "Search buffer", "SPC s s"),
            ("task", "Change TODO state", "SPC m t"),
            ("pen", "Capture", "SPC n n"),
        ]
    ):
        action(35, 348 + i * 49, *row, right=400)
    line(24, 529, 408, 529, p.rule, 0.7)
    for i, row in enumerate(
        [
            ("save", "Save buffer", "SPC f s"),
            ("sync", "Sync Life", "SPC g S"),
            ("type", "Writing font", "go"),
            ("bar", "Hide mode line", "SPC t m"),
            ("wrap", "Turn on Auto Fill", "SPC t a"),
        ]
    ):
        action(35, 562 + i * 49, *row, right=400)
    rect(20, 809, 412, 861, p.model, 26)
    ico("wand", 45, 835)
    ui(72, 840, "All commands", 15, p.fg, 580)
    write(390, 840, "M-x", 14, p.hint, 600, "m", "r")


def prompt(variant):
    dim()
    y = 318
    sheet(y)
    rect(16, y + 30, 416, y + 78, p.model, 24)
    lead, query, key, section = {
        "mx": ("M-x", "org-", "", "Matching commands"),
        "jump": ("Heading", "co", "SPC m g g", "info.org"),
        "switch": ("Buffer", "", "SPC b b", "Open buffers"),
        "recent": ("M-x", "", "", "Recent commands"),
    }[variant]
    x = write(34, y + 60, lead, 15, p.hint, 600)
    x = write(x + 13, y + 60, query, 15, p.fg, 400)
    rect(x + 1, y + 44, x + 2.5, y + 63, p.cursor)
    if not query:
        ui(
            x + 10,
            y + 59,
            "Type a command" if lead == "M-x" else "Find a buffer",
            14,
            p.muted,
            440,
        )
    ico("close", 392, y + 54, p.muted)
    group(26, y + 109, section)
    if key:
        write(404, y + 109, key, 12, p.muted, 400, "m", "r")
    else:
        ui(
            405,
            y + 109,
            "1 / 4" if variant == "recent" else "1 / 68",
            12,
            p.muted,
            520,
            "r",
        )
    items = {
        "mx": [
            ("org-todo", "SPC m t"),
            ("org-capture", "SPC n n"),
            ("org-agenda", "SPC n a"),
            ("org-toggle-checkbox", "SPC m x"),
        ],
        "recent": [
            ("consult-org-heading", "SPC m g g"),
            ("my/life-sync", "SPC g S"),
            ("my/writing-variable-pitch", "SPC t n"),
            ("org-agenda", "SPC n a"),
        ],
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
        ico(
            "file"
            if variant == "switch"
            else "history"
            if variant == "recent"
            else "org"
            if variant == "jump"
            else "cmd",
            37,
            cy,
            c,
            1.5,
        )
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
    heading = orgtext(kind, bottom - (62 if show_mode_line else 12))
    if show_mode_line:
        modebar(
            "insert" if edit else "visual" if kind == "visual" else "normal",
            bottom - 25,
            heading,
            dirty=kind in ("edit", "continued"),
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
    if kind in ("mx", "switch", "recent", "jump"):
        prompt(kind)
    nav(1 if edit or kind in ("mx", "switch", "recent", "jump") else 0)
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


pair(("m", False, "normal"), ("m", False, "edit"), "01-page-and-pen")
pair(("i", True, "visual"), ("i", True, "edit"), "02-visual-and-insert")
pair(("m", False, "armed"), ("m", False, "continued"), "03-ctrl-enter")
pair(("m", False, "edit"), ("m", False, "edit", False), "04-toggle")
pair(("m", True, "normal"), ("m", True, "mx"), "05-wand")
pair(("m", False, "drawer"), ("i", False, "actions"), "06-menus")
pair(("m", False, "switch"), ("i", False, "fonts"), "07-buffers-and-type")
pair(("i", True, "jump"), ("m", True, "tasks"), "08-org")
