"""Relocate the installed Doom source and regenerate its module table for Android."""

import re
import subprocess
from pathlib import Path

ROOT = Path.home() / ".emacs.d"
TOOLS = Path(__file__).parent / "tools"


def profile(packages):
    # Reuse Doom's synced Lisp autoload definitions. Never copy env, state or
    # the desktop load-path (which includes native macOS libraries).
    version = packages.name.removeprefix("build-")
    generated = ROOT / ".local/etc/@" / ("init." + version.split(".")[0] + ".d")
    contents = (generated / "05-vars.auto.el").read_text()
    paths = [
        s
        for s in re.findall(
            r'"([^"]+)"', contents.split("(set-default 'auto-mode-alist")[0]
        )
        if s.startswith(str(packages) + "/") and Path(s).name != "org"
    ]
    if not paths:
        raise ValueError("Run doom sync for your local package build first")
    import json

    # Keep the runtime’s byte-compiled Org ahead of uncompiled desktop sources.
    native = " ".join(map(json.dumps, paths))
    modules = subprocess.check_output(
        ["emacs", "-Q", "--batch", "-l", TOOLS / "modules.el"], text=True
    )
    cached = (generated / "95-modules.auto.el").read_text()
    disabled = cached[
        cached.index("(set 'doom-disabled-packages") : cached.index("(setplist ")
    ]
    modules = modules.replace("(set 'doom-disabled-packages 'nil)", disabled)
    return "\n".join(
        [
            ";;; -*- lexical-binding: t; -*-",
            """(with-doom-context '(module init) (doom-load (file-name-concat doom-user-dir "init.el") t))""",
            f"(defun doom--startup-vars () (setq load-path (append (mapcar #'expand-file-name '({native})) load-path)))",
            (generated / "80-loaddefs.auto.el").read_text(),
            (generated / "90-loaddefs-packages.auto.el").read_text(),
            modules,
            """(defun doom-startup ()
          (doom--startup-vars)
          (doom--startup-loaddefs-doom)
          (doom--startup-loaddefs-packages)
          (doom--startup-modules)
          (load "~/phone/start.el" nil t))""",
        ]
    ).replace(str(Path.home()) + "/", "~/")


def bundle(apk, doom, packages):
    def add(file, name):
        target = "assets/profile/" + str(name)
        if file.name == "better-jumper.el":
            # This package is loaded from source on Android. Emacs 31 emits
            # an obsolete macro warning in the echo area on the first jump.
            source = file.read_text().replace(
                "(defadvice evil-set-jump (before better-jumper activate)",
                "(define-advice evil-set-jump (:before (&rest _) better-jumper)",
            )
            apk.writestr(target, source)
        else:
            apk.write(file, target)

    for source in [ROOT / "lisp", ROOT / "modules", packages]:
        for file in sorted(source.rglob("*.el")):
            if file.is_file() and not file.name.startswith((".", "#")):
                add(file, Path(".emacs.d") / file.relative_to(ROOT))
    add(ROOT / "early-init.el", ".emacs.d/doom-early.el")
    add(TOOLS / "early.el", ".emacs.d/early-init.el")
    apk.writestr("assets/profile/.emacs.d/.local/etc/@/init.31.1.el", profile(packages))
    for name in (
        "init",
        "config",
        "packages",
        "+android",
        "+android-dashboard",
        "+android-fonts",
        "+android-git",
        "+android-pdf",
        "+android-keybar",
        "+life-sync",
        "+personal-crypto",
        "+writing",
    ):
        add(doom / (name + ".el"), ".doom.d/" + name + ".el")
