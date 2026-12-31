"""Load only the personal Android IME hooks and Doom Org commands we use."""

from pathlib import Path


def extracts(doom):
    source = (doom / "+android.el").read_text()
    ime = source[
        source.index("(defvar-local my/android-evil-saved") : source.index(
            ";; This personal knowledge file"
        )
    ]
    ime = ime.replace("(after! evil", "(with-eval-after-load 'evil")
    org = (Path.home() / ".emacs.d/modules/lang/org/autoload/org.el").read_text()

    def function(name):
        fragment = org[org.index("(defun " + name + " ") :]
        return fragment[: fragment.index("\n\n;;;###autoload")]

    keys = (doom / "+android-keybar.el").read_text()
    ime += (
        "\n"
        + keys[
            keys.index("  (defun my/android-keybar-keyboard-event-p") : keys.index(
                "  (defun my/android-keybar-translate-locked"
            )
        ]
    )
    return {
        "input.el": ";;; input.el -*- lexical-binding: t; -*-\n" + ime,
        "doom-org.el": ";;; doom-org.el -*- lexical-binding: t; -*-\n"
        + "\n".join(
            function(name)
            for name in [
                "+org--insert-item",
                "+org/insert-item-below",
                "+org/insert-item-above",
            ]
        ),
    }
