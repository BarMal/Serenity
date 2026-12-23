#!/usr/bin/env python3
"""Tests that Linux users are told which clipboard tools Serenity needs:

    python3 -m unittest scripts.test_linux_clipboard_tools -v

On Linux, Serenity reaches the clipboard through wl-clipboard (Wayland) or xclip/xsel (X11). It ships an app image,
not a package with dependencies, so the README is where a user learns this, and the notice shown when none is found
names the same three.
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_TOOLS = ("wl-clipboard", "xclip", "xsel")


def _section(markdown: str, heading: str) -> str:
    start = markdown.index(f"\n{heading}\n")
    level = heading.split(" ", 1)[0]
    following = re.search(rf"\n#{{1,{len(level)}}} ", markdown[start + 1 :])
    return markdown[start : start + 1 + following.start()] if following else markdown[start:]


class LinuxClipboardToolsTest(unittest.TestCase):
    def test_the_readme_install_section_names_every_clipboard_tool(self) -> None:
        install = _section((_ROOT / "README.md").read_text(encoding="utf-8"), "## Install")
        for tool in _TOOLS:
            self.assertIn(f"`{tool}`", install, f"README's Install section does not name {tool}")

    def test_the_missing_tool_notice_names_the_same_tools(self) -> None:
        source = (_ROOT / "src/main/scala/com/serenity/input/ClipboardFailure.scala").read_text(encoding="utf-8")
        hint = re.search(r'InstallHint = "([^"]+)"', source)
        self.assertIsNotNone(hint, "ClipboardFailure.InstallHint not found")
        for tool in _TOOLS:
            self.assertIn(tool, hint.group(1))

    def test_ci_installs_the_x11_tools_the_round_trip_specs_drive(self) -> None:
        workflow = (_ROOT / ".github/workflows/ci.yml").read_text(encoding="utf-8")
        self.assertRegex(workflow, r"ci/apt/install-packages\.sh \S+ false xclip xsel")


if __name__ == "__main__":
    unittest.main()
