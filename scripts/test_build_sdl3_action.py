#!/usr/bin/env python3
"""Checks of the action that builds and caches libSDL3 (.github/actions/build-sdl3):

    python3 -m unittest scripts.test_build_sdl3_action -v
"""

import re
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_ACTION = ".github/actions/build-sdl3/action.yml"


class BuildSdl3ActionTests(unittest.TestCase):
    def setUp(self) -> None:
        self.action = (_ROOT / _ACTION).read_text(encoding="utf-8")
        self.key = re.search(r"^\s*key: (.*)$", self.action, re.MULTILINE).group(1)

    def test_a_cached_library_is_only_used_on_the_architecture_it_was_built_on(self) -> None:
        self.assertIn("${{ runner.arch }}", self.key)

    def test_a_change_to_anything_the_library_is_built_from_builds_it_again(self) -> None:
        for source in ("ci/sdl3/pins.env", "ci/sdl3/build-sdl3.sh", _ACTION):
            self.assertIn(f"'{source}'", self.key)

    def test_the_library_is_built_with_every_package_its_script_names(self) -> None:
        script = (_ROOT / "ci/sdl3/build-sdl3.sh").read_text(encoding="utf-8")
        header = script[: script.index("set -euo pipefail")]
        named = set(re.findall(r"\blib[\w.+-]+-dev\b", header))
        self.assertIn("libibus-1.0-dev", named)
        installed = set(re.findall(r"\blib[\w.+-]+-dev\b", self.action))
        self.assertEqual(set(), named - installed)


if __name__ == "__main__":
    unittest.main()
