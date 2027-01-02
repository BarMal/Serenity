#!/usr/bin/env python3
"""Checks of the action that builds and caches libaccesskit (.github/actions/build-accesskit) and of its workflow:

    python3 -m unittest scripts.test_build_accesskit_action -v
"""

import re
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_ACTION = ".github/actions/build-accesskit/action.yml"
_WORKFLOW = ".github/workflows/accesskit-library.yml"
_BUILT_FROM = ("ci/accesskit/pins.env", "ci/accesskit/build-accesskit.sh", "scripts/accesskit_notices.py", _ACTION)


def _read(path: str) -> str:
    return (_ROOT / path).read_text(encoding="utf-8")


class BuildAccessKitActionTests(unittest.TestCase):
    def setUp(self) -> None:
        self.key = re.search(r"^\s*key: (.*)$", _read(_ACTION), re.MULTILINE).group(1)

    def test_a_cached_library_is_only_used_on_the_architecture_it_was_built_on(self) -> None:
        self.assertIn("${{ runner.arch }}", self.key)

    def test_a_change_to_anything_the_library_is_built_from_builds_it_again(self) -> None:
        for source in _BUILT_FROM:
            self.assertIn(f"'{source}'", self.key)


class PinTests(unittest.TestCase):
    def test_the_source_and_the_compiler_are_pinned(self) -> None:
        pins = dict(re.findall(r"^(\w+)=(\S+)$", _read("ci/accesskit/pins.env"), re.MULTILINE))
        self.assertRegex(pins["ACCESSKIT_COMMIT"], r"^[0-9a-f]{40}$")
        self.assertRegex(pins["RUST_VERSION"], r"^\d+\.\d+\.\d+$")
        self.assertRegex(pins["RUSTUP_SHA256_X86_64"], r"^[0-9a-f]{64}$")
        self.assertRegex(pins["RUSTUP_SHA256_AARCH64"], r"^[0-9a-f]{64}$")

    def test_the_crates_are_the_ones_upstream_locked(self) -> None:
        script = _read("ci/accesskit/build-accesskit.sh")
        for command in re.findall(r"^.*\bcargo (?:rustc|metadata)\b.*$", script, re.MULTILINE):
            self.assertIn("--locked", command)
        self.assertRegex(script, r"\bcargo rustc\b")


class WorkflowTests(unittest.TestCase):
    def setUp(self) -> None:
        self.workflow = _read(_WORKFLOW)

    def test_a_pull_request_builds_it_only_when_something_it_is_made_or_checked_with_changes(self) -> None:
        for source in (*_BUILT_FROM, "scripts/accesskit_library.py", _WORKFLOW):
            self.assertIn(f"      - '{source}'\n", self.workflow)

    def test_it_builds_for_both_architectures_the_linux_packages_have(self) -> None:
        self.assertIn("ubuntu-24.04, ubuntu-24.04-arm", self.workflow)

    def test_it_may_only_read_and_publishes_nothing(self) -> None:
        permissions = re.search(r"^permissions:\n((?:  .*\n)+)", self.workflow, re.MULTILINE).group(1)
        self.assertEqual("  contents: read\n", permissions)
        self.assertNotIn("upload-artifact", self.workflow)
        self.assertNotIn("secrets.", self.workflow)


if __name__ == "__main__":
    unittest.main()
