#!/usr/bin/env python3
"""Tests for scripts/skia_age.py, the Skia milestone lag check of the weekly dependency scan:

    python3 -m unittest scripts.test_skia_age -v
"""

from __future__ import annotations

import io
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

from scripts import skia_age

_ROOT = Path(__file__).resolve().parent.parent
_LS_REMOTE = (
    "a1\trefs/tags/v0.9.37.4\n"
    "b2\trefs/tags/v0.9.35-glibc-compat\n"
    "c3\trefs/tags/v0.158.0\n"
    "d4\trefs/tags/v0.157.0\n"
    "e5\trefs/tags/v0.158.0-rc1\n"
    "f6\trefs/tags/v0.99.9\n"
)
_PROPERTIES = "# a tag from https://github.com/JetBrains/skia/releases\ndependencies.skia=m158-d136e95b7c\n"
_PINS = "SKIA_TAG=m153-e63f5d6129\nSKIKO_VERSION=0.153.0\n"


class MilestoneTest(unittest.TestCase):
    def test_reads_the_milestone_of_a_skia_tag(self) -> None:
        self.assertEqual(153, skia_age.milestone("m153-e63f5d6129"))

    def test_refuses_a_tag_without_one(self) -> None:
        with self.assertRaises(ValueError):
            skia_age.milestone("chrome/m153")

    def test_the_committed_pin_has_a_milestone(self) -> None:
        pins = (_ROOT / "ci" / "skiko" / "pins.env").read_text()
        self.assertGreater(skia_age.milestone(skia_age.pinned_skia(pins)), 0)


class NewestReleaseTest(unittest.TestCase):
    def test_picks_the_highest_version_numerically(self) -> None:
        self.assertEqual("v0.158.0", skia_age.newest_release(_LS_REMOTE))

    def test_skips_suffixed_tags(self) -> None:
        self.assertEqual("v0.158.0", skia_age.newest_release(_LS_REMOTE + "g7\trefs/tags/v0.159.0-beta\n"))

    def test_no_release_tag_is_an_error(self) -> None:
        with self.assertRaises(ValueError):
            skia_age.newest_release("a1\trefs/tags/nightly\n")


class SkikoSkiaTest(unittest.TestCase):
    def test_reads_the_skia_dependency_from_skikos_properties(self) -> None:
        self.assertEqual("m158-d136e95b7c", skia_age.skiko_skia(_PROPERTIES))

    def test_properties_without_it_are_an_error(self) -> None:
        with self.assertRaises(ValueError):
            skia_age.skiko_skia("# nothing here\n")

    def test_reads_the_pinned_skia_tag(self) -> None:
        self.assertEqual("m153-e63f5d6129", skia_age.pinned_skia(_PINS))


class LagTest(unittest.TestCase):
    def test_two_behind_is_allowed(self) -> None:
        self.assertFalse(skia_age.too_old(156, 158))

    def test_three_behind_is_too_old(self) -> None:
        self.assertTrue(skia_age.too_old(155, 158))

    def test_ahead_or_level_is_fine(self) -> None:
        self.assertFalse(skia_age.too_old(158, 158))
        self.assertFalse(skia_age.too_old(159, 158))


class MainTest(unittest.TestCase):
    def _files(self, tmp: str, pins: str, properties: str) -> tuple[Path, Path]:
        pins_path, properties_path = Path(tmp) / "pins.env", Path(tmp) / "gradle.properties"
        pins_path.write_text(pins)
        properties_path.write_text(properties)
        return pins_path, properties_path

    def test_newest_release_prints_the_tag(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tags = Path(tmp) / "tags.txt"
            tags.write_text(_LS_REMOTE)
            with redirect_stdout(io.StringIO()) as out:
                self.assertEqual(0, skia_age.main(["newest-release", str(tags)]))
            self.assertEqual("v0.158.0\n", out.getvalue())

    def test_check_fails_five_milestones_behind_and_says_so(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pins, properties = self._files(tmp, _PINS, _PROPERTIES)
            summary = Path(tmp) / "skia.md"
            with redirect_stderr(io.StringIO()):
                code = skia_age.main(
                    ["check", str(pins), str(properties), "--release", "v0.158.0", "--markdown", str(summary)]
                )
            self.assertEqual(1, code)
            text = summary.read_text()
            self.assertIn("m153", text)
            self.assertIn("m158", text)
            self.assertIn("v0.158.0", text)
            self.assertIn("5 milestones behind", text)

    def test_check_passes_within_two(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pins, properties = self._files(tmp, "SKIA_TAG=m157-abc\n", _PROPERTIES)
            with redirect_stderr(io.StringIO()):
                self.assertEqual(0, skia_age.main(["check", str(pins), str(properties), "--release", "v0.158.0"]))

    def test_check_rejects_unreadable_input(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pins, properties = self._files(tmp, _PINS, "# nothing\n")
            with redirect_stderr(io.StringIO()) as err:
                self.assertEqual(2, skia_age.main(["check", str(pins), str(properties), "--release", "v0.158.0"]))
            self.assertIn("dependencies.skia", err.getvalue())


if __name__ == "__main__":
    unittest.main()
