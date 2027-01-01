#!/usr/bin/env python3
"""Unit tests for SkikoNatives.java, which moves Skiko's libraries out of the jar an app image ships:

    python3 -m unittest scripts.test_skiko_natives -v
"""

from __future__ import annotations

import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

_SCRIPT = Path(__file__).resolve().parent / "SkikoNatives.java"
_FAMILIES = ("skiko", "skiko-ganesh", "skiko-platform")
_NAMING = {"linux": ("lib", "so"), "macos": ("lib", "dylib"), "windows": ("", "dll")}


def _libraries(target: str) -> list[str]:
    prefix, extension = _NAMING[target.split("-")[0]]
    return [f"{prefix}{family}-{target}.{extension}" for family in _FAMILIES]


class SkikoNativesTest(unittest.TestCase):
    def setUp(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.jar = Path(directory.name) / "Serenity.jar"
        self.natives = Path(directory.name) / "natives"

    def _run(self, target: str, entries: list[str]) -> subprocess.CompletedProcess[str]:
        with zipfile.ZipFile(self.jar, "w") as jar:
            for entry in ["Main.class", *entries]:
                jar.writestr(entry, entry)
        return subprocess.run(
            ["java", str(_SCRIPT), str(self.jar), str(self.natives), target], capture_output=True, text=True, check=False
        )

    def _extracted(self) -> dict[str, str]:
        return {file.name: file.read_text() for file in self.natives.iterdir()}

    def _left_in_jar(self) -> list[str]:
        with zipfile.ZipFile(self.jar) as jar:
            return jar.namelist()

    def test_every_library_of_the_target_leaves_the_jar(self) -> None:
        for target in ("linux-x64", "linux-arm64", "macos-arm64", "windows-x64"):
            with self.subTest(target):
                self.setUp()
                libraries = _libraries(target)
                shipped = libraries + (["icudtl.dat"] if target.startswith("windows") else [])
                result = self._run(target, shipped + [f"{library}.sha256" for library in libraries])
                self.assertEqual(0, result.returncode, result.stderr)
                self.assertEqual({name: name for name in shipped}, self._extracted())
                self.assertEqual(["Main.class"], self._left_in_jar())

    def test_a_library_a_later_skiko_adds_is_shipped_whatever_it_is_called(self) -> None:
        added = ["libskiko-graphite-linux-x64.so", "libskia-extra.so"]
        result = self._run("linux-x64", _libraries("linux-x64") + added)
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual(sorted(_libraries("linux-x64") + added), sorted(self._extracted()))
        self.assertEqual(["Main.class"], self._left_in_jar())

    def test_a_library_below_the_top_of_the_jar_is_left_alone(self) -> None:
        nested = "com/sun/jna/linux-x86-64/libjnidispatch.so"
        result = self._run("linux-x64", [*_libraries("linux-x64"), nested])
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual(["Main.class", nested], self._left_in_jar())

    def test_another_architectures_libraries_are_removed_but_not_shipped(self) -> None:
        result = self._run("macos-arm64", _libraries("macos-arm64") + _libraries("macos-x64"))
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual(sorted(_libraries("macos-arm64")), sorted(self._extracted()))
        self.assertEqual(["Main.class"], self._left_in_jar())

    def test_a_missing_library_fails_the_build_by_name(self) -> None:
        for missing in _libraries("linux-x64"):
            with self.subTest(missing):
                self.setUp()
                result = self._run("linux-x64", [name for name in _libraries("linux-x64") if name != missing])
                self.assertEqual(1, result.returncode)
                self.assertIn(missing, result.stderr)

    def test_windows_needs_its_icu_data(self) -> None:
        result = self._run("windows-x64", _libraries("windows-x64"))
        self.assertEqual(1, result.returncode)
        self.assertIn("icudtl.dat", result.stderr)


if __name__ == "__main__":
    unittest.main()
