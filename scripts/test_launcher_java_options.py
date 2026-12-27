#!/usr/bin/env python3
"""Checks on the JVM options the packaged launcher starts the editor with (#2845):

    python3 -m unittest scripts.test_launcher_java_options -v

Skiko's FrameWatcher calls System.gc() while frames are drawn. With G1's default that is a full stop-the-world
collection (90-152 ms measured); -XX:+ExplicitGCInvokesConcurrent turns the same call into a concurrent cycle (6-8 ms
pauses). -XX:+DisableExplicitGC would drop the calls altogether, and whether native memory then grows is not measured.
"""

from __future__ import annotations

import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_WORKFLOWS = _ROOT / ".github" / "workflows"
_PACKAGE_WORKFLOWS = ("desktop-publish.yml", "desktop-release.yml")
_OPTION = "-XX:+ExplicitGCInvokesConcurrent"
_JPACKAGE = 'jpackage "${APP_ARGS[@]}"'


class ExplicitGcTest(unittest.TestCase):
    def test_every_package_passes_the_option_to_jpackage_once(self) -> None:
        for workflow in _PACKAGE_WORKFLOWS:
            with self.subTest(workflow=workflow):
                text = (_WORKFLOWS / workflow).read_text()
                argument = f"--java-options '{_OPTION}'"
                self.assertEqual(text.count(argument), 1)
                self.assertLess(text.index(argument), text.index(_JPACKAGE))

    def test_the_option_sits_in_the_heap_policy_arguments_that_every_os_gets(self) -> None:
        for workflow in _PACKAGE_WORKFLOWS:
            with self.subTest(workflow=workflow):
                lines = [line.strip() for line in (_WORKFLOWS / workflow).read_text().splitlines()]
                heap_policy = lines.index("--java-options '-XX:+UseG1GC'")
                option = lines.index(f"--java-options '{_OPTION}'")
                self.assertLess(heap_policy, option)
                for line in lines[heap_policy:option]:
                    self.assertTrue(line.startswith("--java-options "), line)

    def test_no_package_disables_explicit_collections(self) -> None:
        for workflow in _PACKAGE_WORKFLOWS:
            with self.subTest(workflow=workflow):
                self.assertNotIn("DisableExplicitGC", (_WORKFLOWS / workflow).read_text())

    def test_the_footprint_script_measures_with_the_shipped_option(self) -> None:
        script = (_ROOT / "scripts" / "measure-footprint.sh").read_text()
        shipped = next(line for line in script.splitlines() if "-XX:G1PeriodicGCInterval=60000" in line)
        self.assertIn(_OPTION, shipped)


_JIT_OPTION = "-XX:CICompilerCount=2"


class CompilerThreadsTest(unittest.TestCase):
    """The first frame runs interpreted, so a third JIT compiler thread only takes CPU from it while startup is CPU-bound.
    On 4 cores two threads made the window ready 54-72 ms sooner, with warm typing and big-file scrolling unchanged
    (#2422)."""

    def test_every_package_passes_the_cap_to_jpackage_once(self) -> None:
        for workflow in _PACKAGE_WORKFLOWS:
            with self.subTest(workflow=workflow):
                text = (_WORKFLOWS / workflow).read_text()
                argument = f"--java-options '{_JIT_OPTION}'"
                self.assertEqual(text.count(argument), 1)
                self.assertLess(text.index(argument), text.index(_JPACKAGE))

    def test_the_cap_is_given_to_every_os(self) -> None:
        for workflow in _PACKAGE_WORKFLOWS:
            with self.subTest(workflow=workflow):
                lines = [line.strip() for line in (_WORKFLOWS / workflow).read_text().splitlines()]
                heap_policy = lines.index("--java-options '-XX:+UseG1GC'")
                cap = lines.index(f"--java-options '{_JIT_OPTION}'")
                self.assertLess(heap_policy, cap)
                for line in lines[heap_policy:cap]:
                    self.assertTrue(line.startswith("--java-options "), line)

    def test_the_footprint_script_measures_with_the_cap(self) -> None:
        script = (_ROOT / "scripts" / "measure-footprint.sh").read_text()
        shipped = next(line for line in script.splitlines() if "-XX:G1PeriodicGCInterval=60000" in line)
        self.assertIn(_JIT_OPTION, shipped)


if __name__ == "__main__":
    unittest.main()
