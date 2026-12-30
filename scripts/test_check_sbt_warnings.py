#!/usr/bin/env python3
"""Checks on the build-warning gate (zero warnings when building, owner's ask):

    python3 -m unittest scripts.test_check_sbt_warnings -v

The style job keeps the log of the sbt step that loads the build, resolves dependencies and compiles main and test.
Scalac already fails on its own warnings (-Werror) and sbt's task linter on its findings (LinterLevel.Abort); this gate
catches everything else sbt prints at [warn] -- dependency resolution, evictions, plugins -- so a new warning fails the
pull request that adds it instead of joining every build's output. Lines that come from the runner rather than the
build are listed, as patterns, in scripts/sbt-warning-allowlist.txt.
"""

from __future__ import annotations

import tempfile
import unittest
from pathlib import Path

from scripts import check_sbt_warnings as gate
from scripts.captured_stdout import capture_stdout

_ROOT = Path(__file__).resolve().parent.parent
_CI = (_ROOT / ".github" / "workflows" / "ci.yml").read_text()

_CLEAN = """[info] welcome to sbt 1.10.7 (Eclipse Adoptium Java 25)
[info] loading settings for project root from build.sbt ...
[info] compiling 12 Scala sources to /work/target/classes ...
[success] Total time: 41 s
"""

_INTRANSITIVE = """[info] set current project to serenity-root
[warn] Found intransitive dependency (io.github.barmal:skiko-awt-runtime-linux-x64:0.153.0 intransitive) while publishMavenStyle is true, but Maven repositories
[warn]   do not support intransitive dependencies. Use exclusions instead so transitive dependencies
[warn]   will be correctly excluded in dependent projects.
[warn]            
[success] Total time: 3 s
"""

_LINT = """/work/build.sbt:641: warning: value lookup of `/` inside an `if` expression
[info] loading settings for project root from build.sbt ...
"""

_GC = "[warn] In the last 10 seconds, 6.847 (74.6%) were spent in GC. [Heap: 0.17GB free of 4.00GB, max 4.00GB]\n"


class WarningsTests(unittest.TestCase):
    def test_a_clean_log_has_none(self) -> None:
        self.assertEqual([], gate.warnings(_CLEAN, []))

    def test_each_warning_is_named_once_by_its_first_line(self) -> None:
        found = gate.warnings(_INTRANSITIVE + _INTRANSITIVE, [])
        self.assertEqual(1, len(found))
        self.assertTrue(found[0].startswith("[warn] Found intransitive dependency"))

    def test_a_build_definition_warning_counts(self) -> None:
        self.assertEqual(["/work/build.sbt:641: warning: value lookup of `/` inside an `if` expression"],
                         gate.warnings(_LINT, []))

    def test_colour_codes_do_not_hide_a_warning(self) -> None:
        coloured = "\x1b[0m[\x1b[0m\x1b[33mwarn\x1b[0m] Found intransitive dependency (x)\n"
        self.assertEqual(["[warn] Found intransitive dependency (x)"], gate.warnings(coloured, []))

    def test_an_allowed_line_does_not_count(self) -> None:
        allowed = gate.allowlist("# sbt's heap notice depends on the runner\nIn the last \\d+ seconds, .* spent in GC\n")
        self.assertEqual([], gate.warnings(_CLEAN + _GC, allowed))
        self.assertEqual(1, len(gate.warnings(_GC + _INTRANSITIVE, allowed)))

    def test_the_shipped_allowlist_parses_and_allows_the_gc_notice(self) -> None:
        allowed = gate.allowlist((_ROOT / "scripts" / "sbt-warning-allowlist.txt").read_text())
        self.assertEqual([], gate.warnings(_GC, allowed))
        self.assertEqual(1, len(gate.warnings(_INTRANSITIVE, allowed)))


class MainTests(unittest.TestCase):
    def _log(self, text: str) -> Path:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        log = Path(directory.name) / "sbt-style.log"
        log.write_text(text)
        return log

    def test_a_clean_log_passes_quietly(self) -> None:
        printed = capture_stdout(self)
        self.assertEqual(0, gate.main([str(self._log(_CLEAN))]))
        self.assertNotIn("::error", printed.getvalue())

    def test_a_warning_fails_and_is_annotated(self) -> None:
        printed = capture_stdout(self)
        self.assertEqual(1, gate.main([str(self._log(_INTRANSITIVE))]))
        self.assertIn("::error::sbt printed a warning: [warn] Found intransitive dependency", printed.getvalue())


class WorkflowTests(unittest.TestCase):
    def test_the_style_job_keeps_the_compiling_steps_log_and_gates_it(self) -> None:
        self.assertRegex(_CI, r'"Compile / scalafix" "Test / scalafix"[^\n]*\| tee sbt-style\.log')
        self.assertIn("python3 -m scripts.check_sbt_warnings sbt-style.log", _CI)

    def test_ci_runs_these_tests(self) -> None:
        self.assertIn("scripts.test_check_sbt_warnings \\", _CI)


if __name__ == "__main__":
    unittest.main()
