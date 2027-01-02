#!/usr/bin/env python3
"""Checks that a pull request which changes packaging gets Desktop Package Check, whatever its branch:

    python3 -m unittest scripts.test_packaging_changes -v
"""

from __future__ import annotations

import contextlib
import io
import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

from scripts import packaging_changes

_WORKFLOW = (Path(__file__).resolve().parent.parent / ".github" / "workflows" / "desktop-release.yml").read_text()
_SCRIPTS = packaging_changes.scripts_used(_WORKFLOW)


def _packaging(files: list[str], build_lines: list[str] | None = None) -> bool:
    return packaging_changes.changes_packaging(files, build_lines or [], _SCRIPTS)


class ChangesPackagingTests(unittest.TestCase):
    def test_every_script_the_package_check_runs_counts(self) -> None:
        for script in ("scripts/SkikoNatives.java", "scripts/build_deb.py", "scripts/smoke-test-app-image.sh"):
            with self.subTest(script):
                self.assertTrue(_packaging([script]))

    def test_what_is_packaged_and_how_counts(self) -> None:
        for file in (
            "packaging/linux/serenity.desktop",
            ".github/workflows/desktop-publish.yml",
            ".github/actions/build-sdl3/action.yml",
            "ci/macos.entitlements",
        ):
            with self.subTest(file):
                self.assertTrue(_packaging([file]))

    def test_a_skiko_or_assembly_setting_counts_and_another_build_change_does_not(self) -> None:
        self.assertTrue(_packaging(["build.sbt"], ['val skikoVersion = "0.158.0"']))
        self.assertTrue(_packaging(["build.sbt"], ["assembly / assemblyMergeStrategy := {"]))
        self.assertFalse(_packaging(["build.sbt"], ['"org.typelevel" %% "cats-effect" % "3.7.0",']))

    def test_the_editors_own_code_and_scripts_it_does_not_run_do_not_count(self) -> None:
        self.assertFalse(_packaging(["src/main/scala/Main.scala", "scripts/merge_train.py", "README.md"]))

    def test_the_answer_comes_from_the_lines_that_changed_between_two_commits(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            build = Path(directory) / "build.sbt"

            def commit(text: str) -> None:
                build.write_text(text)
                git = ["git", "-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "commit.gpgsign=false"]
                subprocess.run([*git, "add", "."], cwd=directory, check=True)
                subprocess.run([*git, "commit", "-qm", "change"], cwd=directory, check=True)

            def answer() -> str:
                printed = io.StringIO()
                here = os.getcwd()
                os.chdir(directory)
                try:
                    with contextlib.redirect_stdout(printed):
                        packaging_changes.main(["HEAD^1", "HEAD"])
                finally:
                    os.chdir(here)
                return printed.getvalue()

            subprocess.run(["git", "init", "-q", directory], check=True)
            commit('val skikoVersion = "1"\nval other = "1"\n')
            commit('val skikoVersion = "1"\nval other = "2"\n')
            self.assertEqual("packaging=false\n", answer())
            commit('val skikoVersion = "2"\nval other = "2"\n')
            self.assertEqual("packaging=true\n", answer())


class WorkflowTests(unittest.TestCase):
    def test_the_build_waits_for_the_answer_and_runs_on_it_for_any_pull_request(self) -> None:
        build = _WORKFLOW[_WORKFLOW.index("\n  build:\n") :]
        self.assertIn("    needs: packaging\n", build)
        condition = re.search(r'(?m)^    if: "(.+)"$', build)
        assert condition is not None
        self.assertTrue(
            condition.group(1).startswith("!cancelled() && (needs.packaging.outputs.changed == 'true' || "),
            condition.group(1),
        )

    def test_every_file_that_counts_starts_the_workflow(self) -> None:
        for path in ("packaging/**", "scripts/**", ".github/actions/build-sdl3/**", "ci/macos.entitlements"):
            self.assertIn(f"      - {path}\n", _WORKFLOW)


if __name__ == "__main__":
    unittest.main()
