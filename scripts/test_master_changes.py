#!/usr/bin/env python3
"""Checks which master pushes are benchmarked:

    python3 -m unittest scripts.test_master_changes -v
"""

from __future__ import annotations

import contextlib
import io
import subprocess
import tempfile
import unittest
from pathlib import Path

from scripts import master_changes

_CI = (Path(__file__).resolve().parent.parent / ".github" / "workflows" / "ci.yml").read_text()


def _perf(files: list[str]) -> bool:
    return master_changes.needs_perf(files, master_changes.files_the_benchmarks_use(_CI))


class NeedsPerfTests(unittest.TestCase):
    def test_what_is_built_counts(self) -> None:
        for file in (
            "src/main/scala/com/serenity/richtext/HeadingReformat.scala",
            "src/test/scala/com/serenity/perf/NovelBenchmarks.scala",
            "modules/app/build.sbt",
            "project/Dependencies.scala",
            "build.sbt",
        ):
            with self.subTest(file):
                self.assertTrue(_perf([file]))

    def test_the_benchmark_jobs_and_their_harness_count(self) -> None:
        for file in (
            "bench/ci/perf-assembly-app.sbt",
            "scripts/run-perf-benchmark.sh",
            "scripts/compare_perf_runs.py",
            "scripts/check_perf_regression.py",
            "scripts/perf-gate-excluded-rows.txt",
            "ci/sbt/copy-build-definition.sh",
            "ci/apt/ensure-xvfb.sh",
        ):
            with self.subTest(file):
                self.assertTrue(_perf([file]))

    def test_other_workflows_scripts_and_documents_do_not_count(self) -> None:
        # The four master pushes of 2027-01-01 were hand merges of changes like these (#3440, #3442, #3447).
        files = [
            ".github/workflows/desktop-release.yml",
            ".github/scripts/warm-page-cache.sh",
            "scripts/packaging_changes.py",
            "scripts/test_packaging_changes.py",
            "scripts/SkikoNatives.java",
            "DEVELOPMENT.md",
            "docs/user/config-reference.md",
        ]
        self.assertFalse(_perf(files))


class WorkflowTests(unittest.TestCase):
    def test_a_change_to_a_benchmark_job_or_to_what_every_job_shares_counts(self) -> None:
        perf = master_changes._job(_CI, "perf")
        self.assertTrue(master_changes.benchmark_workflow_changed(_CI, _CI.replace(perf, perf + "\n      # note")))
        self.assertTrue(master_changes.benchmark_workflow_changed(_CI, _CI.replace("\njobs:\n", "\nenv:\n  X: 1\n\njobs:\n", 1)))

    def test_a_change_to_another_job_does_not(self) -> None:
        scripts = master_changes._job(_CI, "scripts")
        self.assertFalse(master_changes.benchmark_workflow_changed(_CI, _CI.replace(scripts, scripts + "\n      # note")))

    def test_a_workflow_that_cannot_be_read_counts(self) -> None:
        self.assertTrue(master_changes.benchmark_workflow_changed("", _CI))
        self.assertTrue(master_changes.benchmark_workflow_changed(_CI, "name: CI\n\njobs:\n  checks:\n"))

    def test_a_changed_benchmark_workflow_counts_whatever_else_changed(self) -> None:
        self.assertTrue(master_changes.needs_perf(["README.md"], frozenset(), workflow_changed=True))


class CommandTests(unittest.TestCase):
    def test_it_prints_the_answer_for_the_changes_between_two_commits(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            git = ["git", "-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "commit.gpgsign=false"]

            def commit(path: str) -> None:
                file = root / path
                file.parent.mkdir(parents=True, exist_ok=True)
                file.write_text(path)
                subprocess.run([*git, "add", "."], cwd=root, check=True)
                subprocess.run([*git, "commit", "-qm", path], cwd=root, check=True)

            subprocess.run(["git", "init", "-q"], cwd=root, check=True)
            commit("README.md")
            commit("DEVELOPMENT.md")
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                master_changes.main(["HEAD^1", "HEAD"], root=root, workflow=_CI)

        self.assertEqual("perf=false\n", out.getvalue())


if __name__ == "__main__":
    unittest.main()
