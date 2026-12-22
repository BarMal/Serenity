#!/usr/bin/env python3
"""Checks that the benchmark shards restore one compile instead of each compiling both sides (#2464 item 3):

    python3 -m unittest scripts.test_perf_compile_once -v

Each 1x and 2x shard compiled the base and the head side by side on its own 4-vCPU runner, about 11 minutes of a
40-minute job (train run 50848508924), where one compile alone takes about 400 s (#2618). A `perf-compile` job now
compiles each side once, on its own runner, at the same paths the shards use, and the shards restore both outputs the
way Cross-OS Test Shards does (download, extract, then a `Test/compile` that is a no-op when the restore matched).
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

from scripts.test_ci_workflow import _PERF_2X_GATE, _PERF_GATE, _job

_ROOT = Path(__file__).resolve().parent.parent
_CI = (_ROOT / ".github" / "workflows" / "ci.yml").read_text()


def _step(job: str, name: str) -> str:
    match = re.search(rf"      - name: {re.escape(name)}\n((?:        .*\n|\s*\n)+)", job + "\n")
    assert match is not None, f"no step named {name!r}"
    return match.group(1)


class PerfCompileJobTests(unittest.TestCase):
    def test_one_job_compiles_each_side_on_its_own_runner(self) -> None:
        job = _job("perf-compile")
        self.assertRegex(job, r"side: \[base, head\]")
        self.assertIn("Test/compile", job)

    def test_it_runs_whenever_either_benchmark_job_would(self) -> None:
        self.assertIn(f"    if: {_PERF_GATE} || {_PERF_2X_GATE}\n", _job("perf-compile") + "\n")

    def test_the_base_is_compiled_where_the_shards_benchmark_it(self) -> None:
        job = _job("perf-compile")
        self.assertIn('git worktree add --detach "$RUNNER_TEMP/base"', job)
        self.assertIn('-C "$RUNNER_TEMP/base" target project/target', job)

    def test_each_side_is_uploaded_as_one_archive(self) -> None:
        job = _job("perf-compile")
        self.assertIn("uses: actions/upload-artifact@v4", job)
        self.assertIn("name: perf-compiled-${{ matrix.side }}", job)


class PerfShardRestoreTests(unittest.TestCase):
    def test_the_shards_wait_for_the_compile_and_no_longer_compile_side_by_side(self) -> None:
        for name in ("perf", "perf-2x"):
            with self.subTest(job=name):
                job = _job(name)
                self.assertIn("    needs: perf-compile\n", job + "\n")
                self.assertNotIn("Compile base and head side by side", job)

    def test_the_shards_restore_both_sides_where_they_were_compiled(self) -> None:
        for name in ("perf", "perf-2x"):
            with self.subTest(job=name):
                restore = _step(_job(name), "Restore the compiled base and head")
                self.assertIn('tar xf perf-compiled-base/compiled-base.tar -C "$RUNNER_TEMP/base"', restore)
                self.assertIn("tar xf perf-compiled-head/compiled-head.tar", restore)

    def test_a_restore_that_did_not_match_is_recompiled_and_named(self) -> None:
        for name in ("perf", "perf-2x"):
            with self.subTest(job=name):
                check = _step(_job(name), "Check the restored build output")
                self.assertIn("Test/compile", check)
                self.assertIn("::warning::", check)

    def test_the_restore_happens_before_any_benchmark_runs(self) -> None:
        for name in ("perf", "perf-2x"):
            with self.subTest(job=name):
                job = _job(name)
                self.assertLess(
                    job.index("- name: Check the restored build output"),
                    job.index("- name: Run performance benchmarks on base and head"),
                )


if __name__ == "__main__":
    unittest.main()
