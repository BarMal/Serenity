#!/usr/bin/env python3
"""Checks that the Linux `Test` job runs `sbt test` as two shards behind one `Test` check (#2464 item 5):

    python3 -m unittest scripts.test_split_pr_test -v

The job was about 5.5 minutes of compiling and 15 of tests on one runner (train run 51034949322). Two shards, picked by
the shard table Cross-OS already uses (project/test-shards.tsv through SERENITY_TEST_SHARD), take about 6 minutes off
every pull request's wall clock. A gate job keeps the check name `Test`, so branch protection and the merge train see
the same check as before.
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

from scripts.test_ci_workflow import _job

_ROOT = Path(__file__).resolve().parent.parent
_CI = (_ROOT / ".github" / "workflows" / "ci.yml").read_text()


def _step(job: str, name: str) -> str:
    for step in job.split("\n      - name: ")[1:]:
        if step.startswith(name + "\n"):
            return step
    raise AssertionError(f"no step named {name!r}")


class SplitTestJobTests(unittest.TestCase):
    def test_the_suite_runs_as_two_shards_each_named_for_its_shard(self) -> None:
        job = _job("test")
        self.assertRegex(job, r"\n        shard: \[1, 2\]\n")
        self.assertIn("    name: Test (shard ${{ matrix.shard }}/2)\n", job + "\n")

    def test_only_the_suite_step_picks_a_shard(self) -> None:
        job = _job("test")
        self.assertIn("SERENITY_TEST_SHARD: ${{ matrix.shard }}/2", _step(job, "Run tests"))
        # Set for the whole job, the shard filter would also drop the excluded specs `testOnly` names below.
        self.assertNotIn("SERENITY_TEST_SHARD=", job)

    def test_the_excluded_specs_run_once_on_the_second_shard_without_a_shard_filter(self) -> None:
        job = _job("test")
        for name in ("Run real-OS-boundary specs", "Run heap-measurement specs"):
            with self.subTest(step=name):
                step = _step(job, name)
                self.assertIn("if: ${{ !cancelled() && matrix.shard == 2 }}", step)
                self.assertNotIn("SERENITY_TEST_SHARD", step)

    def test_each_shard_uploads_under_its_own_artifact_names(self) -> None:
        job = _job("test")
        self.assertIn("name: test-reports-linux-shard-${{ matrix.shard }}", job)
        self.assertIn("name: jvm-diag-linux-shard-${{ matrix.shard }}", job)

    def test_one_gate_job_keeps_the_test_check_and_passes_only_when_every_shard_did(self) -> None:
        gate = _job("test-gate")
        self.assertIn("    name: Test\n", gate + "\n")
        self.assertIn("    needs: test\n", gate + "\n")
        self.assertIn("    if: always()\n", gate + "\n")
        self.assertIn("needs.test.result", gate)
        self.assertRegex(gate, r'if \[ "\$RESULT" != success \]')


if __name__ == "__main__":
    unittest.main()
