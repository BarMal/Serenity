#!/usr/bin/env python3
"""Checks that marking a draft ready re-runs CI only where that run is what merges it:

    python3 -m unittest scripts.test_ready_without_rerun -v

CI used to run again on `ready_for_review`, re-proving a commit whose draft run had already passed (63 of 183 pull
request runs on 2027-01-01). With the merge train live that run only delayed the pull request: the train reads the
latest pull request run for the head (scripts/merge_train.py `_ci_green`), and a running one is not green. With the
train off, though, that run was the one that benchmarked the pull request and started Auto Squash Merge, so Auto Squash
Merge now dispatches it itself, and merges when it passes.
"""

from __future__ import annotations

import re
import subprocess
import tempfile
import textwrap
import unittest
from pathlib import Path

_WORKFLOWS = Path(__file__).resolve().parent.parent / ".github" / "workflows"
_CI = (_WORKFLOWS / "ci.yml").read_text()
_SQUASH = (_WORKFLOWS / "auto-squash-merge.yml").read_text()


def _job(text: str, name: str) -> str:
    body = text.split("\njobs:\n", 1)[1]
    lines = body.splitlines()
    start = lines.index(f"  {name}:")
    end = next((i for i in range(start + 1, len(lines)) if re.match(r"^  [A-Za-z0-9_-]+:\s*$", lines[i])), len(lines))
    return "\n".join(lines[start:end])


def _pull_request_types(text: str) -> list[str]:
    match = re.search(r"\n  pull_request:\n    types: \[([^\]]*)\]", text)
    return [t.strip() for t in match.group(1).split(",")] if match else []


class CiTriggerTests(unittest.TestCase):
    def test_ci_no_longer_runs_again_when_a_draft_is_marked_ready(self) -> None:
        self.assertEqual(["opened", "synchronize", "reopened"], _pull_request_types(_CI))

    def test_a_dispatch_can_say_it_stands_in_for_a_ready_pull_requests_run(self) -> None:
        self.assertRegex(_CI, r"\n  workflow_dispatch:\n    inputs:\n      ready-pull-request:\n")

    def test_that_run_benchmarks_at_1x_as_the_ready_run_did_and_not_at_2x(self) -> None:
        # perf-2x runs on a manual dispatch of a branch, which this is not: it stands in for a pull request run.
        self.assertIn("!inputs.ready-pull-request", _job(_CI, "perf-2x"))


class LiveTrainTests(unittest.TestCase):
    def test_with_the_train_live_marking_ready_dispatches_nothing(self) -> None:
        job = _job(_SQUASH, "dispatch-ready-ci")
        self.assertIn("vars.MERGE_TRAIN_MODE != 'live'", job)

    def test_with_the_train_live_auto_squash_merge_still_stands_down(self) -> None:
        self.assertIn("vars.MERGE_TRAIN_MODE != 'live'", _job(_SQUASH, "auto-squash-merge"))


class TrainOffTests(unittest.TestCase):
    def test_marking_a_draft_ready_starts_auto_squash_merge(self) -> None:
        self.assertRegex(_SQUASH, r"\n  pull_request_target:\n    types: \[ready_for_review\]\n")

    def test_it_dispatches_ci_on_the_pull_requests_own_branch_as_a_ready_run(self) -> None:
        job = _job(_SQUASH, "dispatch-ready-ci")
        self.assertIn("github.event_name == 'pull_request_target'", job)
        self.assertIn("github.event.pull_request.head.repo.full_name == github.repository", job)
        self.assertIn('gh workflow run ci.yml --repo "${REPO}" --ref "${HEAD_REF}" -f ready-pull-request=true', job)
        self.assertIn("    permissions:\n      actions: write\n", job)
        self.assertIn("    timeout-minutes: 5\n", job)
        self.assertNotIn("actions/checkout", job)

    def test_it_merges_when_that_dispatched_run_passes(self) -> None:
        job = _job(_SQUASH, "auto-squash-merge")
        self.assertIn("github.event.workflow_run.event == 'workflow_dispatch'", job)
        self.assertIn("github.event.workflow_run.head_branch != 'master'", job)
        self.assertIn("!startsWith(github.event.workflow_run.head_branch, 'train/')", job)

    def test_a_dispatched_run_finds_its_pull_request_by_its_head(self) -> None:
        start = _SQUASH.index("          # A dispatched run carries no pull request")
        snippet = _SQUASH[start : _SQUASH.index("\n          fi\n", start) + len("\n          fi\n")]
        with tempfile.TemporaryDirectory() as directory:
            bin_dir = Path(directory)
            gh = bin_dir / "gh"
            gh.write_text('#!/bin/sh\necho "$*" > "$GH_LOG"\necho 3483\n')
            gh.chmod(0o755)
            log = bin_dir / "log"
            script = textwrap.dedent(snippet) + 'echo "PR=${PR_NUMBER}"'
            result = subprocess.run(
                ["bash", "-c", "set -euo pipefail\n" + script],
                capture_output=True,
                text=True,
                env={
                    "PATH": f"{bin_dir}:/usr/bin:/bin",
                    "GH_LOG": str(log),
                    "PR_NUMBER": "",
                    "REPO": "BarMal/Serenity",
                    "WORKFLOW_HEAD_SHA": "d8edd5459e5b9cee9fa3896054ed1ea47ba2ac27",
                },
            )
            self.assertEqual(0, result.returncode, result.stderr)
            self.assertIn("PR=3483", result.stdout)
            self.assertIn("repos/BarMal/Serenity/commits/d8edd5459e5b9cee9fa3896054ed1ea47ba2ac27/pulls", log.read_text())


if __name__ == "__main__":
    unittest.main()
