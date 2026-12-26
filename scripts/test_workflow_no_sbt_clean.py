#!/usr/bin/env python3
"""No workflow runs sbt's `clean` (#3097):

    python3 -m unittest scripts.test_workflow_no_sbt_clean -v

Every sbt build in CI starts from a fresh checkout, and the sbt cache (.github/actions/sbt-cache) restores only the Ivy,
sbt and coursier caches in the home directory, never anything under target/. So `clean` has nothing to delete. What it
does do is race: the app project's `clean` deletes target/ while tasks it evaluates are still writing their streams
there, and Test shard 2/2 of #3088 died before any test ran with "Could not create file
…/target/streams/_global/ivyConfiguration/…: No such file or directory", on a base that already had the root project's
target moved out of the way (#3050).
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

_WORKFLOWS = Path(__file__).resolve().parent.parent / ".github" / "workflows"
_SBT_CLEAN = re.compile(r"(?<![\w-])sbt\b[^\n#]*?\s(?:\w+\s*/\s*)?clean(?=\s|$|\")")


def sbt_cleans(text: str) -> list[str]:
    """The lines of a workflow that run sbt with a `clean` command, leaving comments out."""
    return [
        line.strip()
        for line in text.splitlines()
        if not line.lstrip().startswith("#") and _SBT_CLEAN.search(line)
    ]


class MatcherTests(unittest.TestCase):
    def test_finds_clean_in_an_sbt_command(self) -> None:
        self.assertEqual(["run: sbt -v clean test"], sbt_cleans("        run: sbt -v clean test\n"))

    def test_finds_clean_behind_a_wrapper(self) -> None:
        line = "run: xvfb-run -a bash run.sh ci/sbt/retry-on-fetch-failure.sh sbt -v clean test"
        self.assertEqual([line], sbt_cleans(line))

    def test_finds_a_project_scoped_clean(self) -> None:
        self.assertEqual(["sbt app/clean"], sbt_cleans("sbt app/clean"))

    def test_ignores_comments_and_other_words(self) -> None:
        text = "# `clean` deletes target/\nrun: sbt -v test assembly\nrun: rm -rf clean-room\nclean: true\n"
        self.assertEqual([], sbt_cleans(text))


class WorkflowTests(unittest.TestCase):
    def test_no_workflow_runs_sbt_clean(self) -> None:
        for workflow in sorted(_WORKFLOWS.glob("*.yml")):
            with self.subTest(workflow=workflow.name):
                self.assertEqual([], sbt_cleans(workflow.read_text()))


if __name__ == "__main__":
    unittest.main()
