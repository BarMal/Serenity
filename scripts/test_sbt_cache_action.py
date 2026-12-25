#!/usr/bin/env python3
"""Checks on .github/actions/sbt-cache, the sbt dependency cache every workflow uses:

    python3 -m unittest scripts.test_sbt_cache_action -v

setup-java's `cache: sbt` restores only an exact key, on purpose (actions/setup-java#269, src/cache.ts). A change to the
build definition therefore started every job with an empty cache, and resolving everything at once from Maven Central
drew HTTP 429s (#2970; #2980 changed build.sbt and every pull request after it started cold). The action restores the
newest cache with the same prefix when the key misses, so a job only fetches what changed, and saves the result under the
new key. It keeps setup-java's paths and key, so the entries setup-java saved are restored as they are.
"""

from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_ACTION_DIR = _ROOT / ".github" / "actions" / "sbt-cache"
_ACTION = (_ACTION_DIR / "action.yml").read_text()
_WORKFLOWS = sorted((_ROOT / ".github" / "workflows").glob("*.yml"))
_USES = re.compile(r"^\s+uses: \./((?:[\w.-]+/)*)\.github/actions/sbt-cache\s*$", re.M)

# setup-java v6 src/cache.ts: the sbt entry's patterns.
_SETUP_JAVA_PATTERNS = ("**/*.sbt", "**/project/build.properties", "**/project/**.scala", "**/project/**.sbt")


def _steps(job: str) -> list[str]:
    return re.split(r"^      - ", job, flags=re.M)[1:]


def _workflow_checkout_dirs(steps: list[str]) -> list[str]:
    """The directories, relative to the workspace and ending in a slash ("" for the workspace itself), that hold a
    checkout of the workflow's own commit: this repository, at no ref or one the run itself chose. A ref taken from the
    dispatch inputs can be any commit, including one from before the action existed."""
    dirs = []
    for step in steps:
        if "uses: actions/checkout@" not in step or re.search(r"^\s+repository:", step, re.M):
            continue
        if re.search(r"^\s+ref:.*\binputs\.", step, re.M):
            continue
        path = re.search(r"^\s+path: (\S+)\s*$", step, re.M)
        dirs.append(path.group(1).rstrip("/") + "/" if path else "")
    return dirs


def _jobs(text: str) -> dict[str, str]:
    body = text.split("\njobs:\n", 1)[1]
    names = list(re.finditer(r"^  ([A-Za-z0-9_-]+):\s*$", body, re.M))
    return {m.group(1): body[m.start() : names[i + 1].start() if i + 1 < len(names) else len(body)] for i, m in enumerate(names)}


class LayoutTests(unittest.TestCase):
    """layout.js gives the cache setup-java's paths and key prefix, so actions/cache computes the same cache version and
    the caches setup-java saved still match."""

    def _layout(self, **env: str) -> dict[str, str]:
        with tempfile.TemporaryDirectory() as home:
            out = Path(home) / "out"
            environment = {**os.environ, "HOME": home, "RUNNER_OS": "Linux", "GITHUB_OUTPUT": str(out), **env}
            subprocess.run(["node", str(_ACTION_DIR / "layout.js")], check=True, env=environment, timeout=60)
            text = out.read_text().replace(home, "~")
        prefix = re.search(r"^prefix=(.*)$", text, re.M)
        paths = re.search(r"^paths<<(\S+)\n(.*?)\n\1$", text, re.M | re.S)
        assert prefix is not None and paths is not None, text
        return {"prefix": prefix.group(1), "paths": paths.group(2)}

    def test_the_paths_are_setup_javas_in_its_order(self) -> None:
        self.assertEqual(
            "~/.ivy2/cache\n~/.sbt\n~/.cache/coursier\n!~/.sbt/*.lock\n!~/**/ivydata-*.properties",
            self._layout()["paths"],
        )

    def test_the_key_prefix_is_setup_javas(self) -> None:
        arch = subprocess.run(["node", "-p", "process.arch"], capture_output=True, text=True, check=True).stdout.strip()
        self.assertEqual(f"setup-java-Linux-{arch}-sbt-", self._layout()["prefix"])


class ActionTests(unittest.TestCase):
    def test_it_restores_the_newest_cache_with_the_prefix_when_the_key_misses(self) -> None:
        self.assertIn("uses: actions/cache@v6\n", _ACTION)
        self.assertIn("restore-keys: ${{ steps.layout.outputs.prefix }}\n", _ACTION)

    def test_the_key_hashes_what_setup_java_hashed_under_the_given_root(self) -> None:
        key = re.search(r"\n        key: (.+)\n", _ACTION)
        self.assertIsNotNone(key)
        for pattern in _SETUP_JAVA_PATTERNS:
            with self.subTest(pattern=pattern):
                self.assertIn(f"format('{{0}}{pattern}', inputs.root)", key.group(1))
        self.assertTrue(key.group(1).startswith("${{ steps.layout.outputs.prefix }}${{ hashFiles("))


class WorkflowTests(unittest.TestCase):
    def test_no_workflow_uses_setup_javas_sbt_cache(self) -> None:
        for workflow in _WORKFLOWS:
            with self.subTest(workflow=workflow.name):
                self.assertNotIn("cache: sbt", workflow.read_text())

    def test_every_job_that_sets_up_java_restores_the_sbt_cache_after_its_checkout(self) -> None:
        jobs = 0
        for workflow in _WORKFLOWS:
            for name, job in _jobs(workflow.read_text()).items():
                if "uses: actions/setup-java@" not in job or "sbt" not in job.replace("actions/setup-java", ""):
                    continue
                jobs += 1
                with self.subTest(workflow=workflow.name, job=name):
                    steps = _steps(job)
                    cache = [i for i, step in enumerate(steps) if _USES.search(step)]
                    self.assertEqual(1, len(cache), "the job restores the sbt cache exactly once")
                    action_dir = _USES.search(steps[cache[0]]).group(1)
                    # A local action is read from the workspace, so its path must lead into a checkout of the workflow's
                    # own commit made before it (#2987 pointed bench-artifacts.yml at a root it never checked out).
                    self.assertIn(action_dir, _workflow_checkout_dirs(steps[: cache[0]]))
        self.assertGreaterEqual(jobs, 18)


if __name__ == "__main__":
    unittest.main()
