#!/usr/bin/env python3
"""Tests for ci/sbt/retry-on-fetch-failure.sh and the style step that runs it (#2464):

    python3 -m unittest scripts.test_retry_on_fetch_failure -v

scalafmt fetches its own core at the version .scalafmt.conf names. On 2026-12-21 that fetch failed a Style job within a
second (run 50854580059, "scalafmt: [v3.9.3] failed to download"), on a commit whose Style check had already passed. The
script runs a command again only when its output says a download failed, so a real style or compile failure still fails
the step on the first attempt.
"""

from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_SCRIPT = _ROOT / "ci" / "sbt" / "retry-on-fetch-failure.sh"
_CI = (_ROOT / ".github" / "workflows" / "ci.yml").read_text()

# Prints a download failure for the first FAKE_FETCH_FAILS calls, or FAKE_OTHER_FAILURE's text, and logs each call.
_FAKE = """\
#!/usr/bin/env bash
echo "sbt $*" >> "$FAKE_LOG"
n=$(grep -c . "$FAKE_LOG")
if (( n <= ${FAKE_FETCH_FAILS:-0} )); then
  echo "[error] scalafmt: [v3.9.3] failed to download [/repo/.scalafmt.conf]"
  exit 1
fi
if [[ -n "${FAKE_OTHER_FAILURE:-}" ]]; then
  echo "$FAKE_OTHER_FAILURE"
  exit 1
fi
echo "[success] Total time: 1 s"
"""


class RetryOnFetchFailureTest(unittest.TestCase):
    def setUp(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.fake = self.root / "fake-sbt"
        self.fake.write_text(_FAKE)
        self.fake.chmod(0o755)
        self.log = self.root / "calls.log"

    def _run(self, **env: str) -> subprocess.CompletedProcess[str]:
        environment = {**os.environ, "FAKE_LOG": str(self.log), "FETCH_RETRY_SLEEP": "0", **env}
        return subprocess.run(
            ["bash", str(_SCRIPT), str(self.fake), "-v", "scalafmtAll"],
            capture_output=True,
            text=True,
            env=environment,
            timeout=60,
        )

    def _calls(self) -> list[str]:
        return self.log.read_text().splitlines() if self.log.exists() else []

    def test_a_command_that_works_runs_once(self) -> None:
        result = self._run()
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.assertEqual(["sbt -v scalafmtAll"], self._calls())

    def test_a_failed_download_runs_the_command_again(self) -> None:
        result = self._run(FAKE_FETCH_FAILS="1")
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.assertEqual(2, len(self._calls()))
        self.assertIn("failed to download", result.stdout)

    def test_a_download_that_keeps_failing_fails_after_three_attempts(self) -> None:
        result = self._run(FAKE_FETCH_FAILS="99")
        self.assertNotEqual(0, result.returncode)
        self.assertEqual(3, len(self._calls()))

    def test_any_other_failure_fails_at_once(self) -> None:
        result = self._run(FAKE_OTHER_FAILURE="[error] (Compile / scalafix) 2 errors found")
        self.assertNotEqual(0, result.returncode)
        self.assertEqual(1, len(self._calls()))
        self.assertIn("2 errors found", result.stdout)

    def test_the_script_is_executable_by_the_job(self) -> None:
        self.assertTrue(_SCRIPT.exists())
        self.assertTrue(_SCRIPT.stat().st_mode & 0o111, "the job runs the script directly")


class StyleStepTest(unittest.TestCase):
    def test_the_style_step_runs_scalafmt_through_the_retry(self) -> None:
        step = re.search(r"- name: Apply scalafmt and scalafix\n(?:\s+.+\n)+?\s+run: (.+)", _CI)
        self.assertIsNotNone(step)
        self.assertRegex(step.group(1), r"^ci/sbt/retry-on-fetch-failure\.sh sbt -v scalafmtAll ")


if __name__ == "__main__":
    unittest.main()
