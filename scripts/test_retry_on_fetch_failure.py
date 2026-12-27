#!/usr/bin/env python3
"""Tests for ci/sbt/retry-on-fetch-failure.sh and the style step that runs it (#2464):

    python3 -m unittest scripts.test_retry_on_fetch_failure -v

scalafmt fetches its own core at the version .scalafmt.conf names. On 2026-12-21 that fetch failed a Style job within a
second (run 50854580059, "scalafmt: [v3.9.3] failed to download"), on a commit whose Style check had already passed. The
script runs a command again only when its output says a download failed, so a real style or compile failure still fails
the step on the first attempt.

Maven Central also refuses a burst of downloads with HTTP 429, and coursier then fails the resolution (#2970's Test
shard 2, job 158193758091: "download error: Caught java.io.IOException (Server returned HTTP response code: 429 for URL:
https://repo1.maven.org/..."). That is retried too, after a pause that doubles each time (60, 120, 240 s), so a later
attempt lands outside the rate-limit window. Pauses of 30 and 60 s were not enough: a perf shard of run 51219266881 was
refused on all three of its attempts. Every sbt run in ci.yml goes through the script, since any of them can be the
first to resolve on a runner.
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

# coursier's text for a 429, as #2970's Test shard 2 printed it (job 158193758091).
_COURSIER_429 = (
    "[error] (update) sbt.librarymanagement.ResolveException: Error downloading org.ow2.asm:asm:9.8\n"
    "[error]   download error: Caught java.io.IOException (Server returned HTTP response code: 429 for URL: "
    "https://repo1.maven.org/maven2/org/ow2/asm/asm/9.8/asm-9.8.pom) while downloading "
    "https://repo1.maven.org/maven2/org/ow2/asm/asm/9.8/asm-9.8.pom"
)

# sbt's launcher words its own 429 differently, as #2974's SDL3 job printed it (job 158389391142).
_LAUNCHER_429 = (
    "[error] [launcher] xsbt.boot.internal.shaded.coursier.error.ResolutionError$CantDownloadModule: "
    "Error downloading org.scala-sbt:sbt:1.10.7\n"
    "  not found: /home/runner/.ivy2/local/org.scala-sbt/sbt/1.10.7/ivys/ivy.xml\n"
    "  retryable HTTP error: "
    "https://repo1.maven.org/maven2/org/scala-sbt/sbt/1.10.7/sbt-1.10.7.pom (HTTP 429)\n"
    "[error] [launcher] could not retrieve sbt 1.10.7"
)

# Prints a download failure for the first FAKE_FETCH_FAILS calls, coursier's 429 for the first FAKE_429_FAILS, or
# FAKE_OTHER_FAILURE's text, and logs each call.
_FAKE = """\
#!/usr/bin/env bash
echo "sbt $*" >> "$FAKE_LOG"
n=$(grep -c . "$FAKE_LOG")
if (( n <= ${FAKE_FETCH_FAILS:-0} )); then
  echo "[error] scalafmt: [v3.9.3] failed to download [/repo/.scalafmt.conf]"
  exit 1
fi
if (( n <= ${FAKE_429_FAILS:-0} )); then
  printf '%b\\n' "$FAKE_429_TEXT"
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
        # The script's pauses go to this `sleep`, which only records them.
        self.bin = self.root / "bin"
        self.bin.mkdir()
        self.pauses = self.root / "pauses.log"
        fake_sleep = self.bin / "sleep"
        fake_sleep.write_text(f'#!/usr/bin/env bash\necho "$1" >> "{self.pauses}"\n')
        fake_sleep.chmod(0o755)

    def _run(self, **env: str) -> subprocess.CompletedProcess[str]:
        environment = {
            **os.environ,
            "PATH": f"{self.bin}{os.pathsep}{os.environ['PATH']}",
            "FAKE_LOG": str(self.log),
            "FAKE_429_TEXT": _COURSIER_429,
            "FETCH_RETRY_SLEEP": "0",
            **env,
        }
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

    def test_a_download_that_keeps_failing_fails_after_four_attempts(self) -> None:
        result = self._run(FAKE_FETCH_FAILS="99")
        self.assertNotEqual(0, result.returncode)
        self.assertEqual(4, len(self._calls()))

    def test_a_resolution_refused_with_429_runs_the_command_again(self) -> None:
        result = self._run(FAKE_429_FAILS="1")
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.assertEqual(2, len(self._calls()))
        self.assertIn("Server returned HTTP response code: 429", result.stdout)

    def test_sbt_itself_refused_with_429_runs_the_command_again(self) -> None:
        result = self._run(FAKE_429_FAILS="1", FAKE_429_TEXT=_LAUNCHER_429)
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.assertEqual(2, len(self._calls()))
        self.assertIn("(HTTP 429)", result.stdout)

    def test_a_429_that_keeps_coming_fails_after_four_attempts(self) -> None:
        result = self._run(FAKE_429_FAILS="99")
        self.assertNotEqual(0, result.returncode)
        self.assertEqual(4, len(self._calls()))

    def test_a_missing_artifact_is_not_a_429_and_fails_at_once(self) -> None:
        result = self._run(
            FAKE_OTHER_FAILURE="[error] (update) sbt.librarymanagement.ResolveException: Error downloading a:b:1.0\n"
            "[error]   not found: https://repo1.maven.org/maven2/a/b/1.0/b-1.0.pom"
        )
        self.assertNotEqual(0, result.returncode)
        self.assertEqual(1, len(self._calls()))

    def test_each_pause_is_twice_the_one_before(self) -> None:
        self._run(FAKE_429_FAILS="99", FETCH_RETRY_SLEEP="5")
        self.assertEqual(["5", "10", "20"], self.pauses.read_text().splitlines())

    def test_the_first_pause_is_a_minute_by_default(self) -> None:
        result = self._run(FAKE_FETCH_FAILS="1", FETCH_RETRY_SLEEP="")
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.assertEqual(["60"], self.pauses.read_text().splitlines())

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


class EverySbtRunTest(unittest.TestCase):
    def test_every_sbt_run_in_ci_goes_through_the_retry(self) -> None:
        runs = [line for line in _CI.splitlines() if re.search(r"\bsbt -v ", line) and not line.lstrip().startswith("#")]
        self.assertGreater(len(runs), 10)
        for line in runs:
            with self.subTest(line=line.strip()):
                self.assertRegex(line, r"retry-on-fetch-failure\.sh\"? sbt -v ")


if __name__ == "__main__":
    unittest.main()
