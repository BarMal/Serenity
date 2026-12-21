#!/usr/bin/env python3
"""Tests for ci/apt/ensure-xvfb.sh and the workflow steps that run it (#2464):

    python3 -m unittest scripts.test_ensure_xvfb -v

GitHub's Ubuntu images ship xvfb, so a job that needs a virtual display installs nothing when `xvfb-run` is already
there. A bare `apt-get update` failed a Test job on 2026-12-21 for a reason that had nothing to do with xvfb: a
third-party list on the image (packages.microsoft.com) answered 403. When xvfb is missing, the script fetches it through
ci/apt/install-packages.sh, which retries.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_SCRIPT = _ROOT / "ci" / "apt" / "ensure-xvfb.sh"
_WORKFLOWS = _ROOT / ".github" / "workflows"
_JOBS_WITH_A_DISPLAY = ("ci.yml", "perf-nightly-abba.yml", "startup-variance.yml", "typing-while-indexing.yml")

_LOGGING = """\
#!/usr/bin/env bash
echo "$(basename "$0") $*" >> "$FAKE_LOG"
exit 0
"""


class EnsureXvfbTest(unittest.TestCase):
    def setUp(self) -> None:
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.bin = self.root / "bin"
        self.bin.mkdir()
        self.log = self.root / "calls.log"
        for name in ("apt-get", "dpkg"):
            self._fake(name)
        self.tools = self.root / "tools"
        self.tools.mkdir()
        for tool in ("bash", "basename", "dirname", "mkdir", "seq", "sleep"):
            found = shutil.which(tool)
            assert found, tool
            (self.tools / tool).symlink_to(found)

    def _fake(self, name: str) -> None:
        fake = self.bin / name
        fake.write_text(_LOGGING)
        fake.chmod(0o755)

    def _run(self) -> subprocess.CompletedProcess[str]:
        environment = {
            "PATH": f"{self.bin}{os.pathsep}{self.tools}",
            "HOME": str(self.root),
            "SUDO": "",
            "APT_RETRY_SLEEP": "0",
            "FAKE_LOG": str(self.log),
        }
        return subprocess.run(
            [shutil.which("bash") or "bash", str(_SCRIPT), str(self.root / "archive")],
            capture_output=True,
            text=True,
            env=environment,
            timeout=60,
        )

    def _calls(self) -> list[str]:
        return self.log.read_text().splitlines() if self.log.exists() else []

    def test_a_runner_without_xvfb_fetches_it_through_the_retrying_installer(self) -> None:
        result = self._run()
        self.assertEqual(0, result.returncode, result.stderr)
        install = next(call for call in self._calls() if " install" in call)
        self.assertIn("Acquire::Retries=5", install)
        self.assertRegex(install, r"\bxvfb$")

    def test_a_runner_that_has_xvfb_installs_nothing(self) -> None:
        self._fake("xvfb-run")
        result = self._run()
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual([], self._calls())
        self.assertIn("xvfb-run is already installed", result.stderr)

    def test_the_script_is_executable_by_the_jobs(self) -> None:
        self.assertTrue(_SCRIPT.exists())
        self.assertTrue(_SCRIPT.stat().st_mode & 0o111, "the jobs run the script directly")


class WorkflowsEnsureXvfbTest(unittest.TestCase):
    def test_no_job_that_needs_a_display_runs_a_bare_apt_get_for_xvfb(self) -> None:
        for name in _JOBS_WITH_A_DISPLAY:
            text = (_WORKFLOWS / name).read_text()
            with self.subTest(workflow=name):
                self.assertNotRegex(text, r"apt-get install[^\n]*\bxvfb\b")
                self.assertIn("ci/apt/ensure-xvfb.sh", text)


if __name__ == "__main__":
    unittest.main()
