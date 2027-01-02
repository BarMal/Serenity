#!/usr/bin/env python3
"""Checks the Skiko natives workflow (#2028, #2879):

    python3 -m unittest scripts.test_skiko_natives_workflow -v

A run started by hand builds every runner group it was asked for: publishing needs all four, so the repository-wide
switch that turns cross-OS jobs off for pull requests and the merge train must not stop a deliberate dispatch.
"""

from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

_ROOT = Path(__file__).resolve().parent.parent
_WORKFLOW = (_ROOT / ".github" / "workflows" / "skiko-natives.yml").read_text()


def _job(name: str) -> str:
    lines = _WORKFLOW.splitlines()
    start = next(i for i, line in enumerate(lines) if line == f"  {name}:")
    end = next((i for i in range(start + 1, len(lines)) if re.match(r"^  [A-Za-z0-9_-]+:\s*$", lines[i])), len(lines))
    return "\n".join(lines[start:end])


def _condition(job: str) -> str:
    found = re.search(r"(?m)^    if: (.+)$", _job(job))
    assert found is not None, f"{job} has no condition"
    return found.group(1)


def _script(path: Path, body: str) -> None:
    path.write_text(f"#!/usr/bin/env bash\n{body}\n")
    path.chmod(0o755)


class CrossOsGroupTests(unittest.TestCase):
    def test_a_dispatch_builds_macos_and_windows_whatever_the_cross_os_switch_says(self) -> None:
        for job, group in (("build-macos", "macos"), ("build-windows", "windows")):
            with self.subTest(job=job):
                condition = _condition(job)
                self.assertIn(f"needs.plan.outputs.{group} == 'true'", condition)
                self.assertIn(
                    "(github.event_name == 'workflow_dispatch' || vars.CROSS_OS_CI != 'off')",
                    condition,
                )

    def test_a_pull_request_still_honours_the_cross_os_switch(self) -> None:
        for job in ("build-macos", "build-windows"):
            with self.subTest(job=job):
                self.assertIn("vars.CROSS_OS_CI != 'off'", _condition(job))

    def test_the_linux_groups_are_never_behind_the_cross_os_switch(self) -> None:
        for job in ("build-linux-x64", "build-linux-arm64"):
            with self.subTest(job=job):
                self.assertNotIn("CROSS_OS_CI", _condition(job))


class UnpackSkiaTests(unittest.TestCase):
    """The `skiko` phase, with Gradle stubbed out: what it leaves for Skiko to link against."""

    def test_windows_unpacks_the_skia_archives_without_unzip(self) -> None:
        # The windows-2022 image dropped unzip from Git's bash in December 2026.
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            tools = root / "bin"
            tools.mkdir()
            _script(tools / "unzip", "echo 'unzip: command not found' >&2; exit 127")
            work = root / "work"
            (work / "skiko").mkdir(parents=True)
            _script(work / "skiko" / "gradlew", "exit 0")
            (work / "skia-zips").mkdir()
            for machine in ("x64", "arm64"):
                with zipfile.ZipFile(work / "skia-zips" / f"Skia-m0-windows-Release-{machine}.zip", "w") as archive:
                    archive.writestr(f"out/Release-windows-{machine}/skia.lib", "skia")
                    archive.writestr(f"out/Release-windows-{machine}/libskcms.lib", "skcms")

            run = subprocess.run(
                ["bash", str(_ROOT / "ci/skiko/build-natives.sh"), "windows", str(work), str(root / "repo"), "skiko"],
                env={**os.environ, "PATH": f"{tools}{os.pathsep}{os.environ['PATH']}", "HOME": temp},
                capture_output=True,
                text=True,
            )

            self.assertEqual(run.returncode, 0, run.stderr)
            for machine in ("x64", "arm64"):
                built = work / "skia-dir" / "out" / f"Release-windows-{machine}"
                self.assertEqual(sorted(os.listdir(built)), ["skcms.lib", "skia.lib"])


if __name__ == "__main__":
    unittest.main()
