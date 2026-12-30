#!/usr/bin/env python3
"""Checks how CI re-measures a flagged benchmark before it fails the build (#3271):

    python3 -m unittest scripts.test_perf_confirmation_launches -v

The step's own shell runs here, against stand-ins for the benchmark launcher and the comparison.
"""

from __future__ import annotations

import subprocess
import tempfile
import textwrap
import unittest
from pathlib import Path

from scripts.test_ci_workflow import _job
from scripts.test_perf_compile_once import _step

_FLAGS = """
import sys
args = sys.argv[1:]
with open("compared.txt", "a") as out:
    out.write(" ".join(args) + "\\n")
if "--write-flagged" in args:
    open("perf-runs/flagged.txt", "w").write("slow.row\\n")
    sys.exit(2)
"""

_LAUNCHER = 'echo "$@" >> launched.txt\n'


class ConfirmationLaunchesTests(unittest.TestCase):
    def _run(self, job: str) -> tuple[list[str], list[str]]:
        step = _step(_job(job), "Check for a performance regression")
        script = textwrap.dedent(step.split("        run: |\n", 1)[1])
        with tempfile.TemporaryDirectory() as folder:
            root = Path(folder)
            for path, text in {
                ".github/scripts/run-perf-benchmark.sh": _LAUNCHER,
                "scripts/compare_perf_runs.py": _FLAGS,
                **{f"perf-runs/{side}-{n}.csv": "rows\n" for side in ("base", "head") for n in (1, 2, 3)},
            }.items():
                (root / path).parent.mkdir(parents=True, exist_ok=True)
                (root / path).write_text(text)
            done = subprocess.run(
                ["bash", "-c", script],
                cwd=root,
                env={"PATH": "/usr/bin:/bin", "RUNNER_TEMP": "/tmp/runner"},
                capture_output=True,
                text=True,
            )
            self.assertEqual(done.returncode, 0, done.stderr)
            return (root / "launched.txt").read_text().splitlines(), (root / "compared.txt").read_text().splitlines()

    def test_a_flagged_benchmark_is_launched_seven_times_a_side_in_alternating_order(self) -> None:
        for job in ("perf", "perf-2x"):
            with self.subTest(job=job):
                launched, _ = self._run(job)
                sides = [line.split()[1].removeprefix("perf-runs/confirm-").removesuffix(".csv") for line in launched]
                expected = []
                for pair in range(1, 8):
                    order = ("base", "head") if pair % 2 else ("head", "base")
                    expected += [f"{side}-{pair}" for side in order]
                self.assertEqual(sides, expected)
                self.assertTrue(all(line.endswith(" slow.row") for line in launched))

    def test_every_confirmation_launch_is_judged_and_the_first_pass_stays_at_three(self) -> None:
        for job in ("perf", "perf-2x"):
            with self.subTest(job=job):
                _, (first, confirmation) = self._run(job)
                runs = lambda prefix, count: " ".join(f"perf-runs/{prefix}-{n}.csv" for n in range(1, count + 1))
                self.assertEqual(
                    first, f"--base {runs('base', 3)} --head {runs('head', 3)} --write-flagged perf-runs/flagged.txt"
                )
                self.assertEqual(
                    confirmation,
                    f"--base {runs('confirm-base', 7)} --head {runs('confirm-head', 7)} --only perf-runs/flagged.txt",
                )


if __name__ == "__main__":
    unittest.main()
