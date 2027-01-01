#!/usr/bin/env python3
"""Checks on the nightly GL timing run (#2575 C5):

    python3 -m unittest scripts.test_perf_nightly_gl -v

.github/workflows/perf-nightly-gl.yml runs bench/gl-nightly.sh, which launches the GL frame rows several times on one build
and keeps every launch's CSV. It judges no time: it fails only when a launch did not measure what the others did.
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
_SCRIPT = _ROOT / "bench" / "gl-nightly.sh"
_WORKFLOW = _ROOT / ".github" / "workflows" / "perf-nightly-gl.yml"

_FAKE_JAVA = """#!/usr/bin/env bash
echo "$*" >> "$FAKE_JAVA_LOG"
launch="$(wc -l < "$FAKE_JAVA_LOG")"
echo "noise before the results"
[ "$launch" = "${FAIL_LAUNCH:-}" ] && exit 1
echo "Serenity performance benchmarks"
echo "context,gl_renderer,llvmpipe"
echo "name,iterations,p50_ms"
echo "skia_gl.gl.typing_frame_2x,12,$launch"
[ "$launch" = "${SHORT_LAUNCH:-}" ] || echo "skia_gl.gl.cold_frame_2x,6,$launch"
"""


class GlNightlyScriptTests(unittest.TestCase):
    def _run(self, **extra_env: str) -> tuple[subprocess.CompletedProcess, list[str], Path]:
        directory = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, directory, True)
        java = directory / "bin" / "java"
        java.parent.mkdir()
        java.write_text(_FAKE_JAVA)
        java.chmod(0o755)
        (directory / "perf.jar").write_text("jar")
        (directory / "sdl").mkdir()
        (directory / "sdl" / "libSDL3.so.0").write_text("library")
        log = directory / "java.log"
        env = dict(
            os.environ,
            PATH=f"{directory / 'bin'}{os.pathsep}{os.environ['PATH']}",
            FAKE_JAVA_LOG=str(log),
            GL_LAUNCHES="3",
            GL_ALLOCATION_LAUNCHES="2",
            **extra_env,
        )
        out = directory / "out"
        result = subprocess.run(
            ["bash", str(_SCRIPT), str(directory / "perf.jar"), str(directory / "sdl"), str(out)],
            capture_output=True,
            text=True,
            check=False,
            env=env,
        )
        return result, log.read_text().splitlines() if log.exists() else [], out

    def test_every_launch_keeps_its_own_csv_from_the_title_on(self) -> None:
        result, _, out = self._run()
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertEqual(
            ["alloc-1.csv", "alloc-2.csv", "run-1.csv", "run-2.csv", "run-3.csv"],
            sorted(path.name for path in out.glob("*-[0-9].csv")),
        )
        self.assertTrue((out / "run-2.csv").read_text().startswith("Serenity performance benchmarks\n"))
        self.assertIn("skia_gl.gl.typing_frame_2x,12,2", (out / "run-2.csv").read_text())

    def test_each_launch_is_a_new_jvm_on_the_offscreen_gl_driver(self) -> None:
        _, launches, _ = self._run()
        self.assertEqual(5, len(launches))
        for launch in launches:
            self.assertIn("-Dserenity.sdl3.library.path=", launch)
            self.assertIn("-Dserenity.sdl3.driver=offscreen", launch)
            self.assertIn("com.serenity.perf.SkiaGlFrameBenchmarks", launch)

    def test_only_the_allocation_launches_run_without_escape_analysis(self) -> None:
        _, launches, _ = self._run()
        self.assertEqual([False] * 3 + [True] * 2, ["-XX:-DoEscapeAnalysis" in launch for launch in launches])

    def test_it_says_what_it_ran_on(self) -> None:
        _, _, out = self._run()
        context = (out / "context.csv").read_text().splitlines()
        self.assertEqual(
            ["commit", "started_at", "runner_image", "cpu", "launches", "allocation_launches"],
            [line.split(",", 2)[1] for line in context],
        )
        self.assertTrue(all(line.split(",", 2)[0] == "context" and line.split(",", 2)[2] for line in context))

    def test_each_csv_says_when_its_launch_started(self) -> None:
        _, _, out = self._run()
        for path in out.glob("*-[0-9].csv"):
            self.assertRegex(
                path.read_text().splitlines()[1],
                r"^context,launch_started_at,\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ$",
            )

    def test_the_launch_count_is_even_so_a_night_splits_into_equal_halves(self) -> None:
        launches = int(re.search(r"GL_LAUNCHES:-(\d+)", _SCRIPT.read_text()).group(1))
        self.assertGreaterEqual(launches, 4)
        self.assertEqual(0, launches % 2)

    def test_a_launch_that_measured_nothing_fails_the_run_and_the_others_still_run(self) -> None:
        result, launches, out = self._run(FAIL_LAUNCH="2")
        self.assertEqual(1, result.returncode)
        self.assertIn("run-2.csv", result.stderr)
        self.assertEqual(5, len(launches))
        self.assertIn("skia_gl.gl.typing_frame_2x", (out / "run-3.csv").read_text())

    def test_a_launch_that_missed_a_row_fails_the_run(self) -> None:
        result, _, _ = self._run(SHORT_LAUNCH="3")
        self.assertEqual(1, result.returncode)
        self.assertIn("run-3.csv", result.stderr)

    def test_a_missing_jar_or_library_is_refused_before_anything_runs(self) -> None:
        with tempfile.TemporaryDirectory() as out:
            result = subprocess.run(
                ["bash", str(_SCRIPT), "/nonexistent/perf.jar", out, out], capture_output=True, text=True, check=False
            )
        self.assertEqual(2, result.returncode)
        self.assertIn("not found", result.stderr)


class WorkflowShapeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.text = _WORKFLOW.read_text()

    def test_it_runs_on_a_schedule_and_by_hand_and_never_on_a_pull_request(self) -> None:
        self.assertRegex(self.text, r"(?m)^  schedule:\n(    #.*\n)*    - cron: ")
        self.assertRegex(self.text, r"(?m)^  workflow_dispatch:")
        self.assertNotIn("pull_request", self.text)

    def test_it_measures_with_the_script_on_the_pinned_sdl(self) -> None:
        self.assertIn("uses: ./.github/actions/build-sdl3", self.text)
        self.assertRegex(self.text, r"bash bench/gl-nightly\.sh ")

    def test_the_csvs_are_kept_even_when_a_launch_failed(self) -> None:
        self.assertRegex(self.text, r"if: always\(\)\n\s+uses: actions/upload-artifact@v7")
        self.assertIn("retention-days: 90", self.text)

    def test_the_gl_stack_is_warmed_before_the_rows_are_timed_so_a_cold_libllvm_is_not_in_a_row(self) -> None:
        warm = self.text.index("warm-page-cache.sh gl")
        self.assertLess(warm, self.text.index("bench/gl-nightly.sh"))
        self.assertGreater(warm, self.text.index("Install Mesa EGL"))
        step = self.text[self.text.rindex("      - name:", 0, warm) : warm]
        self.assertIn("continue-on-error: true", step)

    def test_it_is_not_part_of_the_abba_whose_last_success_is_the_next_baseline(self) -> None:
        abba = (_ROOT / ".github" / "workflows" / "perf-nightly-abba.yml").read_text()
        self.assertNotIn("gl-nightly.sh", abba)


if __name__ == "__main__":
    unittest.main()
