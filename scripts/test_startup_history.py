#!/usr/bin/env python3
"""Tests for scripts/startup_history.py, the start-up history the Desktop Publish nightly keeps:

    python3 -m unittest scripts.test_startup_history -v

Each night's `startup` job times the image it just built (bench/startup.py) and appends that night to a history it
carries from the previous night's artifact. The step summary shows the last seven nights with tonight's change against
their median, and a weekly comment on #2575 carries the same table. Nothing gates: the orchestrator sets a threshold once
14 nights have measured a runner's spread.
"""

from __future__ import annotations

import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

_SCRIPTS = Path(__file__).resolve().parent
sys.path.insert(0, str(_SCRIPTS))
import startup_history as sh  # noqa: E402

# bench/startup.py's output, as yesterday's nightly image wrote it.
_STARTUP_CSV = """Serenity startup benchmarks
context,discarded_runs,1
context,discarded_warm_ms,3387.1
name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,allocation_p95_bytes,retained_bytes
startup.cold.first_frame,10,1,1,2150.0,2232.79,2368.46,2368.46,,,
startup.normal.first_frame,10,1,1,758.6,823.49,873.56,873.56,,,
startup.returning.first_frame,10,1,1,934.6,960.26,1013.12,1013.12,,,
startup.warm.first_frame,10,1,1,728.3,745.90,778.19,778.19,,,
"""


def _night(day: int, warm: float, run_id: int | None = None, sha: str = "") -> sh.Night:
    return sh.Night(
        date=f"2026-12-{day:02d}",
        run_id=run_id if run_id is not None else 1000 + day,
        sha=sha or f"{day:02d}" * 20,
        p50={"warm": warm, "normal": warm + 80, "returning": warm + 210, "cold": warm + 1500},
    )


class ParseTests(unittest.TestCase):
    def test_tonight_takes_the_p50_of_each_first_frame_row(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "startup.csv"
            path.write_text(_STARTUP_CSV)
            self.assertEqual(
                {"warm": 745.90, "normal": 823.49, "returning": 960.26, "cold": 2232.79}, sh.read_tonight(str(path))
            )


class HistoryTests(unittest.TestCase):
    def test_the_history_survives_a_round_trip_through_its_file(self) -> None:
        nights = [_night(20, 900.0), _night(21, 880.5)]
        with tempfile.TemporaryDirectory() as directory:
            path = str(Path(directory) / "history.csv")
            sh.write_history(path, nights)
            self.assertEqual(nights, sh.read_history(path))

    def test_a_missing_history_is_empty(self) -> None:
        self.assertEqual([], sh.read_history("/nonexistent/history.csv"))

    def test_tonight_is_appended_in_date_order(self) -> None:
        self.assertEqual([20, 21, 22], [int(n.date[-2:]) for n in sh.with_tonight([_night(20, 1.0), _night(22, 1.0)], _night(21, 1.0))])

    def test_a_re_run_of_the_same_run_replaces_its_night(self) -> None:
        nights = sh.with_tonight([_night(20, 900.0, run_id=7)], _night(20, 850.0, run_id=7))
        self.assertEqual([850.0], [n.p50["warm"] for n in nights])


class SummaryTests(unittest.TestCase):
    def test_it_shows_the_last_seven_nights_newest_last(self) -> None:
        nights = [_night(day, 900.0 + day) for day in range(10, 20)]
        table = sh.summary(nights)
        rows = [line for line in table.splitlines() if line.startswith("| 2026-")]
        self.assertEqual([f"| 2026-12-{day} " for day in range(13, 20)], [row[: len("| 2026-12-13 ")] for row in rows])

    def test_each_row_names_the_short_commit_and_the_p50_of_every_mode_in_whole_ms(self) -> None:
        table = sh.summary([_night(20, 745.9, sha="abcdef1234" + "0" * 30)])
        self.assertIn("| 2026-12-20 | `abcdef123` | 746 | 826 | 956 | 2246 |", table)
        self.assertIn("| night | commit | warm | normal | returning | cold |", table)

    def test_tonight_is_compared_with_the_median_of_the_nights_before_it(self) -> None:
        nights = [_night(20, 900.0), _night(21, 910.0), _night(22, 950.0), _night(23, 930.0)]
        # The median of 900, 910 and 950 is 910; 930 is 20 ms (2.2%) slower.
        self.assertIn("warm +20 ms (+2.2%)", sh.summary(nights))

    def test_a_faster_night_shows_a_negative_change(self) -> None:
        self.assertIn("warm -50 ms (-5.6%)", sh.summary([_night(20, 900.0), _night(21, 850.0)]))

    def test_one_night_before_is_named_in_the_singular(self) -> None:
        self.assertIn("Tonight against the night before:", sh.summary([_night(20, 900.0), _night(21, 850.0)]))

    def test_an_unchanged_mode_shows_no_sign(self) -> None:
        nights = [_night(20, 900.0), sh.Night("2026-12-21", 9, "ab" * 20, {"warm": 900.2})]
        self.assertIn("warm 0 ms (0.0%)", sh.summary(nights))

    def test_the_first_night_has_nothing_to_compare_with(self) -> None:
        self.assertIn("First night recorded", sh.summary([_night(20, 900.0)]))

    def test_it_says_what_was_measured_and_that_nothing_gates(self) -> None:
        table = sh.summary([_night(20, 900.0), _night(21, 905.0)])
        self.assertIn("the commit the Cross-OS nightly tested, not master's head", table)
        self.assertIn("Report-only", table)
        self.assertIn("2 of 14 nights", table)

    def test_once_fourteen_nights_are_in_it_says_a_threshold_can_be_proposed(self) -> None:
        nights = [_night(day, 900.0) for day in range(1, 16)]
        self.assertIn("15 nights recorded: enough to propose a threshold", sh.summary(nights))

    def test_a_mode_a_night_lacks_is_shown_as_missing(self) -> None:
        night = sh.Night("2026-12-20", 1, "ab" * 20, {"warm": 900.0})
        self.assertIn("| 2026-12-20 | `ababababa` | 900 | – | – | – |", sh.summary([night]))


class ExpectedStepTests(unittest.TestCase):
    """bench/startup-steps.csv names changes expected to move the rows (#3037 retrained the AOT cache on a session
    launch: warm about +50 ms, returning about -120 ms). A step is compared only with the nights since it, and named
    while it is in view, so it is not read as a regression."""

    _STEP = sh.Step(first_night="2026-12-22", pr=3037, note="AOT training on a session launch: warm about +50 ms")

    def test_the_steps_file_is_read(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "steps.csv"
            path.write_text("first_night,pr,note\n2026-12-22,3037,\"warm about +50 ms, returning about -120 ms\"\n")
            self.assertEqual(
                [sh.Step("2026-12-22", 3037, "warm about +50 ms, returning about -120 ms")], sh.read_steps(str(path))
            )

    def test_the_repository_steps_file_parses(self) -> None:
        sh.read_steps(str(_SCRIPTS.parent / "bench" / "startup-steps.csv"))

    def test_a_missing_steps_file_has_no_steps(self) -> None:
        self.assertEqual([], sh.read_steps("/nonexistent/steps.csv"))

    def test_tonight_is_compared_only_with_the_nights_since_the_step(self) -> None:
        nights = [_night(20, 800.0), _night(21, 800.0), _night(22, 850.0), _night(23, 860.0)]
        self.assertIn("Tonight against the night before: warm +10 ms (+1.2%)", sh.summary(nights, [self._STEP]))

    def test_the_first_night_of_a_step_has_nothing_to_compare_with(self) -> None:
        nights = [_night(20, 800.0), _night(21, 800.0), _night(22, 850.0)]
        self.assertIn("First night since the expected step from #3037", sh.summary(nights, [self._STEP]))

    def test_the_step_is_named_while_it_is_in_view(self) -> None:
        nights = [_night(20, 800.0), _night(22, 850.0)]
        self.assertIn("Expected step from #3037 on 2026-12-22: AOT training on a session launch", sh.summary(nights, [self._STEP]))

    def test_a_step_out_of_view_is_not_named(self) -> None:
        nights = [_night(day, 850.0) for day in range(22, 31)]
        self.assertNotIn("Expected step", sh.summary(nights, [self._STEP]))

    def test_the_nights_towards_a_threshold_count_from_the_step(self) -> None:
        nights = [_night(20, 800.0), _night(21, 800.0), _night(22, 850.0), _night(23, 860.0)]
        self.assertIn("2 of 14 nights", sh.summary(nights, [self._STEP]))

    def test_a_step_after_tonight_changes_nothing(self) -> None:
        later = sh.Step("2026-12-30", 9999, "later")
        nights = [_night(20, 900.0), _night(21, 850.0)]
        self.assertEqual(sh.summary(nights), sh.summary(nights, [later]))


class ConfiguredModeTests(unittest.TestCase):
    """bench/startup.py --configured adds normal and returning launches whose home has a user's config.conf. Their columns
    appear once a night has them, beside the plain rows, which keep their meaning: a home with no config."""

    def _configured(self, day: int, warm: float) -> sh.Night:
        night = _night(day, warm)
        return sh.Night(night.date, night.run_id, night.sha, {**night.p50, "normal_configured": warm + 330, "returning_configured": warm + 460})

    def test_tonight_takes_the_configured_rows_too(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "startup.csv"
            path.write_text(_STARTUP_CSV + "startup.normal_configured.first_frame,10,1,1,1000,1080.4,1100,1100,,,\n")
            self.assertEqual(1080.4, sh.read_tonight(str(path))["normal_configured"])

    def test_the_configured_columns_appear_once_a_night_has_them(self) -> None:
        table = sh.summary([_night(20, 900.0), self._configured(21, 900.0)])
        self.assertIn("| night | commit | warm | normal | returning | cold | normal_configured | returning_configured |", table)
        self.assertIn("| 2026-12-20 | `202020202` | 900 | 980 | 1110 | 2400 | – | – |", table)

    def test_the_plain_and_configured_rows_are_labelled(self) -> None:
        table = sh.summary([self._configured(21, 900.0)])
        self.assertIn("normal and returning start with no config.conf; the _configured columns with a user's", table)

    def test_without_configured_rows_the_table_is_unchanged(self) -> None:
        table = sh.summary([_night(20, 900.0)])
        self.assertNotIn("configured", table)

    def test_the_change_line_covers_the_configured_rows(self) -> None:
        self.assertIn("returning_configured +10 ms", sh.summary([self._configured(20, 900.0), self._configured(21, 910.0)]))


class WeeklyTests(unittest.TestCase):
    def test_the_comment_goes_out_on_mondays(self) -> None:
        self.assertTrue(sh.is_weekly("2026-12-28"))
        self.assertFalse(sh.is_weekly("2026-12-24"))

    def test_the_comment_carries_the_same_table_under_a_perf_heading(self) -> None:
        nights = [_night(day, 900.0) for day in range(20, 28)]
        comment = sh.weekly_comment(nights)
        self.assertTrue(comment.startswith("[perf] Weekly start-up"))
        self.assertIn(sh.summary(nights).split("\n", 1)[1], comment)


class CommandTests(unittest.TestCase):
    def _run(self, directory: Path, date: str, previous: Path | None) -> subprocess.CompletedProcess[str]:
        (directory / "startup.csv").write_text(_STARTUP_CSV)
        args = [
            sys.executable, str(_SCRIPTS / "startup_history.py"),
            "--tonight", str(directory / "startup.csv"), "--sha", "c0ffee" * 6 + "abcd", "--run-id", "42",
            "--date", date, "--history-out", str(directory / "history.csv"),
            "--summary-out", str(directory / "summary.md"), "--comment-out", str(directory / "comment.md"),
        ]
        if previous is not None:
            args += ["--previous", str(previous)]
        return subprocess.run(args, capture_output=True, text=True, timeout=60)

    def test_it_appends_tonight_to_the_previous_history_and_writes_the_summary(self) -> None:
        with tempfile.TemporaryDirectory() as name:
            directory = Path(name)
            previous = directory / "previous.csv"
            sh.write_history(str(previous), [_night(22, 760.0)])
            result = self._run(directory, "2026-12-23", previous)
            self.assertEqual(0, result.returncode, result.stderr)
            self.assertEqual(["2026-12-22", "2026-12-23"], [n.date for n in sh.read_history(str(directory / "history.csv"))])
            self.assertIn("warm -14 ms (-1.9%)", (directory / "summary.md").read_text())
            self.assertFalse((directory / "comment.md").exists())

    def test_without_a_previous_history_it_starts_one(self) -> None:
        with tempfile.TemporaryDirectory() as name:
            directory = Path(name)
            result = self._run(directory, "2026-12-23", None)
            self.assertEqual(0, result.returncode, result.stderr)
            self.assertEqual(1, len(sh.read_history(str(directory / "history.csv"))))

    def test_on_a_monday_it_also_writes_the_weekly_comment(self) -> None:
        with tempfile.TemporaryDirectory() as name:
            directory = Path(name)
            result = self._run(directory, "2026-12-28", None)
            self.assertEqual(0, result.returncode, result.stderr)
            self.assertTrue((directory / "comment.md").read_text().startswith("[perf] Weekly start-up"))


if __name__ == "__main__":
    unittest.main()
