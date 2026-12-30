#!/usr/bin/env python3
"""Unit tests for abba_compare.py:

    python3 -m unittest scripts.test_abba_compare -v
"""

from __future__ import annotations

import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path

_SCRIPTS = Path(__file__).resolve().parent
sys.path.insert(0, str(_SCRIPTS))
from captured_stdout import capture_stdout  # noqa: E402


def capture_stderr_quietly():
    import contextlib
    import io

    return contextlib.redirect_stderr(io.StringIO())


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, _SCRIPTS / f"{name}.py")
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


abba = _load("abba_compare")


def _run(name: str, p50: float, alloc: int | None = None, retained: int | None = None) -> dict:
    return {name: abba.Row(name, p50, p50, alloc, alloc, retained)}


def _runs(name: str, p50s: list[float], alloc: int | None = None, retained: int | None = None) -> list[dict]:
    return [_run(name, p50, alloc, retained) for p50 in p50s]


class TimeThresholdTest(unittest.TestCase):
    def test_non_overlapping_slower_range_blocks(self):
        found = abba.compare(_runs("x", [1.00, 1.01, 1.02, 1.01]), _runs("x", [1.10, 1.12, 1.11, 1.13]))
        self.assertEqual([f.metric for f in found], ["p50_ms"])

    def test_overlapping_ranges_do_not_block_however_far_the_medians_are(self):
        found = abba.compare(_runs("x", [1.00, 1.30, 1.01, 1.02]), _runs("x", [1.20, 1.40, 1.25, 1.22]))
        self.assertEqual(found, [])

    def test_under_five_percent_does_not_block(self):
        found = abba.compare(_runs("x", [10.00, 10.01, 10.02, 10.01]), _runs("x", [10.30, 10.31, 10.32, 10.33]))
        self.assertEqual(found, [])

    def test_under_thirty_microseconds_does_not_block(self):
        found = abba.compare(_runs("x", [0.100, 0.101, 0.102, 0.101]), _runs("x", [0.120, 0.121, 0.122, 0.123]))
        self.assertEqual(found, [])

    def test_a_faster_candidate_does_not_block(self):
        found = abba.compare(_runs("x", [2.0, 2.1, 2.0, 2.1]), _runs("x", [1.0, 1.1, 1.0, 1.1]))
        self.assertEqual(found, [])


class AllocationThresholdTest(unittest.TestCase):
    def test_five_percent_and_eight_kib_blocks(self):
        found = abba.compare(_runs("x", [1.0] * 4, alloc=100_000), _runs("x", [1.0] * 4, alloc=109_000))
        self.assertEqual([f.metric for f in found], ["allocation_p50_bytes"])

    def test_under_eight_kib_does_not_block(self):
        found = abba.compare(_runs("x", [1.0] * 4, alloc=10_000), _runs("x", [1.0] * 4, alloc=17_000))
        self.assertEqual(found, [])

    def test_under_five_percent_does_not_block(self):
        found = abba.compare(_runs("x", [1.0] * 4, alloc=1_000_000), _runs("x", [1.0] * 4, alloc=1_040_000))
        self.assertEqual(found, [])

    def test_rows_without_allocation_are_skipped(self):
        self.assertEqual(abba.compare(_runs("x", [1.0] * 4), _runs("x", [1.0] * 4)), [])


def _batched(name: str, batches_and_allocs: list[tuple[int, int]]) -> list[dict]:
    return [{name: abba.Row(name, 1.0, 1.0, alloc, alloc, None, None, None, batch)} for batch, alloc in batches_and_allocs]


class AllocationAtEqualBatchTest(unittest.TestCase):
    """A row whose frames alternate, a light one and a heavy one, reads its allocation per call over however many calls
    the runner's calibration put in a batch, and that changes from launch to launch: one call at a time reads the light
    or the heavy frame, two read their average. Its allocation is compared only between runs of one batch size, so a
    launch's calibration cannot block it (#3328: about 249 kB a frame one at a time and 305 kB two at a time, on both
    builds)."""

    def test_a_mix_of_batch_sizes_does_not_block_when_each_size_reads_the_same(self):
        a = _batched("x", [(1, 249_000), (2, 305_000), (1, 249_000), (2, 305_000)])
        b = _batched("x", [(2, 305_000), (2, 305_000), (1, 249_000), (2, 305_000)])
        self.assertEqual(abba.compare(a, b), [])

    def test_more_allocation_at_one_batch_size_still_blocks(self):
        a = _batched("x", [(1, 100_000), (2, 150_000), (1, 100_000), (2, 150_000)])
        b = _batched("x", [(1, 120_000), (2, 180_000), (1, 120_000), (2, 180_000)])
        self.assertEqual([f.metric for f in abba.compare(a, b)], ["allocation_p50_bytes"])

    def test_a_row_with_no_batch_size_in_common_is_not_judged_on_allocation_and_is_named(self):
        a = _batched("x", [(1, 100_000)] * 4)
        b = _batched("x", [(2, 200_000)] * 4)
        self.assertEqual(abba.compare(a, b), [])
        self.assertEqual(abba.rows_without_a_shared_batch(a, b), ["x"])

    def test_rows_without_a_batch_are_compared_as_before(self):
        self.assertEqual(
            [f.metric for f in abba.compare(_runs("x", [1.0] * 4, alloc=100_000), _runs("x", [1.0] * 4, alloc=109_000))],
            ["allocation_p50_bytes"],
        )
        self.assertEqual(abba.rows_without_a_shared_batch(_runs("x", [1.0] * 4, alloc=1), _runs("x", [1.0] * 4, alloc=1)), [])

    def test_the_csv_batch_column_is_read(self):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "run.csv"
            path.write_text(
                "Serenity performance benchmarks\n"
                "name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,"
                "allocation_p95_bytes,retained_bytes,allocation_all_threads_p50_bytes,allocation_all_threads_p95_bytes\n"
                "x,128,10,2,0.1,0.2,0.3,0.4,305000,310000,,,\n"
            )
            self.assertEqual(abba._load_runs([str(path)])[0]["x"].batch, 2)


def _all_threads_runs(name: str, own: int, all_threads: int | None) -> list[dict]:
    return [{name: abba.Row(name, 1.0, 1.0, own, own, None, all_threads, all_threads)} for _ in range(4)]


class AllThreadsAllocationTest(unittest.TestCase):
    def test_a_row_reporting_every_thread_is_compared_on_that_column(self):
        found = abba.compare(_all_threads_runs("x", 2_000, 100_000), _all_threads_runs("x", 2_000, 120_000))
        self.assertEqual([f.metric for f in found], ["allocation_all_threads_p50_bytes"])

    def test_the_callers_share_alone_does_not_block_such_a_row(self):
        found = abba.compare(_all_threads_runs("x", 100_000, 500_000), _all_threads_runs("x", 200_000, 500_000))
        self.assertEqual(found, [])

    def test_a_baseline_without_the_column_is_not_compared_on_it(self):
        found = abba.compare(_all_threads_runs("x", 2_000, None), _all_threads_runs("x", 2_000, 900_000))
        self.assertEqual(found, [])

    def test_the_rows_skipped_for_it_are_named(self):
        skipped = abba.rows_missing_all_threads(_all_threads_runs("x", 2_000, None), _all_threads_runs("x", 2_000, 900_000))
        self.assertEqual(skipped, ["x"])

    def test_a_row_without_the_column_on_either_side_keeps_the_callers_share(self):
        found = abba.compare(_all_threads_runs("x", 100_000, None), _all_threads_runs("x", 120_000, None))
        self.assertEqual([f.metric for f in found], ["allocation_p50_bytes"])
        self.assertEqual(abba.rows_missing_all_threads(_all_threads_runs("x", 1, None), _all_threads_runs("x", 1, None)), [])


class AllocationPassTest(unittest.TestCase):
    """Allocation is judged on a second pass run without escape analysis (#2618): with it C2 removes a varying share
    of a frame's allocation from one JVM launch to the next, so the default pass moves a row's allocation by up to
    about 13% with no code change."""

    flat = _runs("x", [1.0] * 4, alloc=1_000_000)

    def test_a_default_pass_difference_does_not_block_when_the_allocation_pass_is_flat(self):
        nine_percent_up = _runs("x", [1.0] * 4, alloc=1_090_000)
        self.assertEqual(abba.compare(self.flat, nine_percent_up, allocation_a=self.flat, allocation_b=self.flat), [])

    def test_a_six_percent_difference_in_the_allocation_pass_blocks(self):
        six_percent_up = _runs("x", [1.0] * 4, alloc=1_060_000)
        found = abba.compare(self.flat, self.flat, allocation_a=self.flat, allocation_b=six_percent_up)
        self.assertEqual([f.metric for f in found], ["allocation_p50_bytes"])

    def test_time_is_still_judged_on_the_default_pass(self):
        slower = _runs("x", [1.2] * 4, alloc=1_000_000)
        found = abba.compare(self.flat, slower, allocation_a=self.flat, allocation_b=self.flat)
        self.assertEqual([f.metric for f in found], ["p50_ms"])

    def test_retained_bytes_are_still_judged_on_the_default_pass(self):
        a = _runs("footprint.x", [0.0] * 4, retained=10_000_000)
        b = _runs("footprint.x", [0.0] * 4, retained=11_100_000)
        found = abba.compare(a, b, allocation_a=_runs("footprint.x", [0.0] * 4), allocation_b=_runs("footprint.x", [0.0] * 4))
        self.assertEqual([f.metric for f in found], ["retained_bytes"])

    def test_a_row_the_allocation_pass_lacks_is_not_judged_on_allocation(self):
        nine_percent_up = _runs("x", [1.0] * 4, alloc=1_090_000)
        self.assertEqual(abba.compare(self.flat, nine_percent_up, allocation_a=[], allocation_b=[]), [])

    def test_without_an_allocation_pass_allocation_is_judged_on_the_default_pass_as_before(self):
        six_percent_up = _runs("x", [1.0] * 4, alloc=1_060_000)
        self.assertEqual(len(abba.compare(self.flat, six_percent_up)), 1)

    def test_every_thread_column_is_taken_from_the_allocation_pass(self):
        found = abba.compare(
            _all_threads_runs("x", 2_000, 100_000),
            _all_threads_runs("x", 2_000, 100_000),
            allocation_a=_all_threads_runs("x", 2_000, 100_000),
            allocation_b=_all_threads_runs("x", 2_000, 120_000),
        )
        self.assertEqual([f.metric for f in found], ["allocation_all_threads_p50_bytes"])


class AllocationPassCommandLineTest(unittest.TestCase):
    def setUp(self):
        self.stdout = capture_stdout(self)

    def _csvs(self, directory: str, prefix: str, p50: float, alloc: int) -> list[str]:
        paths = []
        for i in range(4):
            path = Path(directory) / f"{prefix}{i}.csv"
            path.write_text(
                "name,warmups,iterations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,allocation_p95_bytes,retained_bytes\n"
                f"x,0,0,0,0,{p50},{p50},0,{alloc},{alloc},\n"
            )
            paths.append(str(path))
        return paths

    def test_the_allocation_csvs_decide_allocation(self):
        with tempfile.TemporaryDirectory() as directory:
            a, b = self._csvs(directory, "a", 1.0, 1_000_000), self._csvs(directory, "b", 1.0, 1_090_000)
            alloc_a, alloc_b = self._csvs(directory, "aa", 1.0, 1_329_000), self._csvs(directory, "ab", 1.0, 1_329_000)
            self.assertEqual(abba.main_with_args(["--a", *a, "--b", *b]), 1)
            self.assertEqual(
                abba.main_with_args(["--a", *a, "--b", *b, "--allocation-a", *alloc_a, "--allocation-b", *alloc_b]), 0
            )

    def test_a_blocking_allocation_csv_pair_exits_one(self):
        with tempfile.TemporaryDirectory() as directory:
            a, b = self._csvs(directory, "a", 1.0, 1_000_000), self._csvs(directory, "b", 1.0, 1_000_000)
            alloc_a, alloc_b = self._csvs(directory, "aa", 1.0, 1_329_000), self._csvs(directory, "ab", 1.0, 1_409_000)
            status = abba.main_with_args(["--a", *a, "--b", *b, "--allocation-a", *alloc_a, "--allocation-b", *alloc_b])
            self.assertEqual(status, 1)
            self.assertIn("::error::x allocation_p50_bytes", self.stdout.getvalue())

    def test_an_allocation_pass_with_no_data_is_no_data_not_a_pass(self):
        with tempfile.TemporaryDirectory() as directory:
            a, b = self._csvs(directory, "a", 1.0, 1_000_000), self._csvs(directory, "b", 1.0, 1_000_000)
            missing = [str(Path(directory) / "missing.csv")]
            status = abba.main_with_args(["--a", *a, "--b", *b, "--allocation-a", *missing, "--allocation-b", *missing])
            self.assertEqual(status, 2)
            self.assertIn("::error::The allocation pass has no benchmark rows.", self.stdout.getvalue())

    def test_one_allocation_side_alone_is_a_usage_error(self):
        with tempfile.TemporaryDirectory() as directory:
            a, b = self._csvs(directory, "a", 1.0, 1_000_000), self._csvs(directory, "b", 1.0, 1_000_000)
            with self.assertRaises(SystemExit) as raised, capture_stderr_quietly():
                abba.main_with_args(["--a", *a, "--b", *b, "--allocation-a", *a])
            self.assertEqual(raised.exception.code, 2)


class RetainedThresholdTest(unittest.TestCase):
    def test_more_than_ten_percent_blocks(self):
        found = abba.compare(
            _runs("footprint.x", [0.0] * 4, retained=10_000_000), _runs("footprint.x", [0.0] * 4, retained=11_100_000)
        )
        self.assertEqual([f.metric for f in found], ["retained_bytes"])

    def test_exactly_ten_percent_does_not_block(self):
        found = abba.compare(
            _runs("footprint.x", [0.0] * 4, retained=10_000_000), _runs("footprint.x", [0.0] * 4, retained=11_000_000)
        )
        self.assertEqual(found, [])


class TimeDeltaOptionTest(unittest.TestCase):
    """Start-up rows are seconds long, so a 0.03 ms floor means nothing; the wrapper passes a larger one."""

    a = _runs("x", [1000.0, 1001.0, 1002.0, 1001.0])
    six_percent_slower = _runs("x", [1060.0, 1061.0, 1062.0, 1063.0])

    def test_default_floor_is_the_protocols_thirty_microseconds(self):
        self.assertEqual(len(abba.compare(self.a, self.six_percent_slower)), 1)

    def test_a_larger_floor_ignores_a_smaller_slowdown(self):
        self.assertEqual(abba.compare(self.a, self.six_percent_slower, time_delta_ms=100.0), [])

    def test_a_larger_floor_still_blocks_a_bigger_slowdown(self):
        slower = _runs("x", [1150.0, 1151.0, 1152.0, 1153.0])
        self.assertEqual(len(abba.compare(self.a, slower, time_delta_ms=100.0)), 1)

    def test_command_line_option_sets_the_floor(self):
        capture_stdout(self)
        with tempfile.TemporaryDirectory() as directory:
            paths = {}
            for side, base in (("a", 1000.0), ("b", 1060.0)):
                paths[side] = []
                for i in range(4):
                    path = Path(directory) / f"{side}{i}.csv"
                    path.write_text(
                        "name,warmups,iterations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,"
                        "allocation_p95_bytes,retained_bytes\n"
                        f"x,0,0,0,0,{base + i},{base + i},0,,,\n"
                    )
                    paths[side].append(str(path))
            args = ["--a", *paths["a"], "--b", *paths["b"]]
            self.assertEqual(abba.main_with_args(args), 1)
            self.assertEqual(abba.main_with_args([*args, "--time-delta-ms", "100"]), 0)


class ReportOnlyTest(unittest.TestCase):
    """Report-only runs show what would block as warnings and never fail the job (start-up is trend only)."""

    def _csvs(self, directory: str, side: str, base: float) -> list[str]:
        paths = []
        for i in range(4):
            path = Path(directory) / f"{side}{i}.csv"
            path.write_text(
                "name,warmups,iterations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,"
                "allocation_p95_bytes,retained_bytes\n"
                f"x,0,0,0,0,{base + i},{base + i},0,,,\n"
            )
            paths.append(str(path))
        return paths

    def _run(self, *args: str):
        import io
        from contextlib import redirect_stdout

        buffer = io.StringIO()
        with redirect_stdout(buffer):
            status = abba.main_with_args(list(args))
        return status, buffer.getvalue()

    def test_a_blocking_difference_is_a_warning_and_exit_zero(self):
        with tempfile.TemporaryDirectory() as directory:
            a, b = self._csvs(directory, "a", 1000.0), self._csvs(directory, "b", 1500.0)
            status, out = self._run("--a", *a, "--b", *b, "--time-delta-ms", "100", "--report-only")
            self.assertEqual(status, 0)
            self.assertIn("::warning::x p50_ms", out)
            self.assertNotIn("::error::", out)

    def test_without_the_flag_the_same_difference_still_blocks(self):
        with tempfile.TemporaryDirectory() as directory:
            a, b = self._csvs(directory, "a", 1000.0), self._csvs(directory, "b", 1500.0)
            status, out = self._run("--a", *a, "--b", *b, "--time-delta-ms", "100")
            self.assertEqual(status, 1)
            self.assertIn("::error::x p50_ms", out)

    def test_no_data_is_a_warning_and_exit_zero(self):
        with tempfile.TemporaryDirectory() as directory:
            a = self._csvs(directory, "a", 1000.0)
            status, out = self._run("--a", *a, "--b", str(Path(directory) / "missing.csv"), "--report-only")
            self.assertEqual(status, 0)
            self.assertIn("::warning::", out)
            self.assertNotIn("::error::", out)


class CommandLineTest(unittest.TestCase):
    def setUp(self):
        self.stdout = capture_stdout(self)

    def _csv(self, directory: str, name: str, p50: float) -> str:
        path = Path(directory) / name
        path.write_text(
            "name,warmups,iterations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,allocation_p95_bytes,retained_bytes\n"
            f"x,0,0,0,0,{p50},{p50},0,,,\n"
        )
        return str(path)

    def test_exit_codes(self):
        with tempfile.TemporaryDirectory() as directory:
            a = [self._csv(directory, f"a{i}.csv", 1.0 + i * 0.01) for i in range(4)]
            slower = [self._csv(directory, f"b{i}.csv", 1.5 + i * 0.01) for i in range(4)]
            same = [self._csv(directory, f"c{i}.csv", 1.0 + i * 0.01) for i in range(4)]
            self.assertEqual(abba.main_with_args(["--a", *a, "--b", *slower]), 1)
            self.assertIn("::error::x ", self.stdout.getvalue())
            self.assertEqual(abba.main_with_args(["--a", *a, "--b", *same]), 0)
            self.assertEqual(abba.main_with_args(["--a", *a, "--b", str(Path(directory) / "missing.csv")]), 2)
            self.assertIn("::error::A side of the comparison has no benchmark rows.", self.stdout.getvalue())


if __name__ == "__main__":
    unittest.main()
