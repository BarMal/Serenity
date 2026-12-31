#!/usr/bin/env python3
"""Unit tests for compare_perf_runs.py:

    python3 -m unittest scripts.test_compare_perf_runs -v

The injected-slowdown cases are the red tests of issue #1731: the head is the base with every p50 doubled, which is what
`-Dserenity.bench.slowdown=2` does to a real run, and the earlier rule (the head's fastest p50 against the base's slowest,
`combine_perf_runs.py` then `check_perf_regression.py`) is shown passing it.
"""

from __future__ import annotations

import contextlib
import importlib.util
import io
import os
import sys
import tempfile
import unittest
from pathlib import Path

_SCRIPTS = Path(__file__).resolve().parent
sys.path.insert(0, str(_SCRIPTS))
from captured_stdout import capture_stdout  # noqa: E402


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, _SCRIPTS / f"{name}.py")
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


check_perf_regression = _load("check_perf_regression")
combine_perf_runs = _load("combine_perf_runs")
compare_perf_runs = _load("compare_perf_runs")


class PairedGateTests(unittest.TestCase):
    def setUp(self) -> None:
        self._tmpdir = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmpdir.cleanup)
        self.stdout = capture_stdout(self)

    def _write(self, name: str, p50: float, retained: int | None = None) -> str:
        path = os.path.join(self._tmpdir.name, name)
        with open(path, "w") as handle:
            handle.write("Serenity performance benchmarks\n")
            handle.write("name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,allocation_p95_bytes,retained_bytes\n")
            handle.write(f"op,1,1,1,0,{p50},{p50 * 1.2},0,,,{'' if retained is None else retained}\n")
        return path

    def _runs(self, prefix: str, p50s: list[float]) -> list[str]:
        return [self._write(f"{prefix}-{i}.csv", p50) for i, p50 in enumerate(p50s, 1)]

    def _new_gate(self, base: list[float], head: list[float], *extra: str) -> int:
        return compare_perf_runs.main_with_args(
            ["--base", *self._runs("base", base), "--head", *self._runs("head", head), *extra]
        )

    def _old_gate(self, base: list[float], head: list[float]) -> int:
        """The rule this replaces: head's fastest against base's slowest, 2.0x, over the first two runs of each side."""
        base_csv, head_csv = os.path.join(self._tmpdir.name, "base.csv"), os.path.join(self._tmpdir.name, "head.csv")
        combine_perf_runs.main_with_args(["--pick", "slowest", base_csv, *self._runs("ob", base[:2])])
        combine_perf_runs.main_with_args([head_csv, *self._runs("oh", head[:2])])
        return check_perf_regression.main_with_args([base_csv, head_csv, "--threshold", "2.0"])

    def test_injected_2x_slowdown_inside_a_swinging_base_is_caught(self) -> None:
        base = [5.0, 30.0, 6.0]  # one commit's p50 swinging 5 to 30 ms between runs (#1731)
        head = [p * 2 for p in base]
        self.assertEqual(self._old_gate(base, head), 0, "the earlier rule lets a real 2x slowdown through")
        self.assertEqual(self._new_gate(base, head), 1)

    def test_injected_2x_slowdown_on_a_steady_benchmark_is_caught(self) -> None:
        self.assertEqual(self._new_gate([10.0, 10.2, 9.9], [20.0, 20.5, 19.8]), 1)

    def test_a_slow_spell_on_one_base_run_is_not_a_regression(self) -> None:
        self.assertEqual(self._new_gate([5.0, 5.1, 30.0], [5.0, 5.1, 5.0]), 0)

    def test_a_slow_spell_on_one_head_run_is_not_a_regression(self) -> None:
        self.assertEqual(self._new_gate([5.0, 5.1, 5.0], [5.0, 30.0, 5.1]), 0)

    def test_unchanged_code_passes(self) -> None:
        self.assertEqual(self._new_gate([5.0, 5.4, 4.8], [5.2, 4.9, 5.3]), 0)

    def test_a_modest_slowdown_below_the_threshold_passes(self) -> None:
        self.assertEqual(self._new_gate([10.0, 10.0, 10.0], [12.0, 12.0, 12.0]), 0)

    def test_a_ratio_past_the_threshold_with_a_tiny_delta_passes(self) -> None:
        self.assertEqual(self._new_gate([0.010, 0.010, 0.010], [0.025, 0.025, 0.025]), 0)

    def test_a_single_pair_is_not_enough_to_compare(self) -> None:
        self.assertEqual(self._new_gate([10.0], [30.0]), 1)

    def test_a_crashed_run_keeps_the_remaining_pairs_aligned(self) -> None:
        base = self._runs("base", [10.0, 10.0, 10.0])
        head = self._runs("head", [10.0, 10.0, 10.0])
        open(head[1], "w").close()
        self.assertEqual(compare_perf_runs.main_with_args(["--base", *base, "--head", *head]), 0)

    def test_mismatched_run_counts_fail_loudly(self) -> None:
        self.assertEqual(
            compare_perf_runs.main_with_args(["--base", *self._runs("b", [1.0, 1.0]), "--head", *self._runs("h", [1.0])]), 1
        )

    def test_retained_heap_growth_still_fails(self) -> None:
        mib = 1024 * 1024
        base = [self._write(f"mb{i}.csv", 1.0, retained=10 * mib) for i in range(3)]
        head = [self._write(f"mh{i}.csv", 1.0, retained=20 * mib) for i in range(3)]
        self.assertEqual(compare_perf_runs.main_with_args(["--base", *base, "--head", *head]), 1)

    # The verdict compares each side's fastest p50 (issue #2443): a benchmark's slow runs are a JIT or runner state that
    # one side can land in and the other not, and the fastest run is the one least affected by it.

    def test_the_default_threshold_is_one_point_three(self) -> None:
        # The owner's call on #2928's study: the false-flag rate held at 1.3x, and it caught about twice the injected
        # slowdowns that 1.5x did.
        self.assertEqual(compare_perf_runs.DEFAULT_THRESHOLD, 1.3)

    def test_a_slowdown_between_one_point_three_and_one_and_a_half_is_now_caught(self) -> None:
        self.assertEqual(self._new_gate([10.0, 10.0, 10.0], [14.0, 14.0, 14.0]), 1)

    def test_a_slowdown_past_one_and_a_half_on_every_run_is_caught(self) -> None:
        self.assertEqual(self._new_gate([10.0, 10.0, 10.0], [16.0, 16.0, 16.0]), 1)

    def test_a_slowdown_that_a_slow_head_run_would_have_hidden_from_a_median_is_caught(self) -> None:
        self.assertEqual(self._new_gate([5.0, 5.0, 5.0], [8.0, 8.0, 30.0]), 1)

    def test_the_fastest_head_run_decides_so_one_lucky_run_clears_the_head(self) -> None:
        self.assertEqual(self._new_gate([10.0, 10.0, 10.0], [20.0, 20.0, 9.0]), 0)

    def test_the_delta_floor_is_taken_between_the_fastest_runs(self) -> None:
        self.assertEqual(self._new_gate([0.10, 0.10, 0.10], [0.16, 0.16, 0.16]), 1)
        self.assertEqual(self._new_gate([0.10, 0.10, 0.10], [0.14, 0.14, 0.14]), 0)

    def test_the_verdict_reports_the_fastest_runs_and_their_ratio(self) -> None:
        verdicts = compare_perf_runs.judge(
            [{"op": check_perf_regression.Row("op", p, p)} for p in (6.0, 5.0, 30.0)],
            [{"op": check_perf_regression.Row("op", p, p)} for p in (12.0, 11.0, 40.0)],
        )
        self.assertEqual((verdicts[0].base_ms, verdicts[0].head_ms), (5.0, 11.0))
        self.assertAlmostEqual(verdicts[0].ratio, 2.2)


class MedianRowsTests(unittest.TestCase):
    def test_takes_the_median_of_the_all_threads_allocation_columns_across_runs(self) -> None:
        def run(p50_bytes: int | None, p95_bytes: int | None) -> dict:
            return {"x": compare_perf_runs.Row("x", 1.0, 1.5, 10, 11, None, p50_bytes, p95_bytes)}

        medians = compare_perf_runs.median_rows([run(100, 150), run(300, 350), run(200, 250)])["x"]
        self.assertEqual((medians.allocation_all_threads_p50_bytes, medians.allocation_all_threads_p95_bytes), (200, 250))
        self.assertEqual((medians.allocation_p50_bytes, medians.allocation_p95_bytes), (10, 11))

    def test_leaves_them_empty_when_no_run_measured_them(self) -> None:
        run = {"x": compare_perf_runs.Row("x", 1.0, 1.5, 10, 11)}
        medians = compare_perf_runs.median_rows([run, run])["x"]
        self.assertEqual((medians.allocation_all_threads_p50_bytes, medians.allocation_all_threads_p95_bytes), (None, None))


class ConfirmBeforeFailingTests(unittest.TestCase):
    """The CI path: a first pass of three pairs that only flags, then fresh pairs of just the flagged benchmarks."""

    def setUp(self) -> None:
        self._tmpdir = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmpdir.cleanup)
        self.stdout = capture_stdout(self)
        self.flagged =os.path.join(self._tmpdir.name, "flagged.txt")

    def _run(self, prefix: str, side: str, p50s: dict[str, float]) -> str:
        path = os.path.join(self._tmpdir.name, f"{prefix}-{side}.csv")
        with open(path, "w") as handle:
            handle.write("Serenity performance benchmarks\n")
            handle.write("name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,allocation_p95_bytes,retained_bytes\n")
            for name, p50 in p50s.items():
                handle.write(f"{name},1,1,1,0,{p50},{p50 * 1.2},0,,,\n")
        return path

    def _runs(self, prefix: str, side: str, series: list[dict[str, float]]) -> list[str]:
        return [self._run(f"{prefix}{i}", side, p50s) for i, p50s in enumerate(series, 1)]

    def _first_pass(self, base: list[dict[str, float]], head: list[dict[str, float]]) -> int:
        return compare_perf_runs.main_with_args(
            [
                "--base", *self._runs("first", "base", base),
                "--head", *self._runs("first", "head", head),
                "--write-flagged", self.flagged,
            ]
        )

    def _confirm(self, base: list[dict[str, float]], head: list[dict[str, float]]) -> int:
        return compare_perf_runs.main_with_args(
            [
                "--base", *self._runs("again", "base", base),
                "--head", *self._runs("again", "head", head),
                "--only", self.flagged,
            ]
        )

    @staticmethod
    def _series(values: list[float], name: str = "op", steady: float = 4.0) -> list[dict[str, float]]:
        return [{name: value, "steady": steady} for value in values]

    def _flagged_names(self) -> list[str]:
        with open(self.flagged) as handle:
            return handle.read().split()

    def test_an_injected_2x_slowdown_is_flagged_and_then_confirmed(self) -> None:
        base = self._series([5.0, 30.0, 6.0])
        head = self._series([10.0, 60.0, 12.0])
        self.assertEqual(self._first_pass(base, head), 2)
        self.assertEqual(self._flagged_names(), ["op"])
        # fresh pairs on the same runner: the slowdown is still there
        self.assertEqual(self._confirm(self._series([5.5, 5.0, 5.2]), self._series([11.0, 10.2, 10.5])), 1)

    def test_a_one_off_spike_is_flagged_and_then_forgiven(self) -> None:
        base = self._series([5.0, 5.0, 5.0])
        head = self._series([10.0, 10.0, 10.0])  # a slow spell over every head run: past 1.5x on the fastest
        self.assertEqual(self._first_pass(base, head), 2)
        self.assertEqual(self._confirm(self._series([5.0, 5.1, 5.0]), self._series([5.1, 5.0, 5.2])), 0)

    def test_nothing_flagged_passes_without_a_confirmation(self) -> None:
        self.assertEqual(self._first_pass(self._series([5.0, 5.1, 5.0]), self._series([5.1, 5.0, 5.2])), 0)
        self.assertFalse(os.path.exists(self.flagged))

    def test_only_the_flagged_benchmarks_are_judged_on_the_confirmation_runs(self) -> None:
        self.assertEqual(self._first_pass(self._series([5.0] * 3), self._series([10.0] * 3)), 2)
        # `steady` is slower on every confirmation pair, but it was not flagged, so it is not this pass's business
        again_base = [{"op": 5.0, "steady": 4.0}] * 3
        again_head = [{"op": 5.0, "steady": 40.0}] * 3
        self.assertEqual(self._confirm(again_base, again_head), 0)

    def test_the_confirmation_does_not_count_the_first_pass_again(self) -> None:
        # three bad pairs first, three good pairs after: judged on the new pairs alone, so it is forgiven
        self.assertEqual(self._first_pass(self._series([5.0] * 3), self._series([10.0] * 3)), 2)
        self.assertEqual(self._confirm(self._series([5.0] * 3), self._series([5.0] * 3)), 0)

    def test_a_flagged_benchmark_missing_from_the_confirmation_runs_fails(self) -> None:
        self.assertEqual(self._first_pass(self._series([5.0] * 3), self._series([10.0] * 3)), 2)
        self.assertEqual(self._confirm([{"steady": 4.0}] * 3, [{"steady": 4.0}] * 3), 1)

    def test_a_retained_heap_regression_fails_the_first_pass_outright(self) -> None:
        mib = 1024 * 1024

        def with_heap(prefix: str, side: str, retained: int) -> list[str]:
            paths = []
            for i in range(3):
                path = os.path.join(self._tmpdir.name, f"{prefix}{i}-{side}.csv")
                with open(path, "w") as handle:
                    handle.write("name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,allocation_p95_bytes,retained_bytes\n")
                    handle.write(f"footprint.doc,0,0,0,0,0.5,0.5,0,,,{retained}\n")
                paths.append(path)
            return paths

        code = compare_perf_runs.main_with_args(
            ["--base", *with_heap("h", "base", 10 * mib), "--head", *with_heap("h", "head", 20 * mib), "--write-flagged", self.flagged]
        )
        self.assertEqual(code, 1)


class ExcludedRowTests(unittest.TestCase):
    """Rows listed in the exclusion file are measured and printed but neither fail the gate nor reach confirmation."""

    def setUp(self) -> None:
        self._tmpdir = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmpdir.cleanup)
        self.flagged = os.path.join(self._tmpdir.name, "flagged.txt")

    def _file(self, name: str, text: str) -> str:
        path = os.path.join(self._tmpdir.name, name)
        with open(path, "w") as handle:
            handle.write(text)
        return path

    def _runs(self, side: str, p50s: dict[str, float], count: int = 3) -> list[str]:
        body = "".join(f"{name},1,1,1,0,{p50},{p50 * 1.2},0,,,\n" for name, p50 in p50s.items())
        header = "Serenity performance benchmarks\nname,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,allocation_p95_bytes,retained_bytes\n"
        return [self._file(f"{side}-{i}.csv", header + body) for i in range(count)]

    def _gate(self, base: dict[str, float], head: dict[str, float], excluded: str, *extra: str) -> tuple[int, str]:
        excluded_path = self._file("excluded.txt", excluded)
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            code = compare_perf_runs.main_with_args(
                [
                    "--base", *self._runs("base", base), "--head", *self._runs("head", head),
                    "--exclude-file", excluded_path, "--write-flagged", self.flagged, *extra,
                ]
            )
        return code, out.getvalue()

    def test_an_excluded_row_that_doubles_does_not_fail_or_get_flagged(self) -> None:
        code, _ = self._gate({"noisy": 5.0}, {"noisy": 10.0}, "noisy\n")
        self.assertEqual(code, 0)
        self.assertFalse(os.path.exists(self.flagged))

    def test_the_same_row_unlisted_is_still_flagged(self) -> None:
        code, _ = self._gate({"noisy": 5.0}, {"noisy": 10.0}, "# nothing excluded\n")
        self.assertEqual(code, 2)

    def test_an_excluded_row_is_still_printed_and_marked(self) -> None:
        _, out = self._gate({"noisy": 5.0}, {"noisy": 10.0}, "noisy\n")
        line = next(l for l in out.splitlines() if l.startswith("noisy"))
        self.assertIn("excluded from the gate (nightly ABBA)", line)

    def test_an_excluded_regression_is_reported_without_an_error_annotation(self) -> None:
        _, out = self._gate({"noisy": 5.0}, {"noisy": 10.0}, "noisy\n")
        self.assertNotIn("::error::", out)
        self.assertNotIn("::warning::", out)

    def test_a_listed_name_excludes_its_dotted_variants_only(self) -> None:
        names = {"typing_frame": 5.0, "typing_frame.variant": 5.0, "typing_frame_other": 5.0}
        code, _ = self._gate(names, {n: 10.0 for n in names}, "typing_frame\n")
        self.assertEqual(code, 2)
        with open(self.flagged) as handle:
            self.assertEqual(handle.read().split(), ["typing_frame_other"])

    def test_other_rows_still_gate_beside_an_excluded_one(self) -> None:
        code, _ = self._gate({"noisy": 5.0, "steady": 5.0}, {"noisy": 10.0, "steady": 10.0}, "noisy\n")
        self.assertEqual(code, 2)
        with open(self.flagged) as handle:
            self.assertEqual(handle.read().split(), ["steady"])

    def test_comments_and_blank_lines_in_the_file_are_ignored(self) -> None:
        code, _ = self._gate({"noisy": 5.0}, {"noisy": 10.0}, "# why: 77 flags, 0 confirmed\n\nnoisy  # trailing\n")
        self.assertEqual(code, 0)

    def test_a_run_with_only_excluded_rows_is_still_compared(self) -> None:
        code, out = self._gate({"noisy": 5.0}, {"noisy": 5.0}, "noisy\n")
        self.assertEqual(code, 0)
        self.assertNotIn("nothing was compared", out)

    def test_the_checked_in_list_names_the_never_confirmed_rows(self) -> None:
        listed = compare_perf_runs.load_excluded(str(_SCRIPTS / "perf-gate-excluded-rows.txt"))
        for row in (
            "rope.large_json.cursor_offset",
            "render.markdown.live_preview",
            "laptop.input.state_manager.go_to_line_3000_paragraphs",
            "laptop.input.state_manager.typing_random_letters",
            "laptop.input.state_manager.typing_long_paragraph",
            "laptop.render.typing_frame_2x",
        ):
            self.assertTrue(compare_perf_runs.is_excluded(row, listed), row)
        self.assertTrue(compare_perf_runs.is_excluded("laptop.render.typing_frame_2x.ligature_font", listed))
        self.assertFalse(compare_perf_runs.is_excluded("render.markdown.inline_lens", listed))

    def test_the_skia_rows_are_off_the_gate(self) -> None:
        listed = compare_perf_runs.load_excluded(str(_SCRIPTS / "perf-gate-excluded-rows.txt"))
        for row in (
            "skia.compare.skia_raster.system_monospace.typing_frame_2x",
            "skia.compare.java2d.bundled_ligature_font.scroll_frame_2x",
        ):
            self.assertTrue(compare_perf_runs.is_excluded(row, listed), row)
        self.assertFalse(compare_perf_runs.is_excluded("skiable.row", listed))

    def test_the_default_exclusion_file_is_the_checked_in_one(self) -> None:
        self.assertEqual(compare_perf_runs.DEFAULT_EXCLUDE_FILE, str(_SCRIPTS / "perf-gate-excluded-rows.txt"))



class AllocationGateTests(unittest.TestCase):
    """Rows in `--allocation-gated-file` fail the build on an all-threads allocation rise past 1.5x and 1 MiB (#3235);
    every other row's allocation is still only reported."""

    _HEADER = (
        "Serenity performance benchmarks\n"
        "name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,"
        "allocation_p95_bytes,retained_bytes,allocation_all_threads_p50_bytes,allocation_all_threads_p95_bytes\n"
    )

    def setUp(self) -> None:
        self._tmpdir = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmpdir.cleanup)

    def _file(self, name: str, text: str) -> str:
        path = os.path.join(self._tmpdir.name, name)
        with open(path, "w") as handle:
            handle.write(text)
        return path

    def _runs(self, side: str, allocations: dict[str, int]) -> list[str]:
        body = "".join(f"{name},1,1,1,0,5.0,6.0,0,1000,1000,,{bytes_},{bytes_}\n" for name, bytes_ in allocations.items())
        return [self._file(f"{side}-{i}.csv", self._HEADER + body) for i in range(3)]

    def _gate(self, base: dict[str, int], head: dict[str, int], gated: str) -> tuple[int, str]:
        excluded = self._file("excluded.txt", "# none\n")
        gated_path = self._file("gated.txt", gated)
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            code = compare_perf_runs.main_with_args(
                [
                    "--base", *self._runs("base", base), "--head", *self._runs("head", head),
                    "--exclude-file", excluded, "--allocation-gated-file", gated_path,
                ]
            )
        return code, out.getvalue()

    def test_a_gated_row_allocating_twice_as_much_fails(self) -> None:
        code, out = self._gate({"novel.open.first_frame": 11_000_000}, {"novel.open.first_frame": 93_000_000}, "novel.open\n")
        self.assertEqual(code, 1)
        self.assertIn("::error::novel.open.first_frame", out)

    def test_a_gated_row_under_the_ratio_passes(self) -> None:
        code, _ = self._gate({"novel.open.first_frame": 10_000_000}, {"novel.open.first_frame": 14_000_000}, "novel.open\n")
        self.assertEqual(code, 0)

    def test_a_gated_row_over_the_ratio_by_less_than_a_mebibyte_passes(self) -> None:
        code, _ = self._gate({"novel.typing.mid_chapter": 400_000}, {"novel.typing.mid_chapter": 900_000}, "novel.typing\n")
        self.assertEqual(code, 0)

    def test_an_ungated_row_is_still_only_reported(self) -> None:
        code, out = self._gate({"other.row": 1_000_000}, {"other.row": 3_000_000}, "novel.open\n")
        self.assertEqual(code, 0)
        self.assertIn("::warning::other.row", out)
        self.assertNotIn("::error::", out)

    def test_a_gated_row_is_reported_once(self) -> None:
        _, out = self._gate({"novel.open.first_frame": 11_000_000}, {"novel.open.first_frame": 93_000_000}, "novel.open\n")
        self.assertEqual(out.count("novel.open.first_frame: allocation"), 1)

    def test_the_checked_in_list_gates_the_novel_rows(self) -> None:
        listed = compare_perf_runs.load_excluded(str(_SCRIPTS / "perf-allocation-gated-rows.txt"))
        for row in (
            "novel.open.first_frame",
            "novel.open.squiggles_settled",
            "novel.typing.mid_chapter",
            "novel.typing_frame_2x.mid_chapter_page.skia_raster",
        ):
            self.assertTrue(compare_perf_runs.is_excluded(row, listed), row)
        self.assertFalse(compare_perf_runs.is_excluded("novel.page_down", listed))

    def test_no_row_is_both_gated_and_excluded(self) -> None:
        gated = compare_perf_runs.load_excluded(str(_SCRIPTS / "perf-allocation-gated-rows.txt"))
        excluded = compare_perf_runs.load_excluded(str(_SCRIPTS / "perf-gate-excluded-rows.txt"))
        for entry in gated:
            self.assertFalse(compare_perf_runs.is_excluded(entry, excluded), entry)

    def test_the_default_allocation_gate_file_is_the_checked_in_one(self) -> None:
        self.assertEqual(
            compare_perf_runs.DEFAULT_ALLOCATION_GATED_FILE, str(_SCRIPTS / "perf-allocation-gated-rows.txt")
        )


class OneSidedRowTests(unittest.TestCase):
    """A row only one side measured has nothing to be compared with. It never blocks, but the gate names it: a row dropped
    or renamed because it had grown slow would otherwise leave no trace (#3362)."""

    def setUp(self) -> None:
        self._tmpdir = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmpdir.cleanup)
        self.stdout = capture_stdout(self)
        self._summary = os.path.join(self._tmpdir.name, "summary.md")

    def _runs(self, side: str, rows: dict[str, float]) -> list[str]:
        paths = []
        for run in (1, 2, 3):
            path = os.path.join(self._tmpdir.name, f"{side}-{run}.csv")
            with open(path, "w") as handle:
                handle.write("name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,allocation_p95_bytes,retained_bytes\n")
                handle.writelines(f"{name},1,1,1,0,{p50},{p50},0,,,\n" for name, p50 in rows.items())
            paths.append(path)
        return paths

    def _gate(self, base: dict[str, float], head: dict[str, float], *extra: str) -> tuple[int, str]:
        code = compare_perf_runs.main_with_args(
            ["--base", *self._runs("base", base), "--head", *self._runs("head", head), "--summary", self._summary, *extra]
        )
        return code, self.stdout.getvalue()

    def _summary_text(self) -> str:
        return Path(self._summary).read_text() if os.path.exists(self._summary) else ""

    def test_a_row_only_the_head_has_is_named_as_new(self) -> None:
        code, out = self._gate({"kept": 1.0}, {"kept": 1.0, "added": 2.0})
        self.assertEqual(code, 0)
        self.assertRegex(out, r"(?m)^added +\(new\) +2\.00000")
        self.assertRegex(out, r"::notice::1 benchmark\(s\) only on the head, not judged: added\b")
        self.assertIn("added", self._summary_text())

    def test_a_row_only_the_base_has_is_named_as_gone(self) -> None:
        code, out = self._gate({"kept": 1.0, "dropped": 2.0}, {"kept": 1.0})
        self.assertEqual(code, 0)
        self.assertRegex(out, r"(?m)^dropped +2\.00000 +\(gone\)")
        self.assertRegex(out, r"::notice::1 benchmark\(s\) only on the base, not judged: dropped\b")
        self.assertIn("dropped", self._summary_text())

    def test_a_renamed_row_shows_as_both(self) -> None:
        _, out = self._gate({"kept": 1.0, "old": 1.0}, {"kept": 1.0, "renamed": 3.0})
        self.assertIn("only on the head, not judged: renamed", out)
        self.assertIn("only on the base, not judged: old", out)

    def test_rows_on_both_sides_are_not_named(self) -> None:
        _, out = self._gate({"kept": 1.0}, {"kept": 1.0})
        self.assertNotIn("not judged", out)
        self.assertEqual(self._summary_text(), "")

    def test_a_confirmation_of_flagged_rows_does_not_name_them_again(self) -> None:
        flagged = os.path.join(self._tmpdir.name, "flagged.txt")
        Path(flagged).write_text("kept\n")
        _, out = self._gate({"kept": 1.0}, {"kept": 1.0, "added": 2.0}, "--only", flagged)
        self.assertNotIn("added", out)

    def test_a_regression_beside_a_new_row_still_fails(self) -> None:
        code, _ = self._gate({"kept": 1.0}, {"kept": 2.0, "added": 2.0})
        self.assertEqual(code, 1)


if __name__ == "__main__":
    unittest.main()
