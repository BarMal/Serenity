#!/usr/bin/env python3
"""Unit tests for study_perf_gate.py:

    python3 -m unittest scripts.test_study_perf_gate -v
"""

from __future__ import annotations

import importlib.util
import sys
import unittest
from pathlib import Path

_SCRIPTS = Path(__file__).resolve().parent


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, _SCRIPTS / f"{name}.py")
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


check_perf_regression = _load("check_perf_regression")
_load("combine_perf_runs")
_load("compare_perf_runs")
study_perf_gate = _load("study_perf_gate")


def _run(**p50s: float) -> dict:
    return {name: check_perf_regression.Row(name, p50, p50) for name, p50 in p50s.items()}


class StudyTests(unittest.TestCase):
    def test_the_fastest_run_rule_is_scored_beside_the_others(self) -> None:
        plain = [_run(op=10.0)] * 8
        result = study_perf_gate.study(plain, None, pairs=3, samples=20, thresholds=[1.5], inject=2.0)
        self.assertIn("fastest-1.5", result)
        self.assertEqual(result["fastest-1.5"][0], 1.0)

    def test_a_steady_benchmark_is_never_flagged_without_an_injected_slowdown(self) -> None:
        plain = [_run(op=10.0)] * 8
        result = study_perf_gate.study(plain, None, pairs=3, samples=20, thresholds=[1.5], inject=1.0)
        self.assertEqual(result["fastest-1.5"], (0.0, 0.0))
        self.assertEqual(result["paired-1.5"], (0.0, 0.0))

    def test_confirming_forgives_a_flag_that_fresh_pairs_do_not_repeat(self) -> None:
        # four runs a side-of-three would need are not available, so confirm needs 4 * pairs runs
        plain = [_run(op=10.0)] * 8
        with self.assertRaises(ValueError):
            study_perf_gate.study(plain, None, pairs=3, samples=5, thresholds=[1.5], inject=1.0, confirm=True)

    def test_confirming_still_fails_a_slowdown_that_is_really_there(self) -> None:
        plain = [_run(op=10.0)] * 12
        result = study_perf_gate.study(plain, None, pairs=3, samples=20, thresholds=[1.5], inject=2.0, confirm=True)
        self.assertEqual(result["fastest-1.5"][0], 1.0)

    def test_confirming_forgives_a_row_that_is_only_slow_on_some_runs(self) -> None:
        # every second run is 3x slower: a trial flags often, but the fresh pairs rarely repeat it
        plain = [_run(op=10.0 if i % 2 == 0 else 30.0) for i in range(12)]
        first = study_perf_gate.study(plain, None, pairs=3, samples=300, thresholds=[1.5], inject=1.0)
        confirmed = study_perf_gate.study(plain, None, pairs=3, samples=300, thresholds=[1.5], inject=1.0, confirm=True)
        self.assertLessEqual(confirmed["fastest-1.5"][0], first["fastest-1.5"][0])



def _csv(path: Path, **p50s: float) -> None:
    rows = "\n".join(f"{name},0,0,1,{p50},{p50},{p50},{p50},,,,," for name, p50 in p50s.items())
    path.write_text(
        "Serenity performance benchmarks\n"
        "name,iterations,warmup_invocations,batch,min_ms,p50_ms,p95_ms,max_ms,allocation_p50_bytes,"
        "allocation_p95_bytes,retained_bytes,allocation_all_threads_p50_bytes,allocation_all_threads_p95_bytes\n"
        f"{rows}\n"
    )


def _train(root: Path, label: str, base: dict[str, float], head: dict[str, float]) -> Path:
    directory = root / label
    directory.mkdir()
    for n in (1, 2, 3):
        _csv(directory / f"base-{n}.csv", **base)
        _csv(directory / f"head-{n}.csv", **head)
    return directory


class TrainStudyTests(unittest.TestCase):
    """Each CI train is judged on its own runner's base and head runs (#2575): runners differ by about 2x, so runs
    from different trains are never compared."""

    def setUp(self) -> None:
        import tempfile

        self.root = Path(tempfile.mkdtemp())
        self.addCleanup(__import__("shutil").rmtree, self.root, True)

    def test_a_train_is_its_own_three_base_and_three_head_runs_and_not_its_confirmation(self) -> None:
        train = _train(self.root, "t", {"a": 1.0}, {"a": 1.0})
        _csv(train / "confirm-head-1.csv", a=9.0)
        base, head = study_perf_gate.load_train(str(train))
        self.assertEqual((3, 3), (len(base), len(head)))
        self.assertTrue(all(run["a"].p50_ms == 1.0 for run in head))

    def test_each_rule_is_scored_on_the_trains_as_recorded(self) -> None:
        trains = [
            study_perf_gate.load_train(str(_train(self.root, "quiet", {"a": 1.0, "b": 2.0}, {"a": 1.0, "b": 2.0}))),
            study_perf_gate.load_train(str(_train(self.root, "slow", {"a": 1.0, "b": 2.0}, {"a": 1.4, "b": 2.0}))),
        ]
        result = study_perf_gate.train_study(trains, thresholds=[1.3, 1.5], inject=1.0, excluded=[])
        self.assertEqual((0.5, 0.5), result["fastest-1.3"])
        self.assertEqual((0.0, 0.0), result["fastest-1.5"])

    def test_excluded_rows_never_count(self) -> None:
        trains = [study_perf_gate.load_train(str(_train(self.root, "t", {"a": 1.0, "x.y": 1.0}, {"a": 1.0, "x.y": 3.0})))]
        result = study_perf_gate.train_study(trains, thresholds=[1.5], inject=1.0, excluded=["x"])
        self.assertEqual((0.0, 0.0), result["fastest-1.5"])

    def test_an_injected_slowdown_is_applied_to_the_head_runs(self) -> None:
        trains = [study_perf_gate.load_train(str(_train(self.root, "t", {"a": 1.0, "b": 2.0}, {"a": 1.0, "b": 2.0})))]
        result = study_perf_gate.train_study(trains, thresholds=[1.5], inject=2.0, excluded=[])
        self.assertEqual((1.0, 2.0), result["fastest-1.5"])

    def test_the_ratio_quantiles_are_over_gated_rows_above_the_delta_floor(self) -> None:
        base = {f"r{i}": 1.0 for i in range(10)} | {"tiny": 0.01, "x.y": 1.0}
        head = {f"r{i}": 1.0 + i / 100 for i in range(10)} | {"tiny": 0.05, "x.y": 5.0}
        trains = [study_perf_gate.load_train(str(_train(self.root, "t", base, head)))]
        quantiles = study_perf_gate.ratio_quantiles(trains, excluded=["x"])
        self.assertEqual(10, quantiles["n"])
        self.assertAlmostEqual(1.09, quantiles["max"])
        self.assertAlmostEqual(1.05, quantiles["p50"])

    def test_the_command_line_takes_train_directories_instead_of_plain_runs(self) -> None:
        import contextlib
        import io

        dirs = [str(_train(self.root, f"t{n}", {"a": 1.0}, {"a": 1.0})) for n in range(2)]
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            status = study_perf_gate.main_with_args(["--trains", *dirs, "--exclude-file", "/dev/null"])
        self.assertEqual(0, status, out.getvalue())
        self.assertIn("2 trains", out.getvalue())
        self.assertIn("fastest-1.5", out.getvalue())

if __name__ == "__main__":
    unittest.main()
