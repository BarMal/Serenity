#!/usr/bin/env python3
"""Applies the ABBA protocol's blocking thresholds to the eight CSVs `bench/abba.sh` collects (docs/performance-benchmarks.md,
"ABBA protocol"). A is the baseline build and B the candidate; the runs ran A B B A A B B A, so each side has four.

A benchmark blocks when B is worse than A by all of:

* time: the p50 ranges over each side's four runs do not overlap (B's fastest run is slower than A's slowest), B's median
  p50 is at least 5% slower, and at least 0.03 ms slower;
* allocation: B's median `allocation_p50_bytes` (`allocation_all_threads_p50_bytes` for a row that reports it on both
  sides) is at least 5% and at least 8 KiB above A's, over the runs of one batch size. With `--allocation-a`/
  `--allocation-b` that comparison reads the CSVs of a second pass run without escape analysis, and the time and
  footprint comparisons read the first pass;
* footprint: B's median `retained_bytes` is more than 10% above A's.

Usage:
    abba_compare.py --a a1.csv a2.csv a3.csv a4.csv --b b1.csv b2.csv b3.csv b4.csv [--time-delta-ms 0.03] [--report-only]
                    [--allocation-a ...4 csvs --allocation-b ...4 csvs]

Exit codes: 0 nothing blocks, 1 at least one benchmark blocks, 2 a side has no runs or the CSVs share no benchmark.
With --report-only the same findings are warnings and the exit code is always 0.
"""

from __future__ import annotations

import argparse
import statistics
import sys
from dataclasses import dataclass

from check_perf_regression import Row, parse_csv

TIME_RATIO = 1.05
TIME_DELTA_MS = 0.03
ALLOCATION_RATIO = 1.05
ALLOCATION_DELTA_BYTES = 8 * 1024
RETAINED_RATIO = 1.10


@dataclass(frozen=True)
class Finding:
    name: str
    metric: str
    detail: str


def _values(runs: list[dict[str, Row]], name: str, field: str) -> list[float]:
    found = [getattr(run[name], field) for run in runs if name in run]
    return [float(v) for v in found if v is not None]


def time_finding(
    name: str, a: list[dict[str, Row]], b: list[dict[str, Row]], time_delta_ms: float = TIME_DELTA_MS
) -> Finding | None:
    a_p50, b_p50 = _values(a, name, "p50_ms"), _values(b, name, "p50_ms")
    if not a_p50 or not b_p50 or max(a_p50) <= 0.0:
        return None
    a_median, b_median = statistics.median(a_p50), statistics.median(b_p50)
    if min(b_p50) > max(a_p50) and b_median >= a_median * TIME_RATIO and b_median - a_median >= time_delta_ms:
        return Finding(
            name,
            "p50_ms",
            f"A {min(a_p50):.4f}-{max(a_p50):.4f} (median {a_median:.4f}), "
            f"B {min(b_p50):.4f}-{max(b_p50):.4f} (median {b_median:.4f}) ms",
        )
    return None


def _has_all_threads(runs: list[dict[str, Row]], name: str) -> bool:
    return bool(_values(runs, name, "allocation_all_threads_p50_bytes"))


def rows_missing_all_threads(a: list[dict[str, Row]], b: list[dict[str, Row]]) -> list[str]:
    """Rows one side reports for every thread and the other does not, so they cannot be compared on that column."""
    names = sorted({name for run in a for name in run} & {name for run in b for name in run})
    return [name for name in names if _has_all_threads(a, name) != _has_all_threads(b, name)]


def _shared_batch(name: str, a: list[dict[str, Row]], b: list[dict[str, Row]]) -> int | None:
    """The batch size whose runs a row's allocation is compared over: of those both sides ran, the one most runs used
    (the smaller on a tie). Allocation is a per-call average over a batch, so a row whose calls differ, such as one that
    alternates a light frame and a heavy one, reads differently at each size (#3328)."""
    a_sizes = [run[name].batch for run in a if name in run and run[name].batch is not None]
    b_sizes = [run[name].batch for run in b if name in run and run[name].batch is not None]
    shared = set(a_sizes) & set(b_sizes)
    if not shared:
        return None
    return min(shared, key=lambda size: (-(a_sizes.count(size) + b_sizes.count(size)), size))


def _batched(runs: list[dict[str, Row]], name: str, batch: int | None) -> list[dict[str, Row]]:
    return runs if batch is None else [run for run in runs if name in run and run[name].batch == batch]


def _batches_known(runs: list[dict[str, Row]], name: str) -> bool:
    return any(name in run and run[name].batch is not None for run in runs)


def rows_without_a_shared_batch(a: list[dict[str, Row]], b: list[dict[str, Row]]) -> list[str]:
    """Rows whose two sides ran no batch size in common, so their allocation cannot be compared like for like."""
    names = sorted({name for run in a for name in run} & {name for run in b for name in run})
    return [
        name
        for name in names
        if _batches_known(a, name) and _batches_known(b, name) and _shared_batch(name, a, b) is None
    ]


def allocation_finding(name: str, a: list[dict[str, Row]], b: list[dict[str, Row]]) -> Finding | None:
    """A row that reports every thread's allocation is judged on that column; its caller's share would miss the work
    done on other threads. When only one side has the column the row is not judged on allocation at all, since the
    two columns measure different things."""
    if _has_all_threads(a, name) or _has_all_threads(b, name):
        if not (_has_all_threads(a, name) and _has_all_threads(b, name)):
            return None
        metric = "allocation_all_threads_p50_bytes"
    else:
        metric = "allocation_p50_bytes"
    if _batches_known(a, name) and _batches_known(b, name):
        batch = _shared_batch(name, a, b)
        if batch is None:
            return None
        a, b = _batched(a, name, batch), _batched(b, name, batch)
    a_bytes, b_bytes = _values(a, name, metric), _values(b, name, metric)
    if not a_bytes or not b_bytes:
        return None
    a_median, b_median = statistics.median(a_bytes), statistics.median(b_bytes)
    if b_median >= a_median * ALLOCATION_RATIO and b_median - a_median >= ALLOCATION_DELTA_BYTES:
        return Finding(name, metric, f"A median {a_median:.0f}, B median {b_median:.0f} bytes")
    return None


def retained_finding(name: str, a: list[dict[str, Row]], b: list[dict[str, Row]]) -> Finding | None:
    a_bytes, b_bytes = _values(a, name, "retained_bytes"), _values(b, name, "retained_bytes")
    if not a_bytes or not b_bytes:
        return None
    a_median, b_median = statistics.median(a_bytes), statistics.median(b_bytes)
    if a_median > 0 and b_median > a_median * RETAINED_RATIO:
        return Finding(name, "retained_bytes", f"A median {a_median:.0f}, B median {b_median:.0f} bytes")
    return None


def compare(
    a: list[dict[str, Row]],
    b: list[dict[str, Row]],
    time_delta_ms: float = TIME_DELTA_MS,
    allocation_a: list[dict[str, Row]] | None = None,
    allocation_b: list[dict[str, Row]] | None = None,
) -> list[Finding]:
    """The findings over the two sides' runs. Allocation is judged on `allocation_a`/`allocation_b` when given (the
    runs of a pass without escape analysis, whose allocation does not move with C2's timing) and on `a`/`b` otherwise."""
    names = sorted({name for run in a for name in run} & {name for run in b for name in run})
    alloc_a = a if allocation_a is None else allocation_a
    alloc_b = b if allocation_b is None else allocation_b
    return [
        finding
        for name in names
        for finding in (
            time_finding(name, a, b, time_delta_ms),
            allocation_finding(name, alloc_a, alloc_b),
            retained_finding(name, a, b),
        )
        if finding is not None
    ]


def _load_runs(paths: list[str]) -> list[dict[str, Row]]:
    runs = []
    for path in paths:
        try:
            run = parse_csv(path)
        except FileNotFoundError:
            print(f"::warning::Benchmark run {path} is missing; skipped.")
            continue
        if run:
            runs.append(run)
    return runs


def main_with_args(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--a", nargs="+", required=True, help="CSVs of the baseline build, in run order")
    parser.add_argument("--b", nargs="+", required=True, help="CSVs of the candidate build, in run order")
    parser.add_argument("--allocation-a", nargs="+", help="CSVs of the baseline build's pass without escape analysis")
    parser.add_argument("--allocation-b", nargs="+", help="CSVs of the candidate build's pass without escape analysis")
    parser.add_argument(
        "--time-delta-ms",
        type=float,
        default=TIME_DELTA_MS,
        help=f"Smallest p50 slowdown that can block (default {TIME_DELTA_MS} ms; start-up rows use a much larger one)",
    )
    parser.add_argument(
        "--report-only",
        action="store_true",
        help="Print what would block as ::warning:: lines and always exit 0, for rows that are tracked, not gated",
    )
    args = parser.parse_args(argv)
    if (args.allocation_a is None) != (args.allocation_b is None):
        parser.error("--allocation-a and --allocation-b go together")
    level = "warning" if args.report_only else "error"
    a_runs, b_runs = _load_runs(args.a), _load_runs(args.b)
    if not a_runs or not b_runs:
        print(f"::{level}::A side of the comparison has no benchmark rows.")
        return 0 if args.report_only else 2
    shared = {n for run in a_runs for n in run} & {n for run in b_runs for n in run}
    if not shared:
        print(f"::{level}::The A and B runs share no benchmark.")
        return 0 if args.report_only else 2
    alloc_a_runs = _load_runs(args.allocation_a) if args.allocation_a else None
    alloc_b_runs = _load_runs(args.allocation_b) if args.allocation_b else None
    if args.allocation_a and not (alloc_a_runs and alloc_b_runs):
        print(f"::{level}::The allocation pass has no benchmark rows.")
        return 0 if args.report_only else 2
    findings = compare(a_runs, b_runs, args.time_delta_ms, alloc_a_runs, alloc_b_runs)
    skipped = rows_missing_all_threads(alloc_a_runs or a_runs, alloc_b_runs or b_runs)
    if skipped:
        print(f"::notice::{len(skipped)} row(s) not judged on allocation, one side lacks the all-threads column: {', '.join(skipped)}")
    unbatched = rows_without_a_shared_batch(alloc_a_runs or a_runs, alloc_b_runs or b_runs)
    if unbatched:
        print(f"::notice::{len(unbatched)} row(s) not judged on allocation, the two sides ran no batch size in common: {', '.join(unbatched)}")
    for finding in findings:
        print(f"::{level}::{finding.name} {finding.metric}: {finding.detail}")
    print(f"{len(shared)} benchmarks compared, {len(findings)} blocking.")
    return 1 if findings and not args.report_only else 0


def main() -> int:
    return main_with_args(sys.argv[1:])


if __name__ == "__main__":
    sys.exit(main())
