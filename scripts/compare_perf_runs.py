#!/usr/bin/env python3
"""Decides whether a pull request slowed a benchmark, from `PerformanceBenchmarks` CSV runs of its base and head commits
taken in alternation on one runner (issue #1731).

The base and head runs are paired by position: `base-1` and `head-1` ran back to back, so a pair counts only if both
sides measured the benchmark. For each benchmark the verdict compares each side's fastest p50 over its usable runs. A
benchmark fails only when

  * the fastest head p50 exceeds the fastest base p50 by more than `--threshold` times,
  * by more than `--min-regression-delta-ms`, and
  * the head and base runs were each measured at least `--min-pairs` times.

Why the fastest run of each side (issue #2443), after the median of paired ratios (issue #1731) and, before it, "head's
fastest against base's slowest":

  * A benchmark's p50 is bimodal from one JVM to the next: depending on how far the JIT had got when it was measured, the
    same code reads about 1.4 ms or 3 to 7 ms. The slow mode is a state a run lands in, so it only ever makes a run
    slower; the fastest run is the one least affected by it. The median of three paired ratios turns two runs in
    different modes into a verdict. On 12 runs of one commit in a container, the fastest-run ratio at 1.5x failed 11%
    of master-against-master builds after the confirmation (the median at 1.75x: 18%) and caught an injected 2x on a
    given benchmark 89% of the time (61%); see `docs/performance-benchmarks.md`, "Paired-ratio gate". The gate runs at
    1.3x since #2928's study of CI train artifacts: no more false flags than at 1.5x, and about twice the injected
    slowdowns caught.
  * The cost is a regression hidden by one lucky-fast head run; `test_the_fastest_head_run_decides_...` states it.
  * `scripts/study_perf_gate.py` reports the false-positive and false-negative rates of the rules on recorded runs.

A benchmark whose base runs themselves disagree by more than `--unstable-spread` is reported as unstable rather than
silently trusted either way.

Usage:
    compare_perf_runs.py --base b1.csv b2.csv b3.csv --head h1.csv h2.csv h3.csv [--threshold 1.3]

Confirming before failing (issue #1731): a benchmark that clears the threshold on three pairs may have met a slow spell
on the runner, as `render.markdown.live_preview` did on CI (1.93x, then 1.35x on a re-run of the same commit). So the
first pass does not fail on timing alone. With `--write-flagged FILE` it writes the names it flagged and exits 2; the
caller re-measures just those benchmarks in fresh pairs on the same runner and runs this script again with
`--only FILE` on the new runs, which fails only if they are still past the threshold. The second judgement uses the new
pairs alone, not the old ones with the new, so the benchmark that was picked for being the worst of ninety does not
count its own first luck twice. Retained-heap and allocation checks are not noisy in this way and fail on the first pass.

Rows named in `--exclude-file` (default `scripts/perf-gate-excluded-rows.txt`, issue #2557) are noisy enough that a
first-pass flag almost never confirms. They are measured and printed, marked as excluded, but never fail the build, never
reach `--write-flagged`, and are left out of the memory check; the nightly ABBA covers them.

Rows named in `--allocation-gated-file` (default `scripts/perf-allocation-gated-rows.txt`, issue #3235) fail the build
when their allocation (all threads, where the row reports it) rises past 1.5x and by more than 1 MiB; every other row's
allocation is reported as a warning only.

A row only one side measured has nothing to be compared with, so it never fails the build. It is printed as `(new)` or
`(gone)`, in a notice, and in the job summary (`--summary`, by default `$GITHUB_STEP_SUMMARY`), so that dropping or
renaming a row that has grown slow leaves a trace. Each side cuts its own list of rows into shards, so with a row added
or dropped another can move to the next shard: it then reads as gone in one shard and new in the other, and is not judged.

Exit codes: 0 no regression (or every flagged benchmark was forgiven), 1 a regression, a memory failure, or fewer than
`--min-pairs` usable pairs for every benchmark, 2 timing regressions to confirm (only with `--write-flagged`).
"""

from __future__ import annotations

import argparse
import os
import statistics
import sys
from dataclasses import dataclass
from pathlib import Path

from check_perf_regression import Row, build_parser, check_memory, parse_csv

DEFAULT_THRESHOLD = 1.3
# A gated row's single run a side is noisier than the nightly ABBA's medians: the floor catches a jump like #3225's
# 11.6 MB -> 93.3 MB without tripping on a launch-mode split of a few hundred KiB.
ALLOCATION_GATE_MIN_DELTA_BYTES = 1024 * 1024
DEFAULT_MIN_DELTA_MS = 0.05
DEFAULT_MIN_PAIRS = 2
DEFAULT_UNSTABLE_SPREAD = 2.0
MIN_BASELINE_MS = 0.001
DEFAULT_EXCLUDE_FILE = str(Path(__file__).resolve().parent / "perf-gate-excluded-rows.txt")
DEFAULT_ALLOCATION_GATED_FILE = str(Path(__file__).resolve().parent / "perf-allocation-gated-rows.txt")
EXCLUDED_MARK = "excluded from the gate (nightly ABBA)"


@dataclass(frozen=True)
class Verdict:
    name: str
    base_ms: float
    head_ms: float
    ratio: float
    pairs: int
    base_spread: float
    regressed: bool
    unstable: bool


def load_runs(paths: list[str]) -> list[dict[str, Row]]:
    """A missing or empty run is kept as an empty dict so the pairing by position survives it."""
    runs: list[dict[str, Row]] = []
    for path in paths:
        try:
            runs.append(parse_csv(path))
        except FileNotFoundError:
            runs.append({})
    return runs


def _spread(values: list[float]) -> float:
    return max(values) / min(values) if values and min(values) > 0 else 1.0


def judge(
    base_runs: list[dict[str, Row]],
    head_runs: list[dict[str, Row]],
    threshold: float = DEFAULT_THRESHOLD,
    min_delta_ms: float = DEFAULT_MIN_DELTA_MS,
    min_pairs: int = DEFAULT_MIN_PAIRS,
    unstable_spread: float = DEFAULT_UNSTABLE_SPREAD,
) -> list[Verdict]:
    verdicts: list[Verdict] = []
    names = sorted(set().union(*[set(run) for run in base_runs + head_runs]))
    for name in names:
        pairs = [
            (base[name].p50_ms, head[name].p50_ms)
            for base, head in zip(base_runs, head_runs)
            if name in base and name in head
        ]
        if len(pairs) < min_pairs:
            continue
        bases = [b for b, _ in pairs]
        heads = [h for _, h in pairs]
        base_ms, head_ms = min(bases), min(heads)
        if base_ms < MIN_BASELINE_MS:
            continue
        ratio = head_ms / base_ms
        spread = _spread(bases)
        verdicts.append(
            Verdict(
                name=name,
                base_ms=base_ms,
                head_ms=head_ms,
                ratio=ratio,
                pairs=len(pairs),
                base_spread=spread,
                regressed=ratio > threshold and head_ms - base_ms > min_delta_ms,
                unstable=spread > unstable_spread,
            )
        )
    return verdicts


def one_sided(runs: list[dict[str, Row]], others: list[dict[str, Row]]) -> list[tuple[str, float]]:
    """The rows `runs` measured and `others` never did, each with its fastest p50."""
    elsewhere = set().union(*others)
    names = sorted(set().union(*runs) - elsewhere)
    return [(name, min(run[name].p50_ms for run in runs if name in run)) for name in names]


def report_one_sided(new: list[tuple[str, float]], gone: list[tuple[str, float]], summary: str | None) -> None:
    for name, p50 in new:
        print(f"{name:<55} {'(new)':>12} {p50:>12.5f} {'-':>7}")
    for name, p50 in gone:
        print(f"{name:<55} {p50:>12.5f} {'(gone)':>12} {'-':>7}")
    lines = [
        f"{len(rows)} benchmark(s) only on the {side}, not judged: {', '.join(name for name, _ in rows)}"
        for side, rows in (("head", new), ("base", gone))
        if rows
    ]
    for line in lines:
        print(f"::notice::{line}")
    if lines and summary:
        with open(summary, "a") as handle:
            handle.writelines(f"- {line}\n" for line in lines)


def load_excluded(path: str) -> list[str]:
    with open(path) as handle:
        stripped = (line.split("#", 1)[0].strip() for line in handle)
        return [entry for entry in stripped if entry]


def is_excluded(name: str, excluded: list[str]) -> bool:
    return any(name == entry or name.startswith(entry + ".") for entry in excluded)


def _median_int(values: list[int | None]) -> int | None:
    present = [v for v in values if v is not None]
    return int(statistics.median(present)) if present else None


def median_rows(runs: list[dict[str, Row]]) -> dict[str, Row]:
    """Each benchmark's median p50, p95, allocation (own thread and all threads) and retained heap across the runs that measured it."""
    rows: dict[str, Row] = {}
    for name in sorted(set().union(*[set(run) for run in runs])):
        seen = [run[name] for run in runs if name in run]
        rows[name] = Row(
            name,
            statistics.median(r.p50_ms for r in seen),
            statistics.median(r.p95_ms for r in seen),
            _median_int([r.allocation_p50_bytes for r in seen]),
            _median_int([r.allocation_p95_bytes for r in seen]),
            _median_int([r.retained_bytes for r in seen]),
            _median_int([r.allocation_all_threads_p50_bytes for r in seen]),
            _median_int([r.allocation_all_threads_p95_bytes for r in seen]),
        )
    return rows


def main_with_args(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--base", nargs="+", required=True, help="Base-commit run CSVs, in run order")
    parser.add_argument("--head", nargs="+", required=True, help="Head-commit run CSVs, paired with --base by position")
    parser.add_argument("--threshold", type=float, default=DEFAULT_THRESHOLD)
    parser.add_argument("--min-regression-delta-ms", type=float, default=DEFAULT_MIN_DELTA_MS)
    parser.add_argument("--min-pairs", type=int, default=DEFAULT_MIN_PAIRS)
    parser.add_argument("--unstable-spread", type=float, default=DEFAULT_UNSTABLE_SPREAD)
    parser.add_argument("--write-flagged", metavar="FILE", help="Write the timing regressions to FILE, one name a line, and exit 2 for them")
    parser.add_argument("--only", metavar="FILE", help="Judge only the benchmarks named in FILE, from runs made to confirm them")
    parser.add_argument("--exclude-file", metavar="FILE", default=DEFAULT_EXCLUDE_FILE, help="Rows to measure and print but not gate on")
    parser.add_argument(
        "--allocation-gated-file",
        metavar="FILE",
        default=DEFAULT_ALLOCATION_GATED_FILE,
        help="Rows whose allocation fails the build past 1.5x and 1 MiB, instead of only being reported",
    )
    parser.add_argument(
        "--summary",
        metavar="FILE",
        default=os.environ.get("GITHUB_STEP_SUMMARY"),
        help="Append the rows only one side has to this file (default: the job summary, when run in a workflow)",
    )
    args = parser.parse_args(argv)

    if len(args.base) != len(args.head):
        print(f"::error::{len(args.base)} base runs but {len(args.head)} head runs; they are compared in pairs.")
        return 1
    base_runs, head_runs = load_runs(args.base), load_runs(args.head)
    if not any(head_runs):
        print("::error::No head run produced any benchmark rows -- the suite failed on this commit.")
        return 1
    verdicts = judge(
        base_runs, head_runs, args.threshold, args.min_regression_delta_ms, args.min_pairs, args.unstable_spread
    )
    if args.only:
        with open(args.only) as handle:
            named = {line.strip() for line in handle if line.strip()}
        verdicts = [v for v in verdicts if v.name in named]
        missing = sorted(named - {v.name for v in verdicts})
        if missing:
            print(f"::error::The confirmation runs have no usable pairs for: {', '.join(missing)}.")
            return 1
    if not verdicts:
        print(f"::error::No benchmark has {args.min_pairs} usable base/head pairs -- nothing was compared.")
        return 1

    excluded = load_excluded(args.exclude_file)
    print(f"{'benchmark':<55} {'base p50':>12} {'head p50':>12} {'ratio':>7} {'pairs':>5}")
    for v in verdicts:
        if is_excluded(v.name, excluded):
            past = "past the threshold, " if v.regressed else ""
            print(f"{v.name:<55} {v.base_ms:>12.5f} {v.head_ms:>12.5f} {v.ratio:>6.2f}x {v.pairs:>5} ({past}{EXCLUDED_MARK})")
            continue
        flag = " <-- REGRESSION" if v.regressed else (" (unstable base)" if v.unstable else "")
        print(f"{v.name:<55} {v.base_ms:>12.5f} {v.head_ms:>12.5f} {v.ratio:>6.2f}x {v.pairs:>5}{flag}")
    if not args.only:
        report_one_sided(one_sided(head_runs, base_runs), one_sided(base_runs, head_runs), args.summary)
    gated = [v for v in verdicts if not is_excluded(v.name, excluded)]
    regressions = [v for v in gated if v.regressed]
    level = "warning" if args.write_flagged else "error"
    for v in regressions:
        print(
            f"::{level}::{v.name}: fastest-run head/base ratio {v.ratio:.2f}x over {v.pairs} paired runs "
            f"({v.base_ms:.5f}ms -> {v.head_ms:.5f}ms), past {args.threshold}x."
        )
    unstable = [v for v in gated if v.unstable and not v.regressed]
    if unstable:
        print(f"::notice::{len(unstable)} benchmark(s) had base runs more than {args.unstable_spread}x apart; see log.")
    if args.only:
        if regressions:
            return 1
        print("\nEvery flagged benchmark was back under the threshold on the confirmation runs; the first reading is forgiven.")
        return 0
    def gated_rows(runs: list[dict[str, Row]]) -> dict[str, Row]:
        return {name: row for name, row in median_rows(runs).items() if not is_excluded(name, excluded)}

    allocation_gated = load_excluded(args.allocation_gated_file)

    def split(rows: dict[str, Row]) -> tuple[dict[str, Row], dict[str, Row]]:
        return (
            {name: row for name, row in rows.items() if not is_excluded(name, allocation_gated)},
            {name: row for name, row in rows.items() if is_excluded(name, allocation_gated)},
        )

    base_reported, base_gated = split(gated_rows(base_runs))
    head_reported, head_gated = split(gated_rows(head_runs))
    memory_failures = check_memory(base_reported, head_reported, build_parser().parse_args(["-", "-"])) + check_memory(
        base_gated,
        head_gated,
        build_parser().parse_args(
            ["-", "-", "--gate-allocation", "--min-allocation-delta-bytes", str(ALLOCATION_GATE_MIN_DELTA_BYTES)]
        ),
    )
    if memory_failures:
        return 1
    if regressions and args.write_flagged:
        with open(args.write_flagged, "w") as handle:
            handle.writelines(f"{v.name}\n" for v in regressions)
        print(f"\n{len(regressions)} benchmark(s) past the threshold; they need confirming before the build fails.")
        return 2
    if regressions:
        return 1
    print("\nNo benchmark regressed past the threshold.")
    return 0


def main() -> int:
    return main_with_args(sys.argv[1:])


if __name__ == "__main__":
    sys.exit(main())
