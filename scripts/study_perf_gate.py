#!/usr/bin/env python3
"""Measures the false-positive and false-negative rates of the performance gates on recorded `PerformanceBenchmarks`
runs (issue #1731), so a gate is chosen by what it did to real run-to-run noise rather than by argument.

Usage:
    study_perf_gate.py --plain run1.csv run2.csv ... [--slowed slow1.csv ...] [--pairs 3] [--samples 2000]
    study_perf_gate.py --trains DIR [DIR ...] [--inject 2.0] [--exclude-file FILE]

`--plain` runs are one commit measured repeatedly. A trial draws `--pairs` of them as the base side and `--pairs`
others as the head side (so base and head are the same code and any flag is a false positive), and judges them with
each rule. With `--slowed`, the head side is instead drawn from runs made with `-Dserenity.bench.slowdown=2`, and a
rule that does not flag is a false negative. Without them, `--inject FACTOR` multiplies a plain head run's p50 by the
factor instead -- a synthetic slowdown, for factors there is no recorded run of.

A trial is counted per suite (any benchmark flagged fails the build, as in CI) and per benchmark.

Rules compared:
    old       head's fastest p50 against base's slowest, ratio > 2.0 and delta > 0.05 ms, over 2 runs a side
    paired-R  median of paired head/base ratios over `--pairs` pairs, ratio > R (R in --thresholds)
    fastest-R the gate now: each side's fastest p50 over `--pairs` runs, ratio > R (R in --thresholds)

`--trains` scores the rules on CI instead (#2575): each DIR is one unpacked `perf-benchmark-results-*` artifact of the
`perf` job, whose `base-{1,2,3}.csv` and `head-{1,2,3}.csv` ran on one runner. A train is one trial, judged on its own
runs only, because runners differ by about 2x and runs from two trains are never comparable. A train's head is not the
same code as its base, so its flags are an upper bound on the false-positive rate; most trains do not touch most rows.
Rows the gate excludes (`--exclude-file`) are left out, as the gate leaves them out. There are no fresh pairs to confirm
on, so these are first-pass rates. To fetch the artifacts:

    gh api "repos/OWNER/REPO/actions/artifacts?name=perf-benchmark-results-shard-1&per_page=30" --jq '.artifacts[].id'
    gh api repos/OWNER/REPO/actions/artifacts/ID/zip > ID.zip && unzip -d ID ID.zip

With `--confirm`, a trial's flags are re-judged on fresh pairs (the next `2 * pairs` plain runs not used for the first
pass, so it needs `4 * pairs` of them) and the build fails only for what is flagged again, as in CI.
"""

from __future__ import annotations

import argparse
import glob
import os
import random
import statistics
import sys
from dataclasses import replace

from check_perf_regression import Row, parse_csv
from combine_perf_runs import pick
from compare_perf_runs import DEFAULT_EXCLUDE_FILE, is_excluded, judge, load_excluded

OLD_THRESHOLD = 2.0
DELTA_MS = 0.05
MIN_BASELINE_MS = 0.001


def old_rule(base_runs: list[dict[str, Row]], head_runs: list[dict[str, Row]]) -> set[str]:
    base, head = pick(base_runs[:2], slowest=True), pick(head_runs[:2], slowest=False)
    flagged = set()
    for name, now in head.items():
        before = base.get(name)
        if before is None or before.p50_ms < MIN_BASELINE_MS:
            continue
        if now.p50_ms / before.p50_ms > OLD_THRESHOLD and now.p50_ms - before.p50_ms > DELTA_MS:
            flagged.add(name)
    return flagged


def paired_rule(threshold: float):
    """The gate before issue #2443: the median of the pairs' head/base ratios."""

    def rule(base_runs: list[dict[str, Row]], head_runs: list[dict[str, Row]]) -> set[str]:
        flagged = set()
        for name in set().union(*[set(run) for run in base_runs + head_runs]):
            pairs = [(b[name].p50_ms, h[name].p50_ms) for b, h in zip(base_runs, head_runs) if name in b and name in h]
            if len(pairs) < 2 or statistics.median(b for b, _ in pairs) < MIN_BASELINE_MS:
                continue
            ratio = statistics.median(h / b for b, h in pairs if b > 0)
            delta = statistics.median(h for _, h in pairs) - statistics.median(b for b, _ in pairs)
            if ratio > threshold and delta > DELTA_MS:
                flagged.add(name)
        return flagged

    return rule


def fastest_rule(threshold: float):
    def rule(base_runs: list[dict[str, Row]], head_runs: list[dict[str, Row]]) -> set[str]:
        return {v.name for v in judge(base_runs, head_runs, threshold=threshold) if v.regressed}

    return rule


def slowed(run: dict[str, Row], factor: float) -> dict[str, Row]:
    return {name: replace(row, p50_ms=row.p50_ms * factor) for name, row in run.items()}


def trial(
    rng: random.Random, plain: list[dict[str, Row]], heads: list[dict[str, Row]] | None, pairs: int, inject: float
):
    if heads is None:
        drawn = rng.sample(plain, 2 * pairs)
        base, head = drawn[:pairs], drawn[pairs:]
        if inject != 1.0:
            head = [slowed(run, inject) for run in head]
    else:
        base = rng.sample(plain, pairs)
        head = rng.sample(heads, pairs)
    return base, head


def study(
    plain: list[dict[str, Row]],
    slowed_runs: list[dict[str, Row]] | None,
    pairs: int,
    samples: int,
    thresholds: list[float],
    inject: float,
    seed: int = 1731,
    confirm: bool = False,
) -> dict[str, tuple[float, float]]:
    """Per rule: (share of trials that flag anything, mean benchmarks flagged per trial)."""
    if confirm and (slowed_runs is not None or len(plain) < 4 * pairs):
        raise ValueError(f"--confirm needs {4 * pairs} plain runs and no --slowed ones.")
    rules = {
        "old": old_rule,
        **{f"paired-{t}": paired_rule(t) for t in thresholds},
        **{f"fastest-{t}": fastest_rule(t) for t in thresholds},
    }
    flags: dict[str, list[int]] = {name: [] for name in rules}
    rng = random.Random(seed)
    for _ in range(samples):
        if confirm:
            drawn = rng.sample(plain, 4 * pairs)
            first = (drawn[:pairs], drawn[pairs : 2 * pairs])
            again = (drawn[2 * pairs : 3 * pairs], drawn[3 * pairs :])
            if inject != 1.0:
                first = (first[0], [slowed(run, inject) for run in first[1]])
                again = (again[0], [slowed(run, inject) for run in again[1]])
        else:
            first, again = trial(rng, plain, slowed_runs, pairs, inject), None
        for name, rule in rules.items():
            flagged = rule(*first)
            if again is not None and name != "old":
                flagged = flagged & rule(*again)
            flags[name].append(len(flagged))
    return {name: (sum(1 for n in counts if n) / len(counts), sum(counts) / len(counts)) for name, counts in flags.items()}


Train = tuple[list[dict[str, Row]], list[dict[str, Row]]]


def load_train(directory: str) -> Train:
    """A `perf` job's base and head runs from one runner; its `confirm-*` re-runs of flagged rows are left out."""

    def side(name: str) -> list[dict[str, Row]]:
        paths = sorted(glob.glob(os.path.join(directory, f"{name}-[0-9].csv")))
        return [run for run in map(parse_csv, paths) if run]

    return side("base"), side("head")


def _gated(run: dict[str, Row], excluded: list[str]) -> dict[str, Row]:
    return {name: row for name, row in run.items() if not is_excluded(name, excluded)}


def train_study(
    trains: list[Train], thresholds: list[float], inject: float, excluded: list[str]
) -> dict[str, tuple[float, float]]:
    """Per rule over the trains as recorded: (share of trains that flag anything, mean benchmarks flagged per train)."""
    rules = {
        "old": old_rule,
        **{f"paired-{t}": paired_rule(t) for t in thresholds},
        **{f"fastest-{t}": fastest_rule(t) for t in thresholds},
    }
    flags: dict[str, list[int]] = {name: [] for name in rules}
    for base, head in trains:
        base = [_gated(run, excluded) for run in base]
        head = [slowed(_gated(run, excluded), inject) for run in head]
        for name, rule in rules.items():
            flags[name].append(len(rule(base, head)))
    return {name: (sum(1 for n in counts if n) / len(counts), sum(counts) / len(counts)) for name, counts in flags.items()}


def ratio_quantiles(trains: list[Train], excluded: list[str]) -> dict[str, float]:
    """The gate's statistic, fastest head p50 over fastest base p50, for every gated row and train whose base clears
    the delta floor: its spread is the noise a threshold has to stand above."""
    ratios = sorted(
        v.head_ms / v.base_ms
        for base, head in trains
        for v in judge(base, head)
        if v.base_ms >= DELTA_MS and not is_excluded(v.name, excluded)
    )
    if not ratios:
        return {"n": 0}

    def at(quantile: float) -> float:
        return ratios[min(len(ratios) - 1, int(quantile * len(ratios)))]

    return {"n": len(ratios), "p50": at(0.5), "p90": at(0.9), "p99": at(0.99), "max": ratios[-1]}


def main_trains(args: argparse.Namespace) -> int:
    trains = [train for train in map(load_train, args.trains) if train[0] and train[1]]
    if not trains:
        print("::error::No train directory held base-N.csv and head-N.csv runs.")
        return 1
    excluded = load_excluded(args.exclude_file)
    result = train_study(trains, args.thresholds, args.inject, excluded)
    quantiles = ratio_quantiles(trains, excluded)
    print(f"{len(trains)} trains, first pass, gated rows only, injected slowdown {args.inject}x")
    if quantiles["n"]:
        print(
            f"fastest head / fastest base over {quantiles['n']} row-trains at or above {DELTA_MS} ms: "
            f"p50 {quantiles['p50']:.3f}, p90 {quantiles['p90']:.3f}, p99 {quantiles['p99']:.3f}, max {quantiles['max']:.3f}"
        )
    print(f"{'rule':<14} {'trains that flag':>17} {'benchmarks flagged / train':>28}")
    for name, (rate, mean) in result.items():
        print(f"{name:<14} {rate:>17.3f} {mean:>28.2f}")
    return 0


def main_with_args(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument("--plain", nargs="+")
    source.add_argument("--trains", nargs="+", metavar="DIR", help="unpacked perf job artifacts, one per train")
    parser.add_argument("--exclude-file", metavar="FILE", default=DEFAULT_EXCLUDE_FILE)
    parser.add_argument("--slowed", nargs="*", default=None)
    parser.add_argument("--pairs", type=int, default=3)
    parser.add_argument("--samples", type=int, default=2000)
    parser.add_argument("--thresholds", type=float, nargs="+", default=[1.3, 1.5, 1.75, 2.0])
    parser.add_argument("--inject", type=float, default=1.0)
    parser.add_argument("--confirm", action="store_true", help="re-judge each trial's flags on fresh pairs, as CI does")
    args = parser.parse_args(argv)
    if args.trains:
        return main_trains(args)
    plain = [run for run in map(parse_csv, args.plain) if run]
    slowed_runs = [run for run in map(parse_csv, args.slowed) if run] if args.slowed else None
    need = (4 if args.confirm else 2) * args.pairs if slowed_runs is None else max(args.pairs, 2)
    if len(plain) < need or (slowed_runs is not None and len(slowed_runs) < args.pairs):
        print(f"::error::Need at least {need} plain runs (and {args.pairs} slowed ones with --slowed).")
        return 1
    result = study(plain, slowed_runs, args.pairs, args.samples, args.thresholds, args.inject, confirm=args.confirm)
    print(f"{len(plain)} plain runs, {len(slowed_runs or [])} slowed, {args.pairs} pairs, {args.samples} trials")
    verdicts = judge(plain[: args.pairs], plain[args.pairs : 2 * args.pairs])
    eligible = sum(1 for v in verdicts if v.base_ms * 2 - v.base_ms > DELTA_MS)
    print(f"{eligible} benchmarks are slow enough that doubling them clears the {DELTA_MS} ms delta floor")
    print(f"{'rule':<14} {'builds that fail':>17} {'benchmarks flagged / trial':>28} {'per-benchmark rate':>20}")
    for name, (rate, mean) in result.items():
        print(f"{name:<14} {rate:>17.3f} {mean:>28.2f} {mean / eligible:>20.3f}")
    print(
        "A build fails when any benchmark is flagged. For a regression confined to one benchmark, the chance it is "
        "caught is the per-benchmark rate."
    )
    return 0


def main() -> int:
    return main_with_args(sys.argv[1:])


if __name__ == "__main__":
    sys.exit(main())
