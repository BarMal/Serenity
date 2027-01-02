#!/usr/bin/env python3
"""Checks that a benchmark row times the same whether it runs alone or after a sibling row.

A row that the rows before it warm times faster after them than alone, so its number depends on which rows a run
selects. This launches the perf jar `--launches` times for each order, alternating which goes first, and fails when
the row's p50 ranges over the two orders do not overlap: the order then moves the row by more than its run-to-run
spread.

    python3 scripts/first_check_order.py --jar target/scala-3.9.0/serenity-perf.jar --launches 5 --out /tmp/order

Each launch is one JVM, through xvfb-run when $DISPLAY is unset, and leaves its CSV in --out. Exits 1 on non-overlap
and 2 on a launch that reports no p50 for the row.
"""

from __future__ import annotations

import argparse
import os
import statistics
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from check_perf_regression import parse_csv  # noqa: E402

DEFAULT_ROW = "novel.typing.after_first_check.with_frame"
DEFAULT_SIBLING = "novel.typing.during_first_check.with_frame"


@dataclass(frozen=True)
class Verdict:
    alone_median: float
    after_median: float
    overlaps: bool

    def describe(self, row: str) -> str:
        shift = self.alone_median - self.after_median
        outcome = "ranges overlap" if self.overlaps else "ranges do not overlap"
        return (
            f"{row}: alone median {self.alone_median:.2f} ms, after its sibling {self.after_median:.2f} ms "
            f"({shift:+.2f} ms); {outcome}"
        )


def verdict(alone: list[float], after: list[float]) -> Verdict:
    """Whether the p50s of the row timed alone and timed after its sibling share any of their range."""
    if not alone or not after:
        raise ValueError("each order needs at least one launch")
    overlaps = max(min(alone), min(after)) <= min(max(alone), max(after))
    return Verdict(statistics.median(alone), statistics.median(after), overlaps)


def _launch(jar: str, prefixes: list[str], csv: Path) -> None:
    display = [] if os.environ.get("DISPLAY") else ["xvfb-run", "-a", "-s", "-screen 0 1920x1200x24"]
    command = [*display, "java", "-cp", jar, "com.serenity.perf.PerformanceBenchmarks", *prefixes]
    output = subprocess.run(command, capture_output=True, text=True, check=False).stdout
    start = output.find("Serenity performance benchmarks")
    csv.write_text(output[start:] if start >= 0 else "")


def _p50(csv: Path, row: str) -> float:
    found = parse_csv(str(csv)).get(row)
    if found is None:
        print(f"ERROR: {csv} has no p50 for {row}", file=sys.stderr)
        sys.exit(2)
    return found.p50_ms


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--jar", required=True, help="the perf jar, from `app/Test / assembly`")
    parser.add_argument("--launches", type=int, default=5, help="launches for each order (default 5)")
    parser.add_argument("--row", default=DEFAULT_ROW)
    parser.add_argument("--sibling", default=DEFAULT_SIBLING, help="the row timed before --row in the second order")
    parser.add_argument("--out", required=True, help="directory for each launch's CSV")
    args = parser.parse_args(argv)
    if args.launches < 2:
        parser.error("--launches must be at least 2, or a range has one point")
    out = Path(args.out)
    out.mkdir(parents=True, exist_ok=True)

    alone: list[float] = []
    after: list[float] = []
    for launch in range(1, args.launches + 1):
        orders = [("alone", [args.row], alone), ("after", [args.sibling, args.row], after)]
        for name, prefixes, results in orders if launch % 2 else reversed(orders):
            csv = out / f"{name}-{launch}.csv"
            _launch(args.jar, prefixes, csv)
            results.append(_p50(csv, args.row))

    result = verdict(alone, after)
    print(result.describe(args.row))
    print(f"  alone: {', '.join(f'{p50:.2f}' for p50 in alone)}")
    print(f"  after: {', '.join(f'{p50:.2f}' for p50 in after)}")
    return 0 if result.overlaps else 1


if __name__ == "__main__":
    sys.exit(main())
