#!/usr/bin/env python3
"""Appends tonight's start-up to the history the Desktop Publish nightly carries, and reports the trend:

    startup_history.py --tonight startup.csv --sha SHA --run-id N --date YYYY-MM-DD [--previous history.csv]
                       --history-out history.csv --summary-out summary.md [--comment-out comment.md]

`--tonight` is bench/startup.py's CSV; its first-frame p50 per mode joins the history read from `--previous` (the
previous night's artifact, absent on the first night). The summary is the last seven nights with tonight's change against
the median of the nights before it. On Mondays `--comment-out` also gets the weekly comment for #2575. Report-only: a
threshold comes once 14 nights have measured the runner's spread.

`--steps` (default bench/startup-steps.csv: first_night,pr,note) lists changes expected to move the rows, from the first
night that measured them. Tonight is compared only with the nights since the latest step, the nights towards a threshold
count from it, and a step is named while it is in view, so an expected step is not read as a regression.
"""

from __future__ import annotations

import argparse
import csv
import datetime
import statistics
import sys
from dataclasses import dataclass
from pathlib import Path

from check_perf_regression import parse_csv

MODES = ("warm", "normal", "returning", "cold")
# bench/startup.py --configured: the normal and returning launches again, into a home with a user's config.conf.
CONFIGURED_MODES = ("normal_configured", "returning_configured")
WINDOW = 7
NIGHTS_BEFORE_A_THRESHOLD = 14
_FIELDS = ("date", "run_id", "sha", "mode", "p50_ms")
STEPS = str(Path(__file__).resolve().parent.parent / "bench" / "startup-steps.csv")


@dataclass(frozen=True)
class Night:
    date: str
    run_id: int
    sha: str
    p50: dict[str, float]


@dataclass(frozen=True)
class Step:
    """A change expected to move the rows, from the first night that measured it."""

    first_night: str
    pr: int
    note: str


def read_steps(path: str) -> list[Step]:
    if not Path(path).is_file():
        return []
    with open(path, newline="") as handle:
        return sorted(
            (Step(row["first_night"], int(row["pr"]), row["note"]) for row in csv.DictReader(handle)),
            key=lambda step: step.first_night,
        )


def read_tonight(path: str) -> dict[str, float]:
    rows = parse_csv(path)
    return {
        mode: rows[f"startup.{mode}.first_frame"].p50_ms
        for mode in MODES + CONFIGURED_MODES
        if f"startup.{mode}.first_frame" in rows
    }


def read_history(path: str) -> list[Night]:
    if not Path(path).is_file():
        return []
    nights: dict[int, Night] = {}
    with open(path, newline="") as handle:
        for record in csv.DictReader(handle):
            run_id = int(record["run_id"])
            night = nights.get(run_id, Night(record["date"], run_id, record["sha"], {}))
            nights[run_id] = Night(night.date, run_id, night.sha, {**night.p50, record["mode"]: float(record["p50_ms"])})
    return sorted(nights.values(), key=lambda n: (n.date, n.run_id))


def write_history(path: str, nights: list[Night]) -> None:
    with open(path, "w", newline="") as handle:
        writer = csv.writer(handle)
        writer.writerow(_FIELDS)
        for night in nights:
            for mode, p50 in night.p50.items():
                writer.writerow((night.date, night.run_id, night.sha, mode, f"{p50:.3f}"))


def with_tonight(history: list[Night], tonight: Night) -> list[Night]:
    return sorted([n for n in history if n.run_id != tonight.run_id] + [tonight], key=lambda n: (n.date, n.run_id))


def summary(nights: list[Night], steps: list[Step] | None = None) -> str:
    shown = nights[-WINDOW:]
    configured = tuple(mode for mode in CONFIGURED_MODES if any(mode in n.p50 for n in shown))
    columns = MODES + configured
    tonight = nights[-1]
    passed = [step for step in steps or [] if step.first_night <= tonight.date]
    latest = passed[-1] if passed else None
    since = [n for n in nights if latest is None or n.date >= latest.first_night]
    lines = [
        "### Start-up first frame, p50 ms",
        "",
        "Measured on the commit the Cross-OS nightly tested, not master's head. " + _progress(len(since)),
        "",
        "| night | commit | " + " | ".join(columns) + " |",
        "|---|---|" + "---|" * len(columns),
    ]
    lines += [f"| {n.date} | `{n.sha[:9]}` | " + " | ".join(_ms(n.p50.get(mode)) for mode in columns) + " |" for n in shown]
    if configured:
        lines += [
            "",
            "normal and returning start with no config.conf; the _configured columns with a user's (the documented default "
            "config with three settings changed), as a user who has changed any setting does.",
        ]
    lines += [""] + [
        f"Expected step from #{step.pr} on {step.first_night}: {step.note}"
        for step in passed
        if step.first_night >= shown[0].date
    ]
    lines += [_change(since, latest, columns)]
    return "\n".join(lines) + "\n"


def weekly_comment(nights: list[Night], steps: list[Step] | None = None) -> str:
    return "[perf] Weekly start-up from the Desktop Publish nightly (bench/startup.py, GitHub runner)\n" + summary(nights, steps).split("\n", 1)[1]


def is_weekly(date: str) -> bool:
    return datetime.date.fromisoformat(date).weekday() == 0


def _progress(count: int) -> str:
    if count >= NIGHTS_BEFORE_A_THRESHOLD:
        return f"Report-only; {count} nights recorded: enough to propose a threshold from their spread."
    return f"Report-only; {count} of {NIGHTS_BEFORE_A_THRESHOLD} nights before a threshold is proposed."


def _ms(value: float | None) -> str:
    return "–" if value is None else f"{value:.0f}"


def _change(nights: list[Night], step: Step | None, columns: tuple[str, ...] = MODES) -> str:
    *before, tonight = nights
    earlier = before[-(WINDOW - 1):]
    if not earlier:
        if step is not None:
            return f"First night since the expected step from #{step.pr}; nothing to compare with yet."
        return "First night recorded; nothing to compare with yet."
    changes = []
    for mode in columns:
        values = [n.p50[mode] for n in earlier if mode in n.p50]
        if mode in tonight.p50 and values:
            median = statistics.median(values)
            changes.append(f"{mode} {_signed(tonight.p50[mode] - median, median)}")
    against = "the night before" if len(earlier) == 1 else f"the median of the {len(earlier)} nights before"
    return f"Tonight against {against}: " + ", ".join(changes) + "."


def _signed(delta: float, base: float) -> str:
    """A change in whole ms and its share of `base`, signed unless it rounds to nothing."""
    if round(delta) == 0:
        return f"0 ms ({delta / base:.1%})".replace("-0.0%", "0.0%")
    return f"{delta:+.0f} ms ({delta / base:+.1%})"


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--tonight", required=True)
    parser.add_argument("--sha", required=True)
    parser.add_argument("--run-id", required=True, type=int)
    parser.add_argument("--date", required=True)
    parser.add_argument("--previous")
    parser.add_argument("--history-out", required=True)
    parser.add_argument("--summary-out", required=True)
    parser.add_argument("--comment-out")
    parser.add_argument("--steps", default=STEPS)
    args = parser.parse_args(argv[1:])

    tonight = Night(args.date, args.run_id, args.sha, read_tonight(args.tonight))
    nights = with_tonight(read_history(args.previous) if args.previous else [], tonight)
    write_history(args.history_out, nights)
    steps = read_steps(args.steps)
    Path(args.summary_out).write_text(summary(nights, steps))
    if args.comment_out and is_weekly(args.date):
        Path(args.comment_out).write_text(weekly_comment(nights, steps))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
