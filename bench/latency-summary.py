#!/usr/bin/env python3
"""Summarise the per-keystroke [LATENCY] lines `ui.render.latency_trace` writes to serenity.log.

Usage: python3 bench/latency-summary.py serenity.log [more.log ...]

Prints p50/p95/max per stage over every keystroke line, plus each stage's share of the summed p50s, so the stage
holding the unexplained time stands out. `when_to_edt` is wall-clock milliseconds between the OS event and the
event thread; `total` is monotonic from the event thread to the end of the paint, so the two add up to the
keystroke's in-app latency. The `apply_*`, `render_*` and `paint_*` fields, when present, split `apply`, `render` and
`paint` into the parts its batch, its frame and the layer's draw spent; they are listed under the stages, indented, and
left out of the shares. A keystroke without a split's field spent nothing in it, so each split is read over every
keystroke, as its stage is.
"""

import re
import sys

SPLITS = (
    "apply_decode",
    "apply_typed_step",
    "apply_event",
    "apply_placement",
    "apply_typed_commit",
    "render_layout",
    "render_draw",
    "render_flush",
    "render_hand_over",
    "paint_cycle",
    "paint_hop",
)
LINE = re.compile(r"\[LATENCY\] seq=\d+ (.*) ms$")
FIELD = re.compile(r"(\w+)=(-?[0-9.]+)")


def nearest_rank(sorted_values, percentile):
    rank = max(1, -(-len(sorted_values) * percentile // 1))
    return sorted_values[int(rank) - 1]


def main(paths):
    keystrokes = []
    order = []
    for path in paths:
        with open(path, encoding="utf-8", errors="replace") as log:
            for line in log:
                match = LINE.search(line.rstrip())
                if not match:
                    continue
                fields = {name: float(value) for name, value in FIELD.findall(match.group(1))}
                order.extend(name for name in fields if name not in order)
                keystrokes.append(fields)
    # A keystroke carries a split only when its batch or frame spent time in it: typed keys apply through the typed
    # step, so only a batch with another event carries apply_event. Read as zero for the rest, every split shares its
    # stage's population of keystrokes, and no split's percentile can exceed its stage's (#2794).
    stages = {
        name: [fields.get(name, 0.0) for fields in keystrokes] if name in SPLITS
        else [fields[name] for fields in keystrokes if name in fields]
        for name in order
    }

    if not order:
        print("No [LATENCY] keystroke lines found. Is ui.render.latency_trace = true?")
        return 1

    count = len(stages[order[0]])
    print(f"{count} keystrokes")
    print(f"{'stage':<18} {'p50':>8} {'p95':>8} {'max':>8} {'p50 share':>10}  (ms)")
    parts = [name for name in order if name != "total" and name not in SPLITS]
    p50s = {name: nearest_rank(sorted(stages[name]), 0.50) for name in order}
    summed = sum(p50s[name] for name in parts) or 1.0
    for name in [name for name in order if name not in SPLITS] + [name for name in order if name in SPLITS]:
        values = sorted(stages[name])
        split = name in SPLITS
        share = "" if name == "total" or split else f"{100.0 * p50s[name] / summed:>9.1f}%"
        label = f"  {name}" if split else name
        print(f"{label:<18} {p50s[name]:>8.2f} {nearest_rank(values, 0.95):>8.2f} {values[-1]:>8.2f} {share:>10}")
    return 0


if __name__ == "__main__":
    if len(sys.argv) < 2:
        print(__doc__)
        sys.exit(2)
    sys.exit(main(sys.argv[1:]))
