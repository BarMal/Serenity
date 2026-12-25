#!/usr/bin/env python3
"""Summarises key-to-screen timing from benchmark run files, per backend.

Reads the tagged `[LATENCY] summary` and `[FRAME]` lines (`ui.render.latency_trace`, `ui.render.frame_timing`) that
bench-laptop.sh keeps, takes the median of each run's windows, then the median of the runs of each backend.

    python3 -I bench/key_to_screen_summary.py bench/bench-results/<label>-run*.txt [sdl3 log ...]

A file with a `[sdl3-key] header` line is a log of `SdlKeyToSwapBenchmark` (the SDL3 arm). Every arm says what window
it drew: the Swing harness in a `[WINDOW]` line, the SDL3 one in its header. The arms are put side by side, with
`render` split into layout, draw and flush, only when every window is the same size; otherwise the output says
`size_mismatch` (or `size_unknown`) and the exit status is 2, as it is for an SDL3 log that says keys were lost, the
window changed size or a run failed. No pass bar is applied here.

A run file with a `[STEADY]` line (BENCH_STEADY) holds the Swing arm typed as the SDL3 one is. Its keys are pooled one by
one, as the SDL3 benchmark pools its own, in a table of their own; the windowed figures leave the file out.
"""

import math
import re
import sys
from collections import defaultdict
from dataclasses import dataclass, field
from statistics import median
from typing import Dict, List, Optional, Set, Tuple

LATENCY = re.compile(
    r"\[LATENCY\] summary backend=(\S+) presented=(\S+) window=\S+ keys=(\d+) unpainted=(\d+)"
    r"(?: painted_by [^|]*?)? \|.*?"
    r"\btotal p50=([\d.]+) p95=([\d.]+)(?: \| key_to_screen p50=([\d.]+) p95=([\d.]+))?"
)
STAGE = re.compile(r"(\w+) p50=([\d.]+) p95=([\d.]+)")
WINDOW = re.compile(r"\[WINDOW\] arm=(?:swing|app) backend=(\S+) window=(\d+)x(\d+)px")
KEY = re.compile(r"\[LATENCY\] seq=(\d+) (.*)")
KEY_VALUE = re.compile(r"(\w+)=(-?[\d.]+)")
# The application run with --window-host=sdl3, as against the SDL3 benchmark.
SDL_WINDOW = "app in the SDL3 window"
STEADY = re.compile(r"\[STEADY\] backend=(\S+) keys=(\d+) warmup=(\d+) flush=(\d+)")
SDL_HEADER = re.compile(r"\[sdl3-key\] header .*?\bwindow=(\d+)x(\d+)px scale=([\d.]+) injector=(\S+)")
SDL_ROW = re.compile(r"\[sdl3-key\] swap_interval=(\d+) (\w+) p50=([\d.]+) p95=([\d.]+)")
SDL_UNUSABLE = re.compile(r"\[sdl3-key\] (?:swap_interval=\d+ )?(?:keys_lost|size_changed|failed):.*")
SDL_KEYS = re.compile(r"\[sdl3-key\] swap_interval=(\d+) keys sent=(\d+) shown=(\d+) unpainted=(\d+)")
FRAME = re.compile(r"\[FRAME\] backend=(\S+) .*?\binput-to-paint p50=([\d.]+) p95=([\d.]+)")

GAP_NOTE = (
    "key-to-screen is total plus the OS-to-event-thread gap (when_to_edt), which total leaves out, added per keystroke."
)

RENDER_ROWS = ("render", "render_layout", "render_draw", "render_flush", "render_hand_over", "render_other")

SIZE_TOLERANCE_PX = 1  # what SdlPresentWindow.sizeNote allows between the window asked for and the one given

COMPARISON_NOTE = (
    "key is key_to_screen for a Swing arm (the OS event time to the end of the paint or of Skiko's draw cycle) and "
    "key_to_swap for an SDL3 arm (SDL's event timestamp to the swap returning); neither is display scan-out. "
    "render_draw leaves out the flush inside it. render_hand_over, getting a frame to the thread that draws it and the "
    "answer back, is an SDL3 application run's; the SDL3 harness has it in render_other, the rest of render, which is "
    "taken per keystroke, so only a run that prints it has it. "
    "No verdict is given here: the Stage A pass bar (#2380) is applied by the owner."
)

STEADY_NOTE = (
    "Every arm here is typed the same keys by the same tool at the same spacing; the warm-up and the flush key are left "
    "out, each run is one pool of keys with nearest-rank percentiles, and an arm is the median of its runs. The nearest "
    "ends to compare are swing skia's and SDL3's: on OpenGL both are after the buffer swap has returned. swing "
    "skia-raster ends with the canvas paint, so whatever puts that paint on the screen is not in its figure. "
    "Swing swaps without waiting for vsync unless ui.render.skia_vsync is on, as SDL3 does at swap=0."
)

PRESENTED_NOTE = (
    "presented: paint-end is the end of the canvas paint; draw-cycle-end is the end of Skiko's draw cycle on the event "
    "thread (our callback, the replay on the GPU canvas, the flush and the swap), not GPU completion and not display "
    "scan-out."
)


@dataclass(frozen=True)
class LatencyWindow:
    backend: str
    presented: str
    keys: int
    unpainted: int
    p50: float
    p95: float
    key_to_screen_p50: Optional[float] = None
    key_to_screen_p95: Optional[float] = None
    stages: Dict[str, Tuple[float, float]] = field(default_factory=dict)


@dataclass(frozen=True)
class FrameWindow:
    backend: str
    p50: float
    p95: float


@dataclass(frozen=True)
class BackendResult:
    presented: str
    runs: int
    keys: int
    unpainted: int
    p50: float
    p95: float
    input_to_paint_p50: Optional[float]
    input_to_paint_p95: Optional[float]
    key_to_screen_p50: Optional[float] = None
    key_to_screen_p95: Optional[float] = None


@dataclass(frozen=True)
class SdlRun:
    """One log of the SDL3 key-to-swap benchmark: its window, and each swap interval's rows as (p50, p95)."""

    window: Tuple[int, int]
    scale: float
    injector: str
    rows: Dict[int, Dict[str, Tuple[float, float]]]
    keys: Dict[int, Tuple[int, int, int]]


@dataclass(frozen=True)
class Arm:
    """One side of the comparison: a Swing backend, or one swap interval of one SDL3 injector."""

    name: str
    windows: Set[Tuple[int, int]]
    unsized_runs: int
    key_metric: str
    rows: Dict[str, Tuple[float, float]]
    steady: bool = False


@dataclass(frozen=True)
class SteadyRun:
    """One Swing run of steady typing: the measured keys' figures, and how many keys were painted of those typed."""

    backend: str
    window: Optional[Tuple[int, int]]
    painted: int
    typed: int
    keys: List[Dict[str, float]]


@dataclass(frozen=True)
class SizeCheck:
    matched: bool
    lines: List[str]


def parse_latency(line: str) -> Optional[LatencyWindow]:
    match = LATENCY.search(line)
    if not match:
        return None
    backend, presented, keys, unpainted, p50, p95, gap_p50, gap_p95 = match.groups()
    if int(keys) == 0:
        return None
    return LatencyWindow(
        backend,
        presented,
        int(keys),
        int(unpainted),
        float(p50),
        float(p95),
        None if gap_p50 is None else float(gap_p50),
        None if gap_p95 is None else float(gap_p95),
        {name: (float(low), float(high)) for name, low, high in STAGE.findall(line[match.start() :])},
    )


def parse_window(line: str) -> Optional[Tuple[str, Tuple[int, int]]]:
    match = WINDOW.search(line)
    if not match:
        return None
    backend, width, height = match.groups()
    return backend, (int(width), int(height))


def parse_sdl_log(lines: List[str]) -> Optional[SdlRun]:
    header = next((match for match in (SDL_HEADER.search(line) for line in lines) if match), None)
    if not header:
        return None
    width, height, scale, injector = header.groups()
    rows: Dict[int, Dict[str, Tuple[float, float]]] = defaultdict(dict)
    keys: Dict[int, Tuple[int, int, int]] = {}
    for line in lines:
        row = SDL_ROW.search(line)
        if row:
            interval, name, p50, p95 = row.groups()
            rows[int(interval)][name] = (float(p50), float(p95))
        counted = SDL_KEYS.search(line)
        if counted:
            interval, sent, shown, unpainted = counted.groups()
            keys[int(interval)] = (int(sent), int(shown), int(unpainted))
    return SdlRun((int(width), int(height)), float(scale), injector, dict(rows), keys)


def parse_key(line: str) -> Optional[Tuple[int, Dict[str, float]]]:
    match = KEY.search(line)
    if not match:
        return None
    values = {name: float(value) for name, value in KEY_VALUE.findall(match.group(2))}
    figures = {name: values[name] for name in RENDER_ROWS if name in values}
    figures["key"] = values["total"] + values["when_to_edt"]
    splits = [values[name] for name in ("render_layout", "render_draw", "render_flush", "render_hand_over") if name in values]
    if "render" in values and splits:
        figures["render_other"] = max(values["render"] - sum(splits), 0.0)
    return int(match.group(1)), figures


def parse_steady(lines: List[str]) -> Optional[SteadyRun]:
    marker = next((match for match in (STEADY.search(line) for line in lines) if match), None)
    if not marker:
        return None
    measured, warmup, flush = (int(count) for count in marker.groups()[1:])
    keys = [figures for _, figures in sorted((key for key in map(parse_key, lines) if key), key=lambda key: key[0])]
    return SteadyRun(
        backend=marker.group(1),
        window=next((sized[1] for sized in map(parse_window, lines) if sized), None),
        painted=len(keys),
        typed=warmup + measured + flush,
        keys=keys[warmup : warmup + measured],
    )


def nearest_rank(values: List[float], percentile: int) -> float:
    """The app's own percentile (`PhaseStats.of`), so that both arms' pools are read alike."""
    return sorted(values)[max(math.ceil(percentile * len(values) / 100), 1) - 1]


def mixed_script(runs: Dict[str, List[str]]) -> Dict[str, List[str]]:
    return {name: lines for name, lines in runs.items() if not any(STEADY.search(line) for line in lines)}


def parse_frame(line: str) -> Optional[FrameWindow]:
    match = FRAME.search(line)
    if not match:
        return None
    backend, p50, p95 = match.groups()
    return FrameWindow(backend, float(p50), float(p95))


def run_median(per_run: Dict[str, List[LatencyWindow]], value) -> Optional[float]:
    """Median over the runs of each run's median window, from the windows that report `value`; None if none do."""
    medians = []
    for run in per_run.values():
        values = [v for v in (value(w) for w in run) if v is not None]
        if values:
            medians.append(median(values))
    return median(medians) if medians else None


def summarise(runs: Dict[str, List[str]]) -> Dict[str, BackendResult]:
    latency: Dict[str, Dict[str, List[LatencyWindow]]] = defaultdict(lambda: defaultdict(list))
    frames: Dict[str, Dict[str, List[FrameWindow]]] = defaultdict(lambda: defaultdict(list))
    for name, lines in mixed_script(runs).items():
        for line in lines:
            window = parse_latency(line)
            if window:
                latency[window.backend][name].append(window)
            frame = parse_frame(line)
            if frame:
                frames[frame.backend][name].append(frame)
    result = {}
    for backend, per_run in latency.items():
        windows = [w for run in per_run.values() for w in run]
        frame_runs = frames.get(backend, {})
        result[backend] = BackendResult(
            presented=windows[0].presented,
            runs=len(per_run),
            keys=sum(w.keys for w in windows),
            unpainted=sum(w.unpainted for w in windows),
            p50=median(median(w.p50 for w in run) for run in per_run.values()),
            p95=median(median(w.p95 for w in run) for run in per_run.values()),
            input_to_paint_p50=(
                median(median(w.p50 for w in run) for run in frame_runs.values()) if frame_runs else None
            ),
            input_to_paint_p95=(
                median(median(w.p95 for w in run) for run in frame_runs.values()) if frame_runs else None
            ),
            key_to_screen_p50=run_median(per_run, lambda w: w.key_to_screen_p50),
            key_to_screen_p95=run_median(per_run, lambda w: w.key_to_screen_p95),
        )
    return result


def median_pair(pairs: List[Tuple[float, float]]) -> Tuple[float, float]:
    return median(low for low, _ in pairs), median(high for _, high in pairs)


def swing_arms(runs: Dict[str, List[str]]) -> List[Arm]:
    latency: Dict[str, Dict[str, List[LatencyWindow]]] = defaultdict(lambda: defaultdict(list))
    windows: Dict[str, Dict[str, Tuple[int, int]]] = defaultdict(dict)
    for name, lines in mixed_script(runs).items():
        for line in lines:
            window = parse_latency(line)
            if window:
                latency[window.backend][name].append(window)
            sized = parse_window(line)
            if sized:
                windows[sized[0]][name] = sized[1]
    arms = []
    for backend in sorted(latency):
        per_run = latency[backend]

        def reduced(stage: str) -> Optional[Tuple[float, float]]:
            p50 = run_median(per_run, lambda w: w.stages.get(stage, (None, None))[0])
            p95 = run_median(per_run, lambda w: w.stages.get(stage, (None, None))[1])
            return None if p50 is None or p95 is None else (p50, p95)

        rows = {stage: pair for stage in RENDER_ROWS for pair in [reduced(stage)] if pair}
        key = reduced("key_to_screen")
        if key:
            rows["key"] = key
        arms.append(
            Arm(
                name=f"swing {backend}",
                windows=set(windows[backend].values()),
                unsized_runs=sum(1 for run in per_run if run not in windows[backend]),
                key_metric="key_to_screen",
                rows=rows,
            )
        )
    return arms


def steady_arms(runs: Dict[str, List[str]]) -> List[Arm]:
    grouped: Dict[str, List[SteadyRun]] = defaultdict(list)
    for run in (parse_steady(lines) for lines in runs.values()):
        if run and run.keys:
            grouped[run.backend].append(run)

    def pooled(run: SteadyRun, name: str) -> Optional[Tuple[float, float]]:
        values = [key[name] for key in run.keys if name in key]
        return (nearest_rank(values, 50), nearest_rank(values, 95)) if values else None

    def reduced(of_backend: List[SteadyRun], name: str) -> Optional[Tuple[float, float]]:
        pairs = [pair for pair in (pooled(run, name) for run in of_backend) if pair]
        return median_pair(pairs) if pairs else None

    return [
        Arm(
            name=SDL_WINDOW if backend == "sdl3" else f"swing {backend} steady",
            windows={run.window for run in of_backend if run.window},
            unsized_runs=sum(1 for run in of_backend if not run.window),
            key_metric="key_to_screen",
            rows={name: pair for name in ("key",) + RENDER_ROWS for pair in [reduced(of_backend, name)] if pair},
            steady=True,
        )
        for backend, of_backend in sorted(grouped.items())
    ]


def sdl_arms(runs: Dict[str, List[str]]) -> List[Arm]:
    grouped: Dict[Tuple[str, int], List[SdlRun]] = defaultdict(list)
    for lines in runs.values():
        run = parse_sdl_log(lines)
        if run:
            for interval in run.rows:
                grouped[(run.injector, interval)].append(run)
    arms = []
    for injector, interval in sorted(grouped, key=lambda group: (group[0], -group[1])):
        logs = grouped[(injector, interval)]
        names = sorted({name for log in logs for name in log.rows[interval]})
        rows = {name: median_pair([log.rows[interval][name] for log in logs if name in log.rows[interval]]) for name in names}
        if "key_to_swap" in rows:
            rows["key"] = rows["key_to_swap"]
        arms.append(
            Arm(
                name=f"sdl3 {injector} swap={interval}",
                windows={log.window for log in logs},
                unsized_runs=0,
                key_metric="key_to_swap",
                rows=rows,
            )
        )
    return arms


def unusable(runs: Dict[str, List[str]]) -> List[str]:
    """Why a file's rows are not a full run at one size: an SDL3 log says so itself, a steady run by its key count."""
    short = [
        f"unusable: {name}: {run.painted} of {run.typed} typed keys were painted"
        for name, run in ((name, parse_steady(lines)) for name, lines in runs.items())
        if run and run.painted != run.typed
    ]
    return short + [
        f"unusable: {name}: {match.group(0)}"
        for name, lines in runs.items()
        for match in (SDL_UNUSABLE.search(line) for line in lines)
        if match
    ]


def arms(runs: Dict[str, List[str]]) -> List[Arm]:
    """Every arm the files hold, Swing backends first."""
    return swing_arms(runs) + steady_arms(runs) + sdl_arms(runs)


def same_size(one: Tuple[int, int], other: Tuple[int, int]) -> bool:
    return abs(one[0] - other[0]) <= SIZE_TOLERANCE_PX and abs(one[1] - other[1]) <= SIZE_TOLERANCE_PX


def size_check(found: List[Arm]) -> SizeCheck:
    """Whether every arm drew one window size, and the lines that say so or say which arm had which."""

    def sizes(arm: Arm) -> str:
        return ", ".join(f"{width}x{height}px" for width, height in sorted(arm.windows))

    unsized = [arm for arm in found if arm.unsized_runs > 0 or not arm.windows]
    if unsized:
        named = "; ".join(
            f"{arm.name} ({arm.unsized_runs} run(s) without a [WINDOW] line)" if arm.unsized_runs else arm.name
            for arm in unsized
        )
        return SizeCheck(
            False,
            [f"size_unknown: no window size was recorded for {named}; the arms are not compared"],
        )
    every = [size for arm in found for size in arm.windows]
    if all(same_size(every[0], size) for size in every):
        return SizeCheck(True, [f"window: {sizes(found[0])} on every arm ({', '.join(arm.name for arm in found)})"])
    named = "; ".join(f"{arm.name} {sizes(arm)}" for arm in found)
    return SizeCheck(False, [f"size_mismatch: {named}; the arms are not compared"])


def arm_rows(found: List[Arm]) -> List[str]:
    def cell(pair: Optional[Tuple[float, float]]) -> str:
        return f"{'-':>7} {'-':>7}" if pair is None else f"{pair[0]:>7.2f} {pair[1]:>7.2f}"

    width = max([len("arm")] + [len(arm.name) for arm in found])
    columns = ("key",) + RENDER_ROWS
    lines = [
        f"{'arm':<{width}} {'key is':<13} " + " ".join(f"{column:>15}" for column in columns),
    ]
    for arm in found:
        lines.append(
            f"{arm.name:<{width}} {arm.key_metric:<13} " + " ".join(cell(arm.rows.get(column)) for column in columns)
        )
    return lines


def comparison(found: List[Arm]) -> str:
    return "\n".join(["Arms side by side (ms, p50 then p95 of each)", *arm_rows(found), COMPARISON_NOTE])


def steady_comparison(found: List[Arm]) -> str:
    """The Swing arms typed as the SDL3 ones are, and how far each SDL3 arm's key latency is from each of them."""
    swing = [arm for arm in found if arm.steady and arm.name != SDL_WINDOW]
    sdl = [arm for arm in found if arm.key_metric == "key_to_swap" or arm.name == SDL_WINDOW]

    def change(arm: Arm, base: Arm) -> str:
        p50, p95 = (100 * (now / then - 1) for now, then in zip(arm.rows["key"], base.rows["key"]))
        return f"{arm.name} against {base.name}: p50 {p50:+.1f}%, p95 {p95:+.1f}%"

    changes = [change(arm, base) for base in swing for arm in sdl if "key" in arm.rows]
    return "\n".join(
        ["Steady typing only, the same in every arm (ms, p50 then p95 of each)", *arm_rows(swing + sdl), *changes, STEADY_NOTE]
    )


def table(result: Dict[str, BackendResult]) -> str:
    def cell(value: Optional[float]) -> str:
        return "-" if value is None else f"{value:.2f}"

    lines = [
        "Key to screen (ms; median of each run's windows, then median of runs)",
        f"{'backend':<12} {'presented':<20} {'runs':>4} {'keys':>6} {'unpainted':>9} "
        f"{'total p50':>10} {'p95':>8} {'key-to-screen p50':>18} {'p95':>8} {'input-to-paint p50':>19} {'p95':>8}",
    ]
    for backend in sorted(result):
        r = result[backend]
        lines.append(
            f"{backend:<12} {r.presented:<20} {r.runs:>4} {r.keys:>6} {r.unpainted:>9} "
            f"{cell(r.p50):>10} {cell(r.p95):>8} {cell(r.key_to_screen_p50):>18} {cell(r.key_to_screen_p95):>8} "
            f"{cell(r.input_to_paint_p50):>19} {cell(r.input_to_paint_p95):>8}"
        )
    lines.append(PRESENTED_NOTE)
    lines.append(GAP_NOTE)
    return "\n".join(lines)


def main(paths: List[str]) -> int:
    runs = {}
    for path in paths:
        with open(path, encoding="utf-8", errors="replace") as handle:
            runs[path] = handle.read().splitlines()
    result = summarise(runs)
    found = arms(runs)
    if not found:
        print("No tagged [LATENCY] summary with keystrokes in the given files.", file=sys.stderr)
        return 1
    if result:
        print(table(result))
        print()
    faults = unusable(runs)
    if faults:
        print("\n".join(faults + ["the arms are not compared"]))
        return 2
    swing_only_without_sizes = all(arm.name.startswith("swing ") and not arm.windows for arm in found)
    if swing_only_without_sizes:
        print("window: not recorded (run files from before bench-laptop.sh printed a [WINDOW] line)")
        return 0
    check = size_check(found)
    print("\n".join(check.lines))
    if not check.matched:
        return 2
    steady = any(arm.steady for arm in found)
    mixed = [arm for arm in found if not arm.steady]
    if not steady or any(arm.name.startswith("swing ") for arm in mixed):
        print()
        print(comparison(mixed))
    if steady:
        print()
        print(steady_comparison(found))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
