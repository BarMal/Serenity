#!/usr/bin/env bash
# sdl-app-abba.sh <Serenity.jar> <label>
#
# The application's two windows compared (#2380): the SDL3 one, natively on Wayland, against the Swing one through
# XWayland, with the same jar, document, window size, keys and typist. Each is launched three times, in alternating
# order, and typed the steady run of bench-laptop.sh (BENCH_STEADY); the table that compares them comes last. Unlike
# stage-a3.sh, whose SDL3 side is a benchmark, both sides here are the whole application, traced by the same stages. No
# pass bar is applied.
#
# It stops, saying STOPPED and why, when the two windows differ in size, another window has the focus, or a typed key was
# not painted. Go to an empty workspace in the first BENCH_START_DELAY seconds (15), so that both windows get the same
# tile.
#
# SDL3_LIB_DIR names the directory holding libSDL3.so.0. BENCH_JAVA is as in bench-laptop.sh. Needs wtype, xdotool, wmctrl
# and python3, a Wayland session with XWayland, and Hyprland or sway.

set -euo pipefail

JAR="${1:?Usage: sdl-app-abba.sh <Serenity.jar> <label>}"
LABEL="${2:?Usage: sdl-app-abba.sh <Serenity.jar> <label>}"
BENCH_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
RESULTS="$BENCH_DIR/bench-results"
ROUNDS=3

stop() {
  echo "STOPPED: $1" >&2
  exit 1
}

for tool in wtype xdotool wmctrl python3; do
  command -v "$tool" >/dev/null || stop "$tool is not on PATH"
done
[[ -f "$JAR" ]] || stop "no such jar: $JAR"
[[ -f "${SDL3_LIB_DIR:-}/libSDL3.so.0" ]] || stop "SDL3_LIB_DIR must name the directory holding libSDL3.so.0"
[[ -n "${WAYLAND_DISPLAY:-}" && -n "${DISPLAY:-}" ]] || stop "this needs a Wayland session with XWayland"
if [[ ! -f "$BENCH_DIR/lorem-bench.txt" ]]; then python3 "$BENCH_DIR/gen-lorem.py" >"$BENCH_DIR/lorem-bench.txt"; fi

echo "Go to an empty workspace now, then leave the keyboard and mouse alone (${BENCH_START_DELAY:-15}s)."
sleep "${BENCH_START_DELAY:-15}"

echo "=== Window size of the Swing window ==="
BENCH_SIZE_ONLY=1 BENCH_STEADY="" BENCH_WINDOW_PX="" bash "$BENCH_DIR/bench-laptop.sh" "$JAR" "$LABEL-size" skia ||
  stop "the Swing window did not come up"
SIZE="$(sed -nE 's/.*\[WINDOW\] arm=swing .*window=([0-9]+x[0-9]+)px.*/\1/p' "$RESULTS/$LABEL-size-run1.txt" | head -1)"
[[ -n "$SIZE" ]] || stop "the Swing window's size could not be read"

files=()
for ((round = 1; round <= ROUNDS; round++)); do
  # Each round runs the windows in the reverse order of the last, so that drift falls on both alike.
  if ((round % 2)); then order=(sdl3 skia); else order=(skia sdl3); fi
  for window in "${order[@]}"; do
    echo "=== Steady typing, round $round of $ROUNDS: $window, at ${SIZE}px ==="
    BENCH_WINDOW_PX="$SIZE" BENCH_WINDOW_STRICT=1 BENCH_STEADY=1 BENCH_SIZE_ONLY="" BENCH_RUNS=1 \
      bash "$BENCH_DIR/bench-laptop.sh" "$JAR" "$LABEL-$window-$round" "$window" ||
      stop "the $window run failed; see above. If the sizes differ, use an empty workspace; on Hyprland, xwayland:force_zero_scaling must be on, or X windows are scaled up from fewer pixels."
    files+=("$RESULTS/$LABEL-$window-$round-run1.txt")
  done
done

echo "=== The two windows compared ==="
python3 -I "$BENCH_DIR/key_to_screen_summary.py" "${files[@]}"
