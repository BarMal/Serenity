#!/usr/bin/env bash
# stage-a3.sh <Serenity.jar> <serenity-perf.jar> <label>
#
# The SDL3 key-to-swap comparison (#2380, Stage A3) in one command: the SDL3 arm typed by the compositor at vsync on and
# off, then the Swing arm, all at one window size, then the table that compares them. No pass bar is applied here.
#
# It stops, saying STOPPED and why, as soon as something would make the numbers useless: the two arms' windows differ
# (checked before any key is typed), the benchmark is not the focused window, a typed key was lost, or a window changed
# size. The windows open on whatever workspace is showing, so BENCH_START_DELAY seconds (15) are left to go to an empty
# one; both arms then get the same tile.
#
# SDL3_LIB_DIR names the directory holding libSDL3.so.0. BENCH_JAVA is as in bench-laptop.sh. Needs wtype, xdotool, wmctrl
# and python3, a Wayland session with XWayland, and Hyprland or sway to ask which window has the focus.

set -euo pipefail

APP_JAR="${1:?Usage: stage-a3.sh <Serenity.jar> <serenity-perf.jar> <label>}"
PERF_JAR="${2:?Usage: stage-a3.sh <Serenity.jar> <serenity-perf.jar> <label>}"
LABEL="${3:?Usage: stage-a3.sh <Serenity.jar> <serenity-perf.jar> <label>}"
BENCH_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
RESULTS="$BENCH_DIR/bench-results"
# shellcheck source=bench-lib.sh
source "$BENCH_DIR/bench-lib.sh"

BENCH_JAVA="${BENCH_JAVA:-java}"
WINDOW_TITLE="Serenity render benchmark"
KEYS=240 # the benchmark's 40 warm-up keys and 200 measured ones

sdl_pid=""
stop() {
  echo "STOPPED: $1" >&2
  exit 1
}
trap 'if [[ -n "$sdl_pid" ]]; then kill "$sdl_pid" 2>/dev/null || true; fi' EXIT

for tool in wtype xdotool wmctrl python3; do
  command -v "$tool" >/dev/null || stop "$tool is not on PATH"
done
[[ -f "$APP_JAR" ]] || stop "no such jar: $APP_JAR"
[[ -f "$PERF_JAR" ]] || stop "no such jar: $PERF_JAR"
[[ -f "${SDL3_LIB_DIR:-}/libSDL3.so.0" ]] || stop "SDL3_LIB_DIR must name the directory holding libSDL3.so.0"
[[ -n "${WAYLAND_DISPLAY:-}" && -n "${DISPLAY:-}" ]] || stop "this needs a Wayland session with XWayland"
require_java "$BENCH_JAVA" 25 || stop "no JDK 25"
if [[ ! -f "$BENCH_DIR/lorem-bench.txt" ]]; then python3 "$BENCH_DIR/gen-lorem.py" >"$BENCH_DIR/lorem-bench.txt"; fi
mkdir -p "$RESULTS"

# wait_for <seconds> <command...>: succeeds once the command does, fails when the time is up or the SDL3 benchmark ends.
wait_for() {
  local tenths=$(($1 * 10)) i
  shift
  for ((i = 0; i < tenths; i++)); do
    if "$@"; then return 0; fi
    if ! app_alive "$sdl_pid"; then "$@"; return; fi
    sleep 0.1
  done
  return 1
}
sdl_ended() { ! app_alive "$sdl_pid"; }

# sdl_arm <swap interval> <log>: types one run into the SDL3 benchmark, if its window is the Swing arm's size.
sdl_arm() {
  local swap="$1" log="$2" window title fault
  "$BENCH_JAVA" --enable-native-access=ALL-UNNAMED -Dserenity.sdl3.library.path="$SDL3_LIB_DIR" \
    -Dserenity.sdl3.driver=wayland -Dserenity.sdl3.window=granted -Dserenity.sdl3.keys.driver=compositor \
    -Dserenity.sdl3.swap="$swap" -cp "$PERF_JAR" com.serenity.perf.SdlKeyToSwapBenchmark >"$log" 2>&1 &
  sdl_pid=$!
  wait_for 120 grep -q "waiting for $KEYS typed characters" "$log" || stop "the SDL3 window did not come up; see $log"
  window="$(sed -nE 's/.*\[sdl3-key\] header .*window=([0-9]+x[0-9]+)px.*/\1/p' "$log" | head -1)"
  same_window_px "$window" "$SIZE" ||
    stop "size_mismatch: the SDL3 window is ${window:-unknown}px and the Swing one ${SIZE}px. Use an empty workspace, with nothing else tiled on it; on Hyprland, xwayland:force_zero_scaling must be on, or X windows are scaled up from fewer pixels."
  sleep 2
  title="$(focused_title)" || stop "cannot ask the compositor which window has the focus"
  [[ "$title" == "$WINDOW_TITLE"* ]] || stop "the focused window is '$title', not the benchmark"
  # The pause lets the benchmark see wtype's keyboard before its first key, which is lost otherwise.
  wtype -s 1000 -d 100 -- "$(python3 -c "print(('the quick brown fox jumps over the lazy dog ' * 6)[:$KEYS])")"
  wait_for 120 sdl_ended || stop "the SDL3 benchmark did not finish; see $log"
  sdl_pid=""
  fault="$(grep -E '\[sdl3-key\] (swap_interval=[0-9]+ )?(keys_lost|size_changed|failed):' "$log" || true)"
  if [[ -n "$fault" ]]; then stop "the SDL3 run is not usable: $fault"; fi
  grep -q "swap_interval=$swap key_to_swap" "$log" || stop "the SDL3 run printed no key_to_swap row; see $log"
  grep '\[sdl3-key\]' "$log" | grep -v ' note: '
}

echo "Go to an empty workspace now, then leave the keyboard and mouse alone (${BENCH_START_DELAY:-15}s)."
sleep "${BENCH_START_DELAY:-15}"

echo "=== Window size of the Swing arm ==="
BENCH_SIZE_ONLY=1 BENCH_WINDOW_PX="" bash "$BENCH_DIR/bench-laptop.sh" "$APP_JAR" "$LABEL-size" skia ||
  stop "the Swing window did not come up"
SIZE="$(sed -nE 's/.*\[WINDOW\] arm=swing .*window=([0-9]+x[0-9]+)px.*/\1/p' "$RESULTS/$LABEL-size-run1.txt" | head -1)"
[[ -n "$SIZE" ]] || stop "the Swing window's size could not be read"

for swap in 1 0; do
  echo "=== SDL3 arm, swap interval $swap, at ${SIZE}px ==="
  sdl_arm "$swap" "$RESULTS/$LABEL-sdl3-swap$swap.log"
done

echo "=== Swing arm at ${SIZE}px (12 runs of the app) ==="
BENCH_WINDOW_PX="$SIZE" BENCH_WINDOW_STRICT=1 \
  BENCH_SDL3_LOGS="$RESULTS/$LABEL-sdl3-swap1.log $RESULTS/$LABEL-sdl3-swap0.log" \
  bash "$BENCH_DIR/key-to-screen-abba.sh" "$APP_JAR" "$LABEL-swing" || stop "the Swing arm or the comparison failed; see above"
