#!/usr/bin/env bash
# stage-a3.sh <Serenity.jar> <serenity-perf.jar> <label>
#
# The SDL3 key-to-swap comparison (#2380, Stage A3) in one command: the SDL3 arm typed by the compositor at vsync on and
# off and the Swing arm typed the same way, three times each in alternating order; then the Swing arm's older mixed
# script (key-to-screen-abba.sh), for comparison with earlier runs. All of it is at one window size, and the tables that
# compare the arms come last. No pass bar is applied here.
#
# A diagnostic: Stage A is judged on the whole application, by bench/sdl-app-abba.sh (owner decision, #2618 comment
# 8096414696).
#
# It stops, saying STOPPED and why, as soon as something would make the numbers useless: the two arms' windows differ
# (checked before any key is typed), the benchmark is not the focused window, a typed key was lost, or a window changed
# size. The windows open on whatever workspace is showing, so BENCH_START_DELAY seconds (15) are left to go to an empty
# one; both arms then get the same tile.
#
# SDL3_LIB_DIR names the directory holding libSDL3.so.0. BENCH_JAVA is as in bench-laptop.sh. Needs wtype, xdotool, wmctrl
# and python3, a Wayland session with XWayland, and Hyprland or sway to ask which window has the focus.
#
# The SDL3 arm types into its own prose with its own code font unless SDL3_DOCUMENT names a file to type into and
# SDL3_FONT a code font as FAMILY:SIZE, for typing what an in-app run typed into. SDL3_STARTUP_WARMUP=off leaves out
# the app's startup warm-up it runs before the first key, for comparison with runs made before it.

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
KEYS=$((STEADY_WARMUP + STEADY_KEYS))
ROUNDS=3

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
  local sdl_typing=()
  if [[ -n "${SDL3_DOCUMENT:-}" ]]; then sdl_typing+=("-Dserenity.sdl3.keys.document=$SDL3_DOCUMENT"); fi
  if [[ -n "${SDL3_FONT:-}" ]]; then sdl_typing+=("-Dserenity.sdl3.keys.font=$SDL3_FONT"); fi
  "$BENCH_JAVA" --enable-native-access=ALL-UNNAMED -Dserenity.sdl3.library.path="$SDL3_LIB_DIR" \
    -Dserenity.sdl3.driver=wayland -Dserenity.sdl3.window=granted -Dserenity.sdl3.keys.driver=compositor \
    -Dserenity.sdl3.keys="$STEADY_KEYS" -Dserenity.sdl3.keys.warmup="$STEADY_WARMUP" -Dserenity.sdl3.swap="$swap" \
    "${sdl_typing[@]}" -Dserenity.sdl3.keys.startup_warmup="${SDL3_STARTUP_WARMUP:-on}" \
    -cp "$PERF_JAR" com.serenity.perf.SdlKeyToSwapBenchmark >"$log" 2>&1 &
  sdl_pid=$!
  wait_for 120 grep -q "waiting for $KEYS typed characters" "$log" || stop "the SDL3 window did not come up; see $log"
  window="$(sed -nE 's/.*\[sdl3-key\] header .*window=([0-9]+x[0-9]+)px.*/\1/p' "$log" | head -1)"
  same_window_px "$window" "$SIZE" ||
    stop "size_mismatch: the SDL3 window is ${window:-unknown}px and the Swing one ${SIZE}px. Use an empty workspace, with nothing else tiled on it; on Hyprland, xwayland:force_zero_scaling must be on, or X windows are scaled up from fewer pixels."
  sleep 2
  title="$(focused_title)" || stop "cannot ask the compositor which window has the focus"
  [[ "$title" == "$WINDOW_TITLE"* ]] || stop "the focused window is '$title', not the benchmark"
  type_steadily "$(steady_text)"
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

# swing_steady <backend> <round>
swing_steady() {
  BENCH_WINDOW_PX="$SIZE" BENCH_WINDOW_STRICT=1 BENCH_STEADY=1 BENCH_RUNS=1 \
    bash "$BENCH_DIR/bench-laptop.sh" "$APP_JAR" "$LABEL-steady-$1-$2" "$1" || stop "the steady Swing run failed; see above"
}

steady_files=()
for ((round = 1; round <= ROUNDS; round++)); do
  # Each round runs the arms in the reverse order of the last, so that drift falls on all of them alike.
  if ((round % 2)); then order=(1 0 skia skia-raster); else order=(skia-raster skia 0 1); fi
  for arm in "${order[@]}"; do
    echo "=== Steady typing, round $round of $ROUNDS: ${arm/#[01]/SDL3 at swap interval $arm}, at ${SIZE}px ==="
    case "$arm" in
      0 | 1)
        file="$RESULTS/$LABEL-sdl3-swap$arm-$round.log"
        sdl_arm "$arm" "$file"
        ;;
      *)
        file="$RESULTS/$LABEL-steady-$arm-$round-run1.txt"
        swing_steady "$arm" "$round"
        ;;
    esac
    steady_files+=("$file")
  done
done

echo "=== Swing arm, the older mixed script, at ${SIZE}px (12 runs of the app) ==="
BENCH_WINDOW_PX="$SIZE" BENCH_WINDOW_STRICT=1 \
  BENCH_SDL3_LOGS="${steady_files[*]}" \
  bash "$BENCH_DIR/key-to-screen-abba.sh" "$APP_JAR" "$LABEL-swing" || stop "the Swing arm or the comparison failed; see above"
