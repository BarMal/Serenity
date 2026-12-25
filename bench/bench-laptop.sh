#!/usr/bin/env nix-shell
#!nix-shell -i bash -p xdotool wmctrl python3 xorg.xwininfo coreutils procps

# bench-laptop.sh <jar> <label> [skia|skia-raster|sdl3]
#
# sdl3 runs the app in its SDL3 window (--window-host=sdl3, #2380), natively on Wayland. The X tools cannot reach that
# window, so it takes only BENCH_STEADY=1 or BENCH_SIZE_ONLY=1, and Hyprland or sway says which window has the focus and
# how large it is. SDL3_LIB_DIR names the directory holding libSDL3.so.0. bench/sdl-app-abba.sh drives it.
#
# With a backend, the jar is launched with --renderer=<backend> and ui.render.latency_trace is on, so the run file keeps
# the tagged [LATENCY] summaries (key to screen) beside the [FRAME] lines; bench/key-to-screen-abba.sh drives it.
#
# BENCH_JAVA_OPTS is passed to the JVM as given (for instance "-Xlog:gc:file=/tmp/gc-%p.log:uptime
# -Dskiko.fps.longFrames.show=true -Dskiko.fps.longFrames.millis=20"); it is recorded in the conditions file. Each run's
# whole app log and stdout are kept beside its run file as <label>-run<N>.applog and .stdout. A JVM still alive after the
# quit key is thread-dumped (<label>-run<N>.threads), sent SIGTERM and, after BENCH_QUIT_GRACE seconds (15), SIGKILL.
#
# BENCH_JAVA names the JVM that runs the jar (default: `java` on PATH); it must be JDK 25 or newer, and the script
# stops before the first launch when it is not. BENCH_WINDOW_PX=WIDTHxHEIGHT asks the window manager for that window
# size in pixels before the input starts. Either way each run file gets a `[WINDOW] arm=swing ...` line with the size
# the window really had, which bench/key_to_screen_summary.py matches against the SDL3 arm's, and a `size_mismatch`
# line when it is not the size asked for. BENCH_WINDOW_STRICT=1 then stops the script, with status 3, before any input.
# BENCH_SIZE_ONLY=1 launches once, writes that line, types nothing and stops the app.
#
# BENCH_STEADY=1 replaces the input script with the SDL3 benchmark's (#2380): the same keys, typed by wtype at the same
# spacing, and one more to flush the last. The run file then holds every key's [LATENCY] line under a [STEADY] one, and
# the run fails unless every key was painted. BENCH_RUNS is the number of launches (3).
#
# Runs Serenity from <jar> with an isolated config, drives deterministic input,
# collects [FRAME] timing lines, and reports p50/p95 per phase.
# Runs BENCH_RUNS times (3); reports median across runs.
#
# Usage:
#   ./bench-laptop.sh /path/to/Serenity.jar A
#   ./bench-laptop.sh /path/to/Serenity.jar B
#   ./bench-laptop.sh /path/to/Serenity.jar C
#
# Results written to bench-results/<label>-runN.txt and bench-results/<label>-summary.txt
# Run from inside a nix-shell that provides: xdotool wmctrl python3

set -euo pipefail

JAR="${1:?Usage: bench-laptop.sh <jar> <label>}"
LABEL="${2:?Usage: bench-laptop.sh <jar> <label> [skia|skia-raster]}"
BACKEND="${3:-}"
case "$BACKEND" in
  ""|skia|skia-raster|sdl3) ;;
  *) echo "ERROR: backend must be skia, skia-raster or sdl3, not: $BACKEND" >&2; exit 1 ;;
esac
RENDERER_FLAG=()
SDL_OPTS=()
if [[ "$BACKEND" == sdl3 ]]; then
  RENDERER_FLAG=("--window-host=sdl3")
  SDL_OPTS=("--enable-native-access=ALL-UNNAMED" "-Dserenity.sdl3.library.path=${SDL3_LIB_DIR:-}")
  if [[ -z "${BENCH_STEADY:-}${BENCH_SIZE_ONLY:-}" ]]; then
    echo "ERROR: the sdl3 window needs BENCH_STEADY=1 or BENCH_SIZE_ONLY=1; the older script drives X windows" >&2; exit 1
  fi
  if [[ ! -f "${SDL3_LIB_DIR:-}/libSDL3.so.0" ]]; then
    echo "ERROR: SDL3_LIB_DIR must name the directory holding libSDL3.so.0" >&2; exit 1
  fi
elif [[ -n "$BACKEND" ]]; then
  RENDERER_FLAG=("--renderer=$BACKEND")
fi
BENCH_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
RESULTS_DIR="$BENCH_DIR/bench-results"
# shellcheck source=bench-lib.sh
source "$BENCH_DIR/bench-lib.sh"
LOREM_FILE="$BENCH_DIR/lorem-bench.txt"
mkdir -p "$RESULTS_DIR"

if [[ ! -f "$JAR" ]]; then
  echo "ERROR: jar not found: $JAR" >&2; exit 1
fi

if [[ ! -f "$LOREM_FILE" ]]; then
  echo "ERROR: lorem ipsum file not found: $LOREM_FILE" >&2
  echo "  Generate it with: python3 $BENCH_DIR/gen-lorem.py > $LOREM_FILE" >&2
  exit 1
fi

BENCH_JAVA="${BENCH_JAVA:-java}"
require_java "$BENCH_JAVA" 25 || exit 1

RUNS="${BENCH_RUNS:-3}"
if [[ ! "$RUNS" =~ ^[1-3]$ ]]; then echo "ERROR: BENCH_RUNS must be 1, 2 or 3, not: $RUNS" >&2; exit 1; fi
if [[ -n "${BENCH_STEADY:-}" ]] && ! command -v wtype >/dev/null; then
  echo "ERROR: BENCH_STEADY types with wtype, which is not on PATH" >&2; exit 1
fi

WRONG_SIZE=3
WINDOW_PX="${BENCH_WINDOW_PX:-}"
if [[ -n "$WINDOW_PX" && ! "$WINDOW_PX" =~ ^[1-9][0-9]*x[1-9][0-9]*$ ]]; then
  echo "ERROR: BENCH_WINDOW_PX must be WIDTHxHEIGHT in pixels (for instance 1480x1852), not: $WINDOW_PX" >&2
  exit 1
fi

# ---------- conditions (recorded once) ----------
record_conditions() {
  local out="$RESULTS_DIR/${LABEL}-conditions.txt"
  echo "=== Benchmark conditions ===" > "$out"
  echo "Label: $LABEL" >> "$out"
  echo "Jar: $JAR" >> "$out"
  echo "Date: $(date -u +%Y-%m-%dT%H:%M:%SZ)" >> "$out"
  echo "" >> "$out"
  echo "Java: $BENCH_JAVA" >> "$out"
  "$BENCH_JAVA" -version 2>&1 | head -3 >> "$out"
  echo "" >> "$out"
  echo "AC online: $(ac_online)" >> "$out"
  echo "CPU governor: $(cat /sys/devices/system/cpu/cpu0/cpufreq/scaling_governor 2>/dev/null || echo unknown)" >> "$out"
  echo "Load average: $(uptime)" >> "$out"
  echo "" >> "$out"
  echo "Java options: ${BENCH_JAVA_OPTS:-}" >> "$out"
  echo "Window size asked for: ${WINDOW_PX:-none}" >> "$out"
  echo "Display:" >> "$out"
  display_conditions >> "$out"
  cat "$out"
  echo ""
}

# collect_timings <app log> <run file>: copies the windowed timing lines.
collect_timings() {
  local log_file="$1" out="$2"
  echo "" >> "$out"
  echo "=== [FRAME] lines ===" >> "$out"
  grep "\[FRAME\]" "$log_file" >> "$out" 2>/dev/null || echo "(none)" >> "$out"

  echo "" >> "$out"
  echo "=== [LATENCY] summaries ===" >> "$out"
  grep "\[LATENCY\] summary" "$log_file" >> "$out" 2>/dev/null || echo "(none)" >> "$out"
  grep "\[RENDER\]" "$log_file" >> "$out" 2>/dev/null || true
}

# steady_segment <app pid> <window title> <app log> <run file>: types the SDL3 arm's keys and keeps what each cost.
steady_segment() {
  local pid="$1" title="$2" log_file="$3" out="$4" focused painted=0 i
  local typed=$((STEADY_WARMUP + STEADY_KEYS + 1))
  focused="$(focused_title || true)"
  if [[ -z "$focused" || "$focused" != "$title" ]]; then
    echo "ERROR: the focused window is '$focused', not '$title'; nothing was typed" | tee -a "$out"
    return 1
  fi
  echo "[$(date +%T)] Steady typing: $typed chars, one every ${STEADY_SPACING_MS}ms" | tee -a "$out"
  # The last key of a run may wait for a later event to be drawn (#2818), so one more follows it, as in the SDL3 arm.
  type_steadily "$(steady_text)x"
  # The app writes its [LATENCY] lines every 5 seconds.
  for ((i = 0; i < 30; i++)); do
    painted="$(grep -c '\[LATENCY\] seq=' "$log_file" || true)"
    if ((painted >= typed)) || ! app_alive "$pid"; then break; fi
    sleep 0.5
  done
  if ((painted != typed)); then
    echo "ERROR: $painted of $typed typed keys were painted; the run is not usable" | tee -a "$out"
    return 1
  fi
  {
    echo "[STEADY] backend=${BACKEND:-default} keys=$STEADY_KEYS warmup=$STEADY_WARMUP flush=1 spacing_ms=$STEADY_SPACING_MS driver=wtype"
    grep '\[LATENCY\] seq=' "$log_file"
  } >> "$out"
}

# sdl_window <app pid> <app log> <run file>: what a run does once the app has painted its SDL3 window.
sdl_window() {
  local pid="$1" log_file="$2" out="$3" title="" window_px i
  for ((i = 0; i < 20; i++)); do
    title="$(focused_title || true)"
    if [[ "$title" == *Serenity ]]; then break; fi
    sleep 0.5
  done
  if [[ "$title" != *Serenity ]]; then
    echo "ERROR: the focused window is '$title', not Serenity's; nothing was typed" | tee -a "$out"
    return 1
  fi
  echo "Settling 10s..." | tee -a "$out"
  sleep 10
  window_px="$(focused_window_px || true)"
  window_report "$BACKEND" "$window_px" "$WINDOW_PX" | tee -a "$out"
  if [[ -n "${BENCH_SIZE_ONLY:-}" ]]; then return 0; fi
  if [[ -n "${BENCH_WINDOW_STRICT:-}" && -n "$WINDOW_PX" ]] && ! same_window_px "$window_px" "$WINDOW_PX"; then
    return "$WRONG_SIZE"
  fi
  steady_segment "$pid" "$title" "$log_file" "$out"
}

# ---------- single run ----------
run_once() {
  local run_n="$1"
  local out="$RESULTS_DIR/${LABEL}-run${run_n}.txt"
  local bench_home
  bench_home="$(mktemp -d /tmp/serenity-bench-XXXXXX)"
  trap "keep_run_artifacts '$bench_home' '$RESULTS_DIR' '$LABEL' '$run_n'; rm -rf '$bench_home'" RETURN

  # Seed isolated config
  mkdir -p "$bench_home/.serenity"
  cat > "$bench_home/.serenity/config.conf" <<'CFG'
config.version = 1
ui.render.frame_timing = true
ui.render.latency_trace = true
editor.word_wrap = true
CFG

  local log_file=""

  echo "--- Run $run_n: load average before: $(uptime | awk -F'load average:' '{print $2}')" | tee "$out"

  # Launch Serenity
  "$BENCH_JAVA" ${BENCH_JAVA_OPTS:-} "${SDL_OPTS[@]}" -Duser.home="$bench_home" -jar "$JAR" --gui "${RENDERER_FLAG[@]}" "$LOREM_FILE" \
    > "$bench_home/stdout.log" 2>&1 &
  local serenity_pid=$!
  echo "Launched PID $serenity_pid" | tee -a "$out"

  # Wait for initial render (up to 60s)
  local started=false
  local t0
  t0=$(date +%s)
  for i in $(seq 1 120); do
    sleep 0.5
    log_file="$(find_app_log "$bench_home" || true)"
    if [[ -n "$log_file" ]] && grep -q "Initial render completed" "$log_file" 2>/dev/null; then
      local t1
      t1=$(date +%s)
      echo "Initial render completed in $(( t1 - t0 ))s" | tee -a "$out"
      started=true
      break
    fi
    if ! kill -0 "$serenity_pid" 2>/dev/null; then
      echo "ERROR: Serenity exited before initial render" | tee -a "$out"
      cat "$bench_home/stdout.log" >> "$out" 2>/dev/null || true
      return 1
    fi
  done
  if ! $started; then
    echo "ERROR: timed out waiting for initial render" | tee -a "$out"
    stop_app "$serenity_pid" "$RESULTS_DIR" "$LABEL" "$run_n"
    return 1
  fi

  if [[ "$BACKEND" == sdl3 ]]; then
    local sdl=0
    sdl_window "$serenity_pid" "$log_file" "$out" || sdl=$?
    stop_app "$serenity_pid" "$RESULTS_DIR" "$LABEL" "$run_n"
    if (( sdl == 0 )) && [[ -z "${BENCH_SIZE_ONLY:-}" ]]; then collect_timings "$log_file" "$out"; fi
    return "$sdl"
  fi

  # The editor's window, not one of the JVM's internal ones (see app_window)
  local win_id=""
  for i in $(seq 1 30); do
    win_id=$(app_window "$serenity_pid" || true)
    [[ -n "$win_id" ]] && break
    sleep 0.5
  done
  if [[ -z "$win_id" ]]; then
    echo "ERROR: could not find Serenity window" | tee -a "$out"
    stop_app "$serenity_pid" "$RESULTS_DIR" "$LABEL" "$run_n"
    return 1
  fi
  local win_hex
  win_hex=$(printf '0x%08x' "$win_id")
  echo "Window ID: $win_id ($win_hex $(xdotool getwindowname "$win_id" 2>/dev/null))" | tee -a "$out"

  # Raise and focus via wmctrl (more reliable under Hyprland/XWayland)
  wmctrl -i -a "$win_hex" 2>/dev/null || true
  sleep 0.5

  # Click the centre of the window to land keyboard focus in the text area
  local geom wx wy ww wh cx cy
  geom=$(xdotool getwindowgeometry "$win_id" 2>/dev/null || true)
  if [[ -n "$WINDOW_PX" ]] && ! same_window_px "$(window_px_of_geometry "$geom")" "$WINDOW_PX"; then
    xdotool windowsize "$win_id" "${WINDOW_PX%x*}" "${WINDOW_PX#*x}" 2>/dev/null || true
    sleep 1
    geom=$(xdotool getwindowgeometry "$win_id" 2>/dev/null || true)
  fi
  local window_px
  window_px="$(window_px_of_geometry "$geom")"
  window_report "$BACKEND" "$window_px" "$WINDOW_PX" | tee -a "$out"
  if [[ -n "${BENCH_SIZE_ONLY:-}" ]]; then
    stop_app "$serenity_pid" "$RESULTS_DIR" "$LABEL" "$run_n"
    return 0
  fi
  if [[ -n "${BENCH_WINDOW_STRICT:-}" && -n "$WINDOW_PX" ]] && ! same_window_px "$window_px" "$WINDOW_PX"; then
    stop_app "$serenity_pid" "$RESULTS_DIR" "$LABEL" "$run_n"
    return "$WRONG_SIZE"
  fi
  wx=$(echo "$geom" | awk '/Position/{split($2,a,","); print a[1]+0}')
  wy=$(echo "$geom" | awk '/Position/{split($2,a,","); print a[2]+0}')
  ww=$(echo "$geom" | awk '/Geometry/{split($2,a,"x"); print a[1]+0}')
  wh=$(echo "$geom" | awk '/Geometry/{split($2,a,"x"); print a[2]+0}')
  cx=$(( ${wx:-0} + ${ww:-800} / 2 ))
  cy=$(( ${wy:-0} + ${wh:-600} / 2 ))
  echo "  click at ($cx,$cy) geom ${ww}x${wh}+${wx}+${wy}" | tee -a "$out"
  xdotool mousemove "$cx" "$cy"
  sleep 0.1
  xdotool click 1
  sleep 0.5

  # 10s settle
  echo "Settling 10s..." | tee -a "$out"
  sleep 10

  if [[ -n "${BENCH_STEADY:-}" ]]; then
    local steady=0
    steady_segment "$serenity_pid" "$(xdotool getwindowname "$win_id" 2>/dev/null || true)" "$log_file" "$out" || steady=1
    stop_app "$serenity_pid" "$RESULTS_DIR" "$LABEL" "$run_n"
    if (( steady == 0 )); then collect_timings "$log_file" "$out"; fi
    return "$steady"
  fi

  # (a) 400 chars; `xdotool type --delay 100` spaces them 50ms apart, so about 20 a second. Kept: history compares by it.
  echo "[$(date +%T)] Segment a: 400 chars at about 20/s" | tee -a "$out"
  local typed400="Lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor incididunt ut labore et dolore magna aliqua Ut enim ad minim veniam quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat Duis aute irure dolor in reprehenderit in voluptate velit esse cillum dolore eu fugiat nulla pariatur Excepteur sint occaecat cupidatat non proident sunt in culpa qui officia deserunt mollit anim id est"
  xdotool type --clearmodifiers --delay 100 "$typed400"

  # (b) 200 chars burst
  echo "[$(date +%T)] Segment b: 200 chars burst" | tee -a "$out"
  local burst200="laboris nisi ut aliquip commodo consequat duis aute irure dolor in reprehenderit voluptate velit esse cillum dolore eu fugiat pariatur sint occaecat cupidatat"
  xdotool type --clearmodifiers --delay 5 "$burst200"

  # (c) 20x PageDown then 20x PageUp
  echo "[$(date +%T)] Segment c: 20x PgDn + 20x PgUp" | tee -a "$out"
  for i in $(seq 1 20); do xdotool key --clearmodifiers Next; sleep 0.1; done
  for i in $(seq 1 20); do xdotool key --clearmodifiers Prior; sleep 0.1; done

  # (d) 30 wheel scroll steps down
  echo "[$(date +%T)] Segment d: 30 wheel down" | tee -a "$out"
  for i in $(seq 1 30); do xdotool click 5; sleep 0.08; done

  # (e) 50x Down/Up arrows
  echo "[$(date +%T)] Segment e: 50x Down/Up" | tee -a "$out"
  for i in $(seq 1 50); do xdotool key --clearmodifiers Down; sleep 0.05; done
  for i in $(seq 1 50); do xdotool key --clearmodifiers Up; sleep 0.05; done

  # Wait for final FRAME window then quit
  echo "[$(date +%T)] Input done; waiting 8s for final FRAME window..." | tee -a "$out"
  sleep 8

  echo "[$(date +%T)] Quitting" | tee -a "$out"
  # XSendEvent, which a Java window may ignore. The run types text first, so a quit that does arrive raises the
  # unsaved-changes modal rather than quitting, and it is the SIGTERM below that ends the app (#2507).
  echo "Quit key: xdotool key --window $win_id ctrl+q (sent as an X event to the window)" | tee -a "$out"
  xdotool key --window "$win_id" ctrl+q 2>/dev/null || true
  sleep 2
  stop_app "$serenity_pid" "$RESULTS_DIR" "$LABEL" "$run_n"

  log_file="$(find_app_log "$bench_home" || echo /dev/null)"
  echo "Unsaved-changes modal lines ([STATE MODAL]) in the app log: $(grep -c 'STATE MODAL' "$log_file" 2>/dev/null || true)" |
    tee -a "$out"
  hang_prefix="$RESULTS_DIR/${LABEL}-run${run_n}-hang"
  if grep -q "after SIGTERM" "$RESULTS_DIR/${LABEL}-run${run_n}.threads" 2>/dev/null; then
    cp "$bench_home/stdout.log" "$hang_prefix.stdout.log" 2>/dev/null || true
    cp "$log_file" "$hang_prefix.app.log" 2>/dev/null || true
    echo "HUNG: still alive after SIGTERM; killed. Threads: $RESULTS_DIR/${LABEL}-run${run_n}.threads, logs: $hang_prefix.stdout.log and $hang_prefix.app.log" |
      tee -a "$out"
  fi

  collect_timings "$log_file" "$out"

  echo "" >> "$out"
  echo "=== Startup log ===" >> "$out"
  grep -E "Initial render|ERROR|WARN|started|startup" "$log_file" 2>/dev/null | head -20 >> "$out" || true

  echo "Run $run_n complete -> $out"
}

# ---------- main ----------
echo "=== bench-laptop.sh: label=$LABEL jar=$JAR ==="
echo ""
record_conditions

for ((run = 1; run <= RUNS; run++)); do
  echo ""
  echo "=== Starting run $run/$RUNS ==="
  status=0
  run_once "$run" || status=$?
  if (( status == WRONG_SIZE )); then
    echo "Stopping: the window is not the size asked for (BENCH_WINDOW_STRICT)." >&2
    exit "$WRONG_SIZE"
  fi
  if (( status != 0 )); then echo "Run $run failed, continuing..."; fi
  if [[ -n "${BENCH_SIZE_ONLY:-}" ]]; then exit "$status"; fi
  # Brief pause between runs to let system settle
  sleep "${BENCH_RUN_PAUSE:-5}"
done

echo ""
echo "=== Computing stats ==="
compute_stats "$RESULTS_DIR" "$LABEL"
