#!/usr/bin/env bash
# Helpers bench-laptop.sh sources. They live apart so scripts/test_bench_laptop.py can source them too.

# The app's log under a home directory: it writes to $HOME/.local/state/serenity now and used to write to
# $HOME/.serenity. Prints the first that exists, and fails when neither does.
find_app_log() {
  local home="$1" candidate
  for candidate in "$home/.local/state/serenity/serenity.log" "$home/.serenity/serenity.log"; do
    if [[ -f "$candidate" ]]; then echo "$candidate"; return 0; fi
  done
  return 1
}

# keep_run_artifacts <home> <results dir> <label> <run>: copies a run's whole app log and its stdout/stderr to
# <label>-run<N>.applog and .stdout beside the run file, which keeps only the [FRAME] and [LATENCY] summary lines.
# Skiko's own reports (skiko.fps.*) and any -Xlog output sent to stdout are only ever in these. Succeeds when a run
# wrote neither, so it is safe to call from a launch that died.
keep_run_artifacts() {
  local home="$1" results_dir="$2" label="$3" run="$4" log
  log="$(find_app_log "$home" || true)"
  if [[ -n "$log" ]]; then cp "$log" "$results_dir/$label-run$run.applog"; fi
  if [[ -f "$home/stdout.log" ]]; then cp "$home/stdout.log" "$results_dir/$label-run$run.stdout"; fi
  return 0
}

# A thread dump of <pid> appended to <file> under <heading>: jcmd's (BENCH_JCMD, default jcmd), which is bounded to 20 s
# because attaching to a wedged JVM can itself hang, and SIGQUIT, which makes a JVM print its dump to its own stdout
# (the run's .stdout). Either may be missing; neither can fail the caller.
dump_threads() {
  local pid="$1" file="$2" heading="$3" jcmd="${BENCH_JCMD:-jcmd}"
  echo "=== $heading ($(date +%T)) ===" >> "$file"
  if command -v "$jcmd" &>/dev/null; then timeout 20 "$jcmd" "$pid" Thread.print >> "$file" 2>&1 || true; fi
  kill -QUIT "$pid" 2>/dev/null || true
  return 0
}

# stop_app <pid> <results dir> <label> <run>: ends a JVM that is still alive after the quit key. A JVM that went away
# on its own is left alone. One still there gets a thread dump (the state the quit hung in), SIGTERM, up to
# BENCH_QUIT_GRACE seconds (default 15) to go, and if it ignores that a second dump (the state of a hung shutdown) and
# SIGKILL. Without the bound a JVM that logs "Quitting" and never exits blocks the whole batch on `wait`. The dumps are
# in <label>-run<N>.threads.
# Whether <pid> is a running process: `kill -0` alone also says yes for a zombie, a child that has exited and not yet
# been waited for.
app_alive() {
  kill -0 "$1" 2>/dev/null && [[ "$(ps -o stat= -p "$1" 2>/dev/null)" != Z* ]]
}

stop_app() {
  local pid="$1" results_dir="$2" label="$3" run="$4" grace="${BENCH_QUIT_GRACE:-15}" waited=0
  local dumps="$results_dir/$label-run$run.threads"
  if app_alive "$pid"; then
    dump_threads "$pid" "$dumps" "after the quit key"
    kill "$pid" 2>/dev/null || true
    while app_alive "$pid" && (( waited < grace )); do sleep 1; waited=$((waited + 1)); done
    if app_alive "$pid"; then
      echo "WARNING: pid $pid still alive $grace s after SIGTERM; saving a thread dump to $dumps, then SIGKILL" >&2
      dump_threads "$pid" "$dumps" "after SIGTERM"
      kill -KILL "$pid" 2>/dev/null || true
    fi
  fi
  wait "$pid" 2>/dev/null || true
  return 0
}

# The display facts a key-to-screen run depends on: each monitor's mode with its refresh rate and scale (hyprctl), and
# the GPU the OpenGL path runs on (glxinfo). Prints nothing for a tool that is not installed.
display_conditions() {
  if command -v hyprctl &>/dev/null; then
    hyprctl monitors 2>/dev/null | grep -E "Monitor|@|scale" || true
  fi
  if command -v glxinfo &>/dev/null; then
    glxinfo -B 2>/dev/null | grep -E "renderer string|OpenGL version" || true
  fi
  return 0
}

# The major version of the JDK behind <java>, from the first line of `-version` that names one (a JVM prints any
# "Picked up JAVA_TOOL_OPTIONS" line before it). Prints nothing when <java> does not run.
java_major() {
  "$1" -version 2>&1 | sed -nE 's/^(openjdk|java)( version)? "?([0-9]+).*/\3/p' | head -1
}

# require_java <java> <major>: fails, saying how to name another JVM, unless <java> is JDK <major> or newer. The app
# jar needs JDK 25; under an older `java` every launch only times out waiting for the first render.
require_java() {
  local java="$1" needed="$2" found
  found="$(java_major "$java" 2>/dev/null || true)"
  if [[ -n "$found" ]] && (( found >= needed )); then return 0; fi
  echo "ERROR: $java is ${found:+JDK $found}${found:-not a runnable JVM}; the jar needs JDK $needed or newer." >&2
  echo "  Name one with BENCH_JAVA=/path/to/jdk-$needed/bin/java (see bench/README.md, \"Which JDK launches the jar\")." >&2
  return 1
}

# The WIDTHxHEIGHT in the output of `xdotool getwindowgeometry`: the X window's pixels, which is what the JVM draws.
# Prints nothing when there is no Geometry line.
window_px_of_geometry() {
  awk '/Geometry:/ { print $2; exit }' <<<"$1"
}

# Reads "<id> <WIDTH>x<HEIGHT>" lines and prints the id of the largest window; fails when none has a size.
largest_window() {
  awk '$2 ~ /^[0-9]+x[0-9]+$/ { split($2, size, "x"); area = size[1] * size[2]; if (area > best) { best = area; id = $1 } }
       END { if (id == "") exit 1; print id }'
}

# app_window <pid>: the editor's window, the largest X window <pid> owns. `xdotool search --pid P --name N` matches
# either criterion, not both, and the JVM owns small internal windows too, so the first match can be a 10x10 window
# that clicks, keys and wheel steps never reach.
app_window() {
  local window
  for window in $(xdotool search --pid "$1" 2>/dev/null); do
    echo "$window $(window_px_of_geometry "$(xdotool getwindowgeometry "$window" 2>/dev/null)")"
  done | largest_window
}

# Whether two WIDTHxHEIGHT sizes agree to within a pixel each way, the allowance the SDL3 benchmark's own size check
# and bench/key_to_screen_summary.py use.
same_window_px() {
  local size pattern='^([0-9]+)x([0-9]+)$' w1 h1 w2 h2
  for size in "$1" "$2"; do [[ "$size" =~ $pattern ]] || return 1; done
  [[ "$1" =~ $pattern ]]; w1="${BASH_REMATCH[1]}"; h1="${BASH_REMATCH[2]}"
  [[ "$2" =~ $pattern ]]; w2="${BASH_REMATCH[1]}"; h2="${BASH_REMATCH[2]}"
  (( w1 - w2 <= 1 && w2 - w1 <= 1 && h1 - h2 <= 1 && h2 - h1 <= 1 ))
}

# window_report <backend> <actual WIDTHxHEIGHT or empty> <asked WIDTHxHEIGHT or empty>: the [WINDOW] line
# bench/key_to_screen_summary.py matches the arms' sizes by, and a size_mismatch line when a size was asked for and
# the window has another. The SDL3 window is not an X window, so its size comes from the compositor.
window_report() {
  local backend="${1:-default}" actual="$2" asked="$3" arm=swing source=xdotool
  if [[ "$backend" == sdl3 ]]; then arm=app source=compositor; fi
  if [[ -z "$actual" ]]; then
    echo "[WINDOW] arm=$arm backend=$backend window=unknown source=$source"
    return 0
  fi
  echo "[WINDOW] arm=$arm backend=$backend window=${actual}px source=$source"
  if [[ -n "$asked" ]] && ! same_window_px "$actual" "$asked"; then
    echo "size_mismatch: window is ${actual}px, ${asked}px was asked for; the window manager kept its own size (on a tiling one, float the window or ask for the size its tile has)"
  fi
  return 0
}

# Whether the machine is on AC power, from whichever AC* supply reports it (AC, AC0, ACAD, ...).
ac_online() {
  local dir="${BENCH_POWER_SUPPLY_DIR:-/sys/class/power_supply}" supply
  for supply in "$dir"/AC*/online; do
    if [[ -r "$supply" ]]; then cat "$supply"; return 0; fi
  done
  echo unknown
}

# How many of <label>-run*.txt in <results dir> kept a [FRAME] timing line. A run that timed out has none.
runs_with_data() {
  local dir="$1" label="$2" count=0 file
  for file in "$dir/$label"-run*.txt; do
    if [[ -f "$file" ]] && grep -qE "\[FRAME\].*p50=" "$file"; then count=$((count + 1)); fi
  done
  echo "$count"
}

# compute_stats <results dir> <label>: p50/p95 per phase, median across runs. Fails when no run produced data, so a
# batch of failed launches cannot pass for an empty table.
compute_stats() {
  local results_dir="$1" label="$2"
  if [[ "$(runs_with_data "$results_dir" "$label")" == 0 ]]; then
    echo "ERROR: No run produced data for $label (no [FRAME] timing lines in $results_dir/$label-run*.txt)" >&2
    return 1
  fi
python3 - "$results_dir" "$label" <<'PYEOF'
import sys, re, os
from statistics import median

results_dir, label = sys.argv[1], sys.argv[2]
phases = [
    "input-to-paint", "render", "render-cursor", "input-queue", "input-apply", "render-wait", "paint",
    "apply-decode", "apply-typed-step", "apply-event", "apply-placement", "apply-typed-commit", "apply-damage",
    "render-layout", "render-draw", "render-flush", "render-hand-over", "paint-cycle", "paint-hop",
]
# What each phase's percentiles are over (FrameTimingState). A sub-stage compares with its parent only over the same
# population, so the table says which; a cursor-only frame is its own phase and not a `render` sample (#2794).
sampled_per = {
    "input-to-paint": "per input", "input-queue": "per dispatch", "input-apply": "per dispatch",
    "render-wait": "per frame after input", "render": "per full frame", "render-cursor": "per cursor frame",
    "render-layout": "per full frame", "render-draw": "per full frame", "render-flush": "per full frame",
    "render-hand-over": "per full frame",
    "apply-decode": "per input or event", "apply-typed-step": "per input or event", "apply-event": "per input or event",
    "apply-placement": "per input or event",
    "apply-typed-commit": "per input or event", "apply-damage": "per dispatch",
    "paint": "per paint", "paint-cycle": "per paint", "paint-hop": "per paint",
}

all_runs = {}
for n in (1, 2, 3):
    path = os.path.join(results_dir, f"{label}-run{n}.txt")
    if not os.path.exists(path):
        continue
    with open(path) as f:
        content = f.read()
    frame_lines = [l for l in content.splitlines() if "[FRAME]" in l]
    run_data = {}
    for line in frame_lines:
        for phase in phases:
            m = re.search(rf"{phase} p50=(\d+\.\d+) p95=(\d+\.\d+)", line)
            if m:
                run_data.setdefault(phase, {"p50": [], "p95": []})
                run_data[phase]["p50"].append(float(m.group(1)))
                run_data[phase]["p95"].append(float(m.group(2)))
        m = re.search(r"full=(\d+) \(([0-9.]+)/s\)", line)
        if m:
            run_data.setdefault("fps_full", []).append(float(m.group(2)))
        m = re.search(r"cursor=(\d+) \(([0-9.]+)/s\)", line)
        if m:
            run_data.setdefault("fps_cursor", []).append(float(m.group(2)))
    all_runs[n] = run_data
    print(f"  Run {n}: {len(frame_lines)} [FRAME] windows")

if not all_runs:
    print("No run data found.")
    sys.exit(1)

out_path = os.path.join(results_dir, f"{label}-summary.txt")
with open(out_path, "w") as f:
    def w(s): print(s); f.write(s + "\n")
    w(f"\n=== Benchmark summary: {label} ({len(all_runs)} runs) ===")
    w(f"{'Phase':<20} {'p50 median':>12} {'p95 median':>12}  {'sampled':<22} (ms, median of runs)")
    w("-" * 72)
    for phase in phases:
        p50s = [median(all_runs[r][phase]["p50"]) for r in all_runs if phase in all_runs[r]]
        p95s = [median(all_runs[r][phase]["p95"]) for r in all_runs if phase in all_runs[r]]
        if p50s:
            w(f"{phase:<20} {median(p50s):>12.2f} {median(p95s):>12.2f}  {sampled_per[phase]}")
    w("")
    fps_fulls = [median(all_runs[r]["fps_full"]) for r in all_runs if "fps_full" in all_runs[r]]
    fps_cursors = [median(all_runs[r]["fps_cursor"]) for r in all_runs if "fps_cursor" in all_runs[r]]
    if fps_fulls: w(f"full-frame fps (median): {median(fps_fulls):.1f}")
    if fps_cursors: w(f"cursor-only fps (median): {median(fps_cursors):.1f}")
    w(f"\nFull results: {out_path}")
PYEOF
}

# The keys both arms of the SDL3 comparison are typed (#2380): STEADY_WARMUP unreported ones, then STEADY_KEYS.
STEADY_WARMUP=40
STEADY_KEYS=200
STEADY_SPACING_MS=100
steady_text() {
  python3 -c "print(('the quick brown fox jumps over the lazy dog ' * 6)[:$((STEADY_WARMUP + STEADY_KEYS))])"
}

# type_steadily <text>: through the compositor. The pause lets the application see wtype's keyboard before its first key,
# which is lost otherwise.
type_steadily() {
  wtype -s 1000 -d "$STEADY_SPACING_MS" -- "$1"
}

# The title of the window the compositor would send keys to, from Hyprland or sway; fails when neither answers.
focused_title() {
  if command -v hyprctl &>/dev/null; then
    hyprctl activewindow -j 2>/dev/null | python3 -c 'import json, sys; print(json.load(sys.stdin).get("title", ""))' 2>/dev/null
  elif command -v swaymsg &>/dev/null; then
    swaymsg -t get_tree 2>/dev/null | python3 -c '
import json, sys
def focused(node):
    if node.get("focused"):
        return node.get("name") or ""
    return next((title for child in node.get("nodes", []) + node.get("floating_nodes", []) for title in [focused(child)] if title is not None), None)
print(focused(json.load(sys.stdin)) or "")' 2>/dev/null
  else
    return 1
  fi
}

# The size in device pixels of the window the compositor would send keys to, from Hyprland or sway: its logical size
# times its monitor's scale, each side rounded to the nearest pixel as the Wayland protocol says. Fails when neither
# answers.
focused_window_px() {
  if command -v hyprctl &>/dev/null; then
    python3 -c '
import json, sys
window, monitors = json.loads(sys.argv[1]), json.loads(sys.argv[2])
scale = next(monitor["scale"] for monitor in monitors if monitor["id"] == window["monitor"])
print("x".join(str(int(side * scale + 0.5)) for side in window["size"]))' \
      "$(hyprctl activewindow -j 2>/dev/null)" "$(hyprctl monitors -j 2>/dev/null)" 2>/dev/null
  elif command -v swaymsg &>/dev/null; then
    swaymsg -t get_tree 2>/dev/null | python3 -c '
import json, sys
def focused(node, scale):
    scale = node.get("scale") or scale if node.get("type") == "output" else scale
    if node.get("focused") and node.get("window_rect", {}).get("width"):
        return [node["window_rect"][side] * scale for side in ("width", "height")]
    return next((size for child in node.get("nodes", []) + node.get("floating_nodes", []) for size in [focused(child, scale)] if size), None)
print("x".join(str(int(side + 0.5)) for side in focused(json.load(sys.stdin), 1)))' 2>/dev/null
  else
    return 1
  fi
}
