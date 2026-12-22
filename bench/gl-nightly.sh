#!/usr/bin/env bash
# gl-nightly.sh <perf-jar> <sdl3-dir> <out-dir>
#
# Launches SkiaGlFrameBenchmarks several times on one build and keeps every launch's CSV, to collect how much the GL frame
# rows vary with no code change (#2575 C5). `perf-jar` is the serenity-perf.jar that bench-artifacts.yml builds, `sdl3-dir`
# the directory holding libSDL3.so.0. GL is Mesa's software rasteriser on SDL's offscreen driver, so the times are not a
# GPU's.
#
# Results land in <out-dir>/run-<n>.csv and, launched with -XX:-DoEscapeAnalysis so that allocation is exact (see
# bench/abba.sh), <out-dir>/alloc-<n>.csv; <out-dir>/context.csv says what they ran on. GL_LAUNCHES (8) and
# GL_ALLOCATION_LAUNCHES (2) set how many; keep GL_LAUNCHES even and at least 4, so a night splits into halves to
# compare. No time is judged: exits 1 only when a launch is missing rows, 2 for a missing jar or library.

set -euo pipefail

[[ $# -eq 3 ]] || { echo "Usage: gl-nightly.sh <perf-jar> <sdl3-dir> <out-dir>" >&2; exit 2; }
JAR="$1"
SDL3="$2"
OUT="$3"
LAUNCHES="${GL_LAUNCHES:-8}"
ALLOCATION_LAUNCHES="${GL_ALLOCATION_LAUNCHES:-2}"

for file in "$JAR" "$SDL3/libSDL3.so.0"; do
  [[ -f "$file" ]] || { echo "ERROR: not found: '$file'" >&2; exit 2; }
done
mkdir -p "$OUT"

cpu="$(sed -n 's/^model name[[:space:]]*: //p' /proc/cpuinfo 2>/dev/null | head -n 1)"
{
  echo "context,commit,$(git -C "$(dirname "${BASH_SOURCE[0]}")" rev-parse HEAD 2>/dev/null || echo unknown)"
  echo "context,started_at,$(date -u +%Y-%m-%dT%H:%M:%SZ)"
  echo "context,runner_image,${ImageOS:-unknown}-${ImageVersion:-unknown}"
  echo "context,cpu,${cpu:-unknown}"
  echo "context,launches,$LAUNCHES"
  echo "context,allocation_launches,$ALLOCATION_LAUNCHES"
} > "$OUT/context.csv"

rows_of() { grep -o '^skia_gl\.[^,]*' "$1" || true; }

expected=""
incomplete=0
launch() {
  local csv="$1" rows started
  shift
  started="$(date -u +%Y-%m-%dT%H:%M:%SZ)"
  java "$@" "-Dserenity.sdl3.library.path=$SDL3" -Dserenity.sdl3.driver=offscreen \
    -cp "$JAR" com.serenity.perf.SkiaGlFrameBenchmarks > "$csv.raw" 2> "$csv.err" || true
  sed -n '/^Serenity performance benchmarks$/,$p' "$csv.raw" | sed "1a context,launch_started_at,$started" > "$csv"
  rows="$(rows_of "$csv")"
  echo "$csv: $(grep -c . <<< "$rows" || true) rows"
  if [[ -z "$expected" ]]; then expected="$rows"; fi
  if [[ -z "$rows" || "$rows" != "$expected" ]]; then
    echo "ERROR: $csv does not hold the rows the other launches measured; its errors end:" >&2
    tail -n 20 "$csv.err" >&2
    incomplete=1
  fi
}

for ((n = 1; n <= LAUNCHES; n++)); do launch "$OUT/run-$n.csv"; done
for ((n = 1; n <= ALLOCATION_LAUNCHES; n++)); do launch "$OUT/alloc-$n.csv" -XX:-DoEscapeAnalysis; done
exit "$incomplete"
