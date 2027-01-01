#!/usr/bin/env bash
# Reads files into the page cache before a JVM maps them, so their first use is not a burst of reads from a cold disk.
# On the Linux test runner, the first GL context loads Mesa's software renderer: some 50 MB of libLLVM and libgallium
# read at random, about 500-800 major faults in a few seconds. A JVM thread faulting behind that burst could not reach
# a safepoint and the whole JVM stopped for 0.5-3.7 s, failing wall-clock specs (#3378). Read once, in order, it is a
# few seconds up front. The toolkit the first window brings in with it (GTK, GLib, cairo, X11) is read too.
# Usage:
#   warm-page-cache.sh gl | PATH_OR_GLOB...   read the GL set below, or the files named; globs may be quoted
#   warm-page-cache.sh --list gl              print the GL set's patterns
# Logs the MB read, the files and the seconds taken. A file linked more than once is read once. Missing or unreadable
# files are skipped. It always exits 0: warming is an optimisation and must not fail the job.
set -uo pipefail

# The libLLVM that Mesa's libgallium links against: a runner image can carry several versions of LLVM, and only that one
# is loaded. Without ldd, or when libgallium links none, every libLLVM is read.
llvm_for_gallium() {
  local lib="$1" gallium found=""
  for gallium in $lib/libgallium*.so; do
    [ -f "$gallium" ] || continue
    found="$found$(ldd "$gallium" 2>/dev/null | awk '/libLLVM/ { print $3 }')"
  done
  if [ -n "$found" ]; then printf '%s\n' "$found"; else printf '%s\n' "$lib/libLLVM*.so*"; fi
}

gl_set() {
  local lib="/usr/lib/*-linux-gnu"
  llvm_for_gallium "$lib"
  printf '%s\n' \
    "$lib/libgallium*.so" \
    "$lib/dri/*" \
    "$lib/libGL*.so*" \
    "$lib/libEGL*.so*" \
    "$lib/libgbm*.so*" \
    "$lib/libdrm*.so*" \
    "$lib/libz3*.so*" \
    "$lib/libgtk-3.so*" \
    "$lib/libgdk-3.so*" \
    "$lib/libglib-2.0.so*" \
    "$lib/libgio-2.0.so*" \
    "$lib/libgobject-2.0.so*" \
    "$lib/libcairo.so*" \
    "$lib/libX11.so*" \
    "$lib/libepoxy.so*" \
    "${JAVA_HOME:-/nonexistent}/lib/modules" \
    "${JAVA_HOME:-/nonexistent}/lib/*.so" \
    "${JAVA_HOME:-/nonexistent}/lib/server/*"
}

if [ "${1:-}" = "--list" ]; then
  [ "${2:-}" = "gl" ] && gl_set
  exit 0
fi

patterns=()
if [ "${1:-}" = "gl" ]; then
  mapfile -t patterns < <(gl_set)
else
  patterns=("$@")
fi

started="$(date +%s.%N 2>/dev/null || date +%s)"
# Each real file once: device and inode after following links, then its size and a path to read it by.
listing="$(
  for pattern in "${patterns[@]}"; do
    # Unquoted on purpose: the pattern is a glob to expand. A glob that matches nothing stays as it is and fails -e.
    for path in $pattern; do
      [ -f "$path" ] && [ -r "$path" ] && stat -L -c '%d:%i %s %n' "$path" 2>/dev/null
    done
  done | awk '!seen[$1]++'
)"
files=0
bytes=0
if [ -n "$listing" ]; then
  while IFS= read -r line; do
    size="$(printf '%s' "$line" | awk '{ print $2 }')"
    path="${line#* * }"
    if cat -- "$path" > /dev/null 2>&1; then
      files=$((files + 1))
      bytes=$((bytes + size))
    fi
  done <<< "$listing"
fi
finished="$(date +%s.%N 2>/dev/null || date +%s)"
awk -v b="$bytes" -v f="$files" -v s="$started" -v e="$finished" \
  'BEGIN { printf "warm-page-cache: read %.1f MB from %d files in %.1f s\n", b / 1048576, f, e - s }'
exit 0
