#!/usr/bin/env bash
# Runs a packaged Serenity's terminal interface on a machine with no display libraries, and checks that it starts, edits,
# opens the command palette, saves and quits. Meant for a bare container, as CI runs it on the Linux app image (#2413):
#   docker run --rm -v "$PWD/dist/Serenity:/app:ro" -v "$PWD/scripts:/scripts:ro" ubuntu:24.04 \
#     /scripts/smoke-test-tui.sh /app/bin/Serenity
#
# Fails when the machine has the libraries whose absence is the point, when the launcher exits early or with an error,
# when a step does not happen in time, when the terminal is not restored, or when a display or Skia library was loaded.
set -euo pipefail

launcher="${1:?usage: $0 path/to/launcher [seconds-per-step]}"
limit="${2:-60}"
display_libraries='lib(X11|xcb|wayland-client|GL|EGL|fontconfig)\.so'
loaded_libraries='lib(X11|xcb|wayland-[a-z]+|GL|EGL|SDL3|skiko[^/]*|awt_xawt)\.so'

if ldconfig -p | grep -E "$display_libraries" >&2; then
  echo "This machine has display libraries, so the test would prove nothing here." >&2
  exit 1
fi

work_dir="$(mktemp -d)"
screen="$work_dir/screen"
document="$work_dir/note.md"
pid=""
cleanup() {
  if [[ -n "$pid" ]]; then kill -9 "$pid" 2>/dev/null || true; fi
  rm -rf "$work_dir"
}
trap cleanup EXIT

fail() {
  echo "$1" >&2
  echo "--- the terminal's last output:" >&2
  tail -c 2000 "$screen" 2>/dev/null | cat -v >&2 || true
  echo "--- the app's log:" >&2
  find "$work_dir/home" -name 'serenity.log' -exec tail -n 200 {} + >&2 2>/dev/null || true
  exit 1
}

# await <doing what> <command...>: polls until the command succeeds, the app exits or the time is up.
await() {
  local what="$1" tenths=0
  shift
  until "$@"; do
    if ! kill -0 "$pid" 2>/dev/null; then
      if "$@"; then return 0; fi
      fail "The app exited before $what."
    fi
    if (( tenths >= limit * 10 )); then fail "Gave up after ${limit}s on $what."; fi
    sleep 0.1
    tenths=$((tenths + 1))
  done
}

shows() { grep -aqF -- "$1" "$screen"; }
saved() { [[ "$(cat "$document")" == "typed first line" ]]; }
exited() { ! kill -0 "$pid" 2>/dev/null; }
press() { printf '%b' "$1" >&3; }

mkdir -p "$work_dir/home"
echo "first line" >"$document"
: >"$screen"
mkfifo "$work_dir/keys"
exec 3<>"$work_dir/keys"
# The JVM takes its home directory from the user database, not from HOME, and the app's session and log go there.
export JAVA_TOOL_OPTIONS="${JAVA_TOOL_OPTIONS:+$JAVA_TOOL_OPTIONS }-Duser.home=$work_dir/home"
export HOME="$work_dir/home" TERM=xterm-256color
unset DISPLAY WAYLAND_DISPLAY

# `script` gives the app a real terminal: it draws nothing into a pipe.
printf -v command 'stty rows 30 cols 100; exec %q --tui %q' "$launcher" "$document"
script -qefc "$command" "$screen" <"$work_dir/keys" >/dev/null 2>&1 &
pid=$!

await "switching to the alternate screen" shows $'\e[?1049h'
await "drawing the document" shows "first line"
press 'typed '
press '\x10'
await "opening the command palette" shows "Commands"

libraries="$(cat /proc/[0-9]*/maps 2>/dev/null | grep -oE "[^/ ]*$loaded_libraries.*" | sort -u || true)"
if [[ -n "$libraries" ]]; then fail "The terminal interface loaded display libraries: $libraries"; fi

press '\e'
sleep 1
press '\x13'
await "saving the edit" saved
press '\x11'
await "quitting" exited

status=0
wait "$pid" || status=$?
pid=""
if (( status != 0 )); then fail "The app exited with status $status."; fi
if ! shows $'\e[?1049l'; then fail "The app quit without restoring the terminal."; fi

echo "Terminal smoke test passed: $launcher"
