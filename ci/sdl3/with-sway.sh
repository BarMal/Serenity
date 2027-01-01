#!/usr/bin/env bash
# Runs a command with WAYLAND_DISPLAY pointing at a headless sway (software rendering), then stops sway (#2380).
# usage: ci/sdl3/with-sway.sh COMMAND [ARGS...]     needs: sway
# With SERENITY_XWAYLAND=1 it also starts sway's Xwayland and exports DISPLAY, so specs can open X11 windows (needs
# xwayland); otherwise DISPLAY is left unset and only Wayland is there.
set -u
work="$(mktemp -d)"
export XDG_RUNTIME_DIR="$work/run"
mkdir -p "$XDG_RUNTIME_DIR" && chmod 700 "$XDG_RUNTIME_DIR"
export WLR_BACKENDS=headless WLR_LIBINPUT_NO_DEVICES=1 WLR_RENDERER=pixman LIBGL_ALWAYS_SOFTWARE=1
xwayland=disable
[ "${SERENITY_XWAYLAND:-}" = 1 ] && xwayland=enable
printf 'output HEADLESS-1 mode 1920x1080 scale 1\ndefault_border none\nxwayland %s\n' "$xwayland" > "$work/sway.conf"
x_before="$(ls /tmp/.X11-unix 2>/dev/null || true)"
sway -c "$work/sway.conf" > "$work/sway.log" 2>&1 &
sway_pid=$!
for _ in $(seq 1 50); do
  socket="$(ls "$XDG_RUNTIME_DIR" 2>/dev/null | grep -E '^wayland-[0-9]+$' | head -1 || true)"
  [ -n "$socket" ] && break
  sleep 0.2
done
if [ -z "${socket:-}" ]; then
  echo "sway did not start" >&2; cat "$work/sway.log" >&2; kill "$sway_pid" 2>/dev/null; exit 1
fi
export WAYLAND_DISPLAY="$socket"
unset DISPLAY
if [ "$xwayland" = enable ]; then
  # Sway listens on a new X socket at once and starts Xwayland when the first X client connects; one that was there
  # before sway belongs to another server.
  for _ in $(seq 1 50); do
    xsocket="$(ls /tmp/.X11-unix 2>/dev/null | grep -vxF -e "$x_before" -e "" | sed -n 's/^X\([0-9]\{1,\}\)$/\1/p' | head -1 || true)"
    [ -n "$xsocket" ] && break
    sleep 0.2
  done
  if [ -z "${xsocket:-}" ]; then
    echo "sway did not start Xwayland" >&2; cat "$work/sway.log" >&2; kill "$sway_pid" 2>/dev/null; exit 1
  fi
  export DISPLAY=":$xsocket"
fi
# The layout specs type through a virtual keyboard of our own (ci/sdl3/vkbd); building it needs libwayland-dev and
# libxkbcommon-dev, and a spec that wants it says so when it is missing.
vkbd_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/vkbd"
if command -v cc >/dev/null && pkg-config --exists wayland-client xkbcommon 2>/dev/null; then
  wayland-scanner client-header "$vkbd_dir/virtual-keyboard-unstable-v1.xml" "$work/virtual-keyboard-unstable-v1-client-protocol.h" &&
    wayland-scanner private-code "$vkbd_dir/virtual-keyboard-unstable-v1.xml" "$work/virtual-keyboard-unstable-v1-protocol.c" &&
    cc -O1 -I "$work" -o "$work/vkbd" "$vkbd_dir/vkbd.c" "$work/virtual-keyboard-unstable-v1-protocol.c" \
      $(pkg-config --cflags --libs wayland-client xkbcommon) &&
    export SERENITY_VKBD="$work/vkbd"
fi
# The title bar specs point through a virtual pointer of our own (ci/sdl3/vptr), which needs libwayland-dev only.
vptr_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/vptr"
if command -v cc >/dev/null && pkg-config --exists wayland-client 2>/dev/null; then
  wayland-scanner client-header "$vptr_dir/wlr-virtual-pointer-unstable-v1.xml" "$work/wlr-virtual-pointer-unstable-v1-client-protocol.h" &&
    wayland-scanner private-code "$vptr_dir/wlr-virtual-pointer-unstable-v1.xml" "$work/wlr-virtual-pointer-unstable-v1-protocol.c" &&
    cc -O1 -I "$work" -o "$work/vptr" "$vptr_dir/vptr.c" "$work/wlr-virtual-pointer-unstable-v1-protocol.c" \
      $(pkg-config --cflags --libs wayland-client) &&
    export SERENITY_VPTR="$work/vptr"
fi
# SDL composes dead keys with the compose table of LC_ALL, LC_CTYPE or LANG, and the "C" one composes nothing.
if [ -z "${LC_ALL:-}${LC_CTYPE:-}${LANG:-}" ]; then export LC_CTYPE=C.UTF-8; fi
export SWAYSOCK="$(ls "$XDG_RUNTIME_DIR"/sway-ipc.*.sock | head -1)"
"$@"; status=$?
kill "$sway_pid" 2>/dev/null; wait "$sway_pid" 2>/dev/null
exit "$status"
