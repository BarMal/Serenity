/* Drives a pointer of its own on the Wayland seat, through zwlr_virtual_pointer_v1, from commands on stdin, one a line:
 *   a X Y   move to X, Y on the output (absolute, in its pixels)     p   press the left button     r   release it
 * Each command is flushed and answered with "ok" on stdout once the compositor has had it, so a caller can act between
 * them: the press, then a move the window starts itself, then the motion that drags it. The protocol file beside this
 * one is wlroots' wlr-virtual-pointer-unstable-v1.xml, under the MIT licence its header carries. Built by
 * ci/sdl3/with-sway.sh for the SDL window's title bar specs (#2380). A seat with no pointer gets one when this starts.
 * usage: vptr WIDTH HEIGHT        the output's size, which absolute positions are given against */
#include <linux/input-event-codes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <wayland-client.h>
#include "wlr-virtual-pointer-unstable-v1-client-protocol.h"

static struct wl_seat *seat;
static struct zwlr_virtual_pointer_manager_v1 *manager;

static void global(void *data, struct wl_registry *registry, uint32_t name, const char *interface, uint32_t version) {
  if (strcmp(interface, wl_seat_interface.name) == 0) seat = wl_registry_bind(registry, name, &wl_seat_interface, 1);
  else if (strcmp(interface, zwlr_virtual_pointer_manager_v1_interface.name) == 0)
    manager = wl_registry_bind(registry, name, &zwlr_virtual_pointer_manager_v1_interface, 1);
}
static void global_remove(void *data, struct wl_registry *registry, uint32_t name) {}
static const struct wl_registry_listener listener = {global, global_remove};

static uint32_t now_ms(void) {
  struct timespec ts; clock_gettime(CLOCK_MONOTONIC, &ts);
  return (uint32_t)(ts.tv_sec * 1000 + ts.tv_nsec / 1000000);
}

int main(int argc, char **argv) {
  if (argc != 3) { fprintf(stderr, "usage: vptr WIDTH HEIGHT\n"); return 2; }
  uint32_t width = (uint32_t)atoi(argv[1]), height = (uint32_t)atoi(argv[2]);
  struct wl_display *display = wl_display_connect(NULL);
  if (!display) { fprintf(stderr, "no wayland display\n"); return 1; }
  struct wl_registry *registry = wl_display_get_registry(display);
  wl_registry_add_listener(registry, &listener, NULL);
  wl_display_roundtrip(display);
  if (!seat || !manager) { fprintf(stderr, "compositor lacks a seat or zwlr_virtual_pointer_manager_v1\n"); return 1; }
  struct zwlr_virtual_pointer_v1 *pointer = zwlr_virtual_pointer_manager_v1_create_virtual_pointer(manager, seat);
  wl_display_roundtrip(display);
  setvbuf(stdout, NULL, _IOLBF, 0);
  printf("ok\n");

  char line[64];
  while (fgets(line, sizeof line, stdin)) {
    unsigned x, y;
    if (sscanf(line, "a %u %u", &x, &y) == 2)
      zwlr_virtual_pointer_v1_motion_absolute(pointer, now_ms(), x, y, width, height);
    else if (line[0] == 'p')
      zwlr_virtual_pointer_v1_button(pointer, now_ms(), BTN_LEFT, WL_POINTER_BUTTON_STATE_PRESSED);
    else if (line[0] == 'r')
      zwlr_virtual_pointer_v1_button(pointer, now_ms(), BTN_LEFT, WL_POINTER_BUTTON_STATE_RELEASED);
    else { fprintf(stderr, "unknown command: %s", line); return 2; }
    zwlr_virtual_pointer_v1_frame(pointer);
    wl_display_roundtrip(display);
    printf("ok\n");
  }
  zwlr_virtual_pointer_v1_destroy(pointer);
  wl_display_roundtrip(display);
  return 0;
}
