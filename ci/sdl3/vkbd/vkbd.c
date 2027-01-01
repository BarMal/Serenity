/* Types raw evdev keycodes into the focused Wayland surface with a real xkb layout, through zwp_virtual_keyboard_v1.
 * usage: vkbd LAYOUT VARIANT OPTIONS TOKEN...   TOKEN: p<code> press, r<code> release, t<code> tap, s<ms> sleep
 * VARIANT and OPTIONS may be "" (none). Codes are evdev (linux/input-event-codes.h).
 *
 * wtype cannot do this: it sends a keymap of its own, so the client never sees the layout under test. The protocol file
 * beside this one is wlroots' virtual-keyboard-unstable-v1.xml, under the MIT licence its header carries. Built by
 * ci/sdl3/with-sway.sh for the SDL window's layout specs (#2380); a compositor applies a new keyboard's keymap a moment
 * after it is sent, so a key that follows at once can be lost: start with a short sleep token. */
#define _GNU_SOURCE
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>
#include <wayland-client.h>
#include <xkbcommon/xkbcommon.h>
#include "virtual-keyboard-unstable-v1-client-protocol.h"

static struct wl_seat *seat;
static struct zwp_virtual_keyboard_manager_v1 *manager;

static void global(void *data, struct wl_registry *registry, uint32_t name, const char *interface, uint32_t version) {
  if (strcmp(interface, wl_seat_interface.name) == 0) seat = wl_registry_bind(registry, name, &wl_seat_interface, 1);
  else if (strcmp(interface, zwp_virtual_keyboard_manager_v1_interface.name) == 0)
    manager = wl_registry_bind(registry, name, &zwp_virtual_keyboard_manager_v1_interface, 1);
}
static void global_remove(void *data, struct wl_registry *registry, uint32_t name) {}
static const struct wl_registry_listener listener = {global, global_remove};

static uint32_t now_ms(void) {
  struct timespec ts; clock_gettime(CLOCK_MONOTONIC, &ts);
  return (uint32_t)(ts.tv_sec * 1000 + ts.tv_nsec / 1000000);
}

int main(int argc, char **argv) {
  if (argc < 4) { fprintf(stderr, "usage: vkbd LAYOUT VARIANT OPTIONS TOKEN...\n"); return 2; }
  struct wl_display *display = wl_display_connect(NULL);
  if (!display) { fprintf(stderr, "no wayland display\n"); return 1; }
  struct wl_registry *registry = wl_display_get_registry(display);
  wl_registry_add_listener(registry, &listener, NULL);
  wl_display_roundtrip(display);
  if (!seat || !manager) { fprintf(stderr, "compositor lacks a seat or zwp_virtual_keyboard_manager_v1\n"); return 1; }
  struct zwp_virtual_keyboard_v1 *keyboard = zwp_virtual_keyboard_manager_v1_create_virtual_keyboard(manager, seat);

  struct xkb_context *ctx = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
  struct xkb_rule_names names = {"evdev", "pc105", argv[1], argv[2][0] ? argv[2] : NULL, argv[3][0] ? argv[3] : NULL};
  struct xkb_keymap *keymap = xkb_keymap_new_from_names(ctx, &names, XKB_KEYMAP_COMPILE_NO_FLAGS);
  if (!keymap) { fprintf(stderr, "cannot compile keymap %s(%s) %s\n", argv[1], argv[2], argv[3]); return 1; }
  char *text = xkb_keymap_get_as_string(keymap, XKB_KEYMAP_FORMAT_TEXT_V1);
  size_t size = strlen(text) + 1;
  int fd = memfd_create("vkbd-keymap", MFD_CLOEXEC);
  if (fd < 0 || write(fd, text, size) != (ssize_t)size) { perror("keymap"); return 1; }
  zwp_virtual_keyboard_v1_keymap(keyboard, WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1, fd, size);
  wl_display_roundtrip(display);
  struct xkb_state *state = xkb_state_new(keymap);

  for (int i = 4; i < argc; i++) {
    char kind = argv[i][0];
    int value = atoi(argv[i] + 1);
    if (kind == 's') { usleep(value * 1000); continue; }
    int phases = kind == 't' ? 2 : 1;
    for (int phase = 0; phase < phases; phase++) {
      int down = kind == 'p' || (kind == 't' && phase == 0);
      zwp_virtual_keyboard_v1_key(keyboard, now_ms(), value,
                                  down ? WL_KEYBOARD_KEY_STATE_PRESSED : WL_KEYBOARD_KEY_STATE_RELEASED);
      xkb_state_update_key(state, value + 8, down ? XKB_KEY_DOWN : XKB_KEY_UP);
      zwp_virtual_keyboard_v1_modifiers(keyboard, xkb_state_serialize_mods(state, XKB_STATE_MODS_DEPRESSED),
                                        xkb_state_serialize_mods(state, XKB_STATE_MODS_LATCHED),
                                        xkb_state_serialize_mods(state, XKB_STATE_MODS_LOCKED),
                                        xkb_state_serialize_layout(state, XKB_STATE_LAYOUT_EFFECTIVE));
      wl_display_roundtrip(display);
      usleep(20000);
    }
  }
  wl_display_roundtrip(display);
  return 0;
}
