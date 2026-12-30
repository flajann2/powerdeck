/* Typing in a Wayland session, and knowing which application has the focus in
   KDE's. KWin has protocols of its own for both. Only the messages in use
   here are given names, but all up to them have to be listed, in their order. */
#define _GNU_SOURCE
#include <errno.h>
#include <poll.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>
#include <wayland-client.h>
#include <xkbcommon/xkbcommon.h>

static const struct wl_interface *none[8];

/* org_kde_kwin_fake_input */
static const struct wl_message fake_requests[] = {
    {"authenticate", "ss", none},
    {"pointer_motion", "ff", none},
    {"button", "uu", none},
    {"axis", "uf", none},
    {"touch_down", "2uff", none},
    {"touch_motion", "2uff", none},
    {"touch_up", "2u", none},
    {"touch_cancel", "2", none},
    {"touch_frame", "2", none},
    {"pointer_motion_absolute", "3ff", none},
    {"keyboard_key", "4uu", none},
    {"destroy", "5", none},
    {"keyboard_keysym", "6uu", none},
};
enum { AUTHENTICATE = 0, KEYBOARD_KEY = 10, KEYBOARD_KEYSYM = 12 };
static const struct wl_interface fake_interface = {
    "org_kde_kwin_fake_input", 6, 13, fake_requests, 0, NULL};

/* zwp_virtual_keyboard_v1 and its manager, of Hyprland, Sway and others */
static const struct wl_message board_requests[] = {
    {"keymap", "uhu", none}, {"key", "uuu", none}, {"modifiers", "uuuu", none}, {"destroy", "", none}};
static const struct wl_interface board_interface = {
    "zwp_virtual_keyboard_v1", 1, 4, board_requests, 0, NULL};
static const struct wl_interface *board_types[] = {&wl_seat_interface, &board_interface};
static const struct wl_message boards_requests[] = {{"create_virtual_keyboard", "on", board_types}};
static const struct wl_interface boards_interface = {
    "zwp_virtual_keyboard_manager_v1", 1, 1, boards_requests, 0, NULL};
enum { CREATE_BOARD = 0, BOARD_KEYMAP = 0, BOARD_KEY = 1, BOARD_MODIFIERS = 2 };

/* org_kde_plasma_window. We ask for version 13, but KWin 5.27 sends some events
   of later ones all the same, so those are listed too. */
static const struct wl_interface window_interface;
static const struct wl_interface *window_types[] = {&window_interface, NULL};
static const struct wl_message window_events[] = {
    {"title_changed", "s", none},
    {"app_id_changed", "s", none},
    {"state_changed", "u", none},
    {"virtual_desktop_changed", "i", none},
    {"themed_icon_name_changed", "s", none},
    {"unmapped", "", none},
    {"initial_state", "4", none},
    {"parent_window", "5?o", window_types},
    {"geometry", "6iiuu", none},
    {"icon_changed", "7", none},
    {"pid_changed", "8u", none},
    {"virtual_desktop_entered", "8s", none},
    {"virtual_desktop_left", "8s", none},
    {"application_menu", "10ss", none},
    {"activity_entered", "14s", none},
    {"activity_left", "14s", none},
    {"resource_name_changed", "16s", none},
    {"client_geometry", "18iiuu", none},
    {"mapped", "21", none},
    {"resource_class_changed", "23s", none},
};
static const struct wl_message window_requests[] = {
    {"set_state", "uu", none},
    {"set_virtual_desktop", "u", none},
    {"set_minimized_geometry", "ouuuu", none},
    {"unset_minimized_geometry", "o", none},
    {"close", "", none},
    {"request_move", "3", none},
    {"request_resize", "3", none},
    {"destroy", "4", none},
};
static const struct wl_interface window_interface = {
    "org_kde_plasma_window", 13, 8, window_requests, 20, window_events};

/* org_kde_plasma_window_management. From version 13 it announces windows by
   UUID. Asking by number is only for a KWin older than that: some later ones
   answer it, and then say at once that the window is gone. */
static const struct wl_message manager_requests[] = {
    {"show_desktop", "u", none}, {"get_window", "nu", window_types},
    {"get_window_by_uuid", "12ns", window_types}};
static const struct wl_message manager_events[] = {
    {"show_desktop_changed", "u", none},
    {"window", "u", none},
    {"stacking_order_changed", "11a", none},
    {"stacking_order_uuid_changed", "12s", none},
    {"window_with_uuid", "13us", none},
    {"stacking_order_changed_2", "17", none},
};
static const struct wl_interface manager_interface = {
    "org_kde_plasma_window_management", 13, 3, manager_requests, 6, manager_events};
enum { GET_WINDOW = 1, GET_WINDOW_BY_UUID = 2, DESTROY = 7, ACTIVE = 1, SKIP_TASKBAR = 1 << 12 };

/* Typing ------------------------------------------------------------------- */

typedef struct {
  struct wl_display *display;
  struct wl_proxy *fake;          /* KWin's, or */
  struct wl_proxy *boards, *board; /* everyone else's */
  uint32_t version;
  struct wl_seat *seat;
  struct wl_keyboard *keyboard;
  struct xkb_context *context;
  char *given, *taken;      /* the last keymap we were told, and the one in use */
  struct xkb_keymap *keymap;
  struct xkb_state *state;  /* of our own keyboard */
  unsigned char held[256];  /* by us, by code: how many times */
  struct { xkb_keycode_t holds[2]; int other; } with[256]; /* what they took */
} Typist;

static void got_keymap(void *data, struct wl_keyboard *k, uint32_t format,
                       int fd, uint32_t size) {
  Typist *t = data;
  (void)k;
  if (format == WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1) {
    char *text = mmap(NULL, size, PROT_READ, MAP_PRIVATE, fd, 0);
    if (text != MAP_FAILED) {
      free(t->given);
      t->given = strndup(text, size);
      munmap(text, size);
    }
  }
  close(fd);
}
static void entered(void *d, struct wl_keyboard *k, uint32_t s,
                    struct wl_surface *f, struct wl_array *a) {
  (void)d, (void)k, (void)s, (void)f, (void)a;
}
static void left(void *d, struct wl_keyboard *k, uint32_t s,
                 struct wl_surface *f) {
  (void)d, (void)k, (void)s, (void)f;
}
static void key(void *d, struct wl_keyboard *k, uint32_t s, uint32_t t,
                uint32_t c, uint32_t v) {
  (void)d, (void)k, (void)s, (void)t, (void)c, (void)v;
}
static void mods(void *d, struct wl_keyboard *k, uint32_t s, uint32_t a,
                 uint32_t b, uint32_t c, uint32_t g) {
  (void)d, (void)k, (void)s, (void)a, (void)b, (void)c, (void)g;
}
static const struct wl_keyboard_listener keyboard_listener = {
    .keymap = got_keymap, .enter = entered, .leave = left, .key = key, .modifiers = mods};

static void seat_can(void *data, struct wl_seat *seat, uint32_t can) {
  Typist *t = data;
  if ((can & WL_SEAT_CAPABILITY_KEYBOARD) && !t->keyboard) {
    t->keyboard = wl_seat_get_keyboard(seat);
    wl_keyboard_add_listener(t->keyboard, &keyboard_listener, t);
  }
}
static const struct wl_seat_listener seat_listener = {.capabilities = seat_can};

static void typist_global(void *data, struct wl_registry *r, uint32_t name,
                          const char *interface, uint32_t version) {
  Typist *t = data;
  if (!strcmp(interface, fake_interface.name) && version >= 4 && !t->fake) {
    t->version = version < 6 ? version : 6;
    t->fake = wl_registry_bind(r, name, &fake_interface, t->version);
  } else if (!strcmp(interface, boards_interface.name) && !t->boards) {
    t->boards = wl_registry_bind(r, name, &boards_interface, 1);
  } else if (!strcmp(interface, wl_seat_interface.name) && !t->seat) {
    t->seat = wl_registry_bind(r, name, &wl_seat_interface, 1);
    wl_seat_add_listener(t->seat, &seat_listener, t);
  }
}
static void global_gone(void *d, struct wl_registry *r, uint32_t n) {
  (void)d, (void)r, (void)n;
}
static const struct wl_registry_listener typist_registry = {typist_global, global_gone};

static uint32_t now(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (uint32_t)(t.tv_sec * 1000 + t.tv_nsec / 1000000);
}

/* The modifiers of our keyboard, with some more and in some layout of it. */
static void tell_modifiers(Typist *t, xkb_mod_mask_t more, xkb_layout_index_t layout) {
  wl_proxy_marshal(t->board, BOARD_MODIFIERS,
                   xkb_state_serialize_mods(t->state, XKB_STATE_MODS_DEPRESSED) | more,
                   xkb_state_serialize_mods(t->state, XKB_STATE_MODS_LATCHED),
                   xkb_state_serialize_mods(t->state, XKB_STATE_MODS_LOCKED), layout);
}

/* Two keys of the deck may hold the same one. It is down until both let go. */
static void press(Typist *t, xkb_keycode_t code, int down) {
  if (code < sizeof t->held) {
    if (!down && t->held[code] == 0) return;
    if (down ? t->held[code]++ > 0 : --t->held[code] > 0) return;
  }
  if (t->fake) {
    wl_proxy_marshal(t->fake, KEYBOARD_KEY, code - 8, (uint32_t)(down != 0));
    return;
  }
  wl_proxy_marshal(t->board, BOARD_KEY, now(), code - 8, (uint32_t)(down != 0));
  if (xkb_state_update_key(t->state, code, down ? XKB_KEY_DOWN : XKB_KEY_UP) & XKB_STATE_MODS_EFFECTIVE)
    tell_modifiers(t, 0, 0);
}

void pd_typist_free(Typist *t) {
  if (t == NULL) return;
  if (t->display) {
    for (unsigned c = 8; c < sizeof t->held; c++)
      if (t->held[c]) t->held[c] = 1, press(t, c, 0);
    /* Everything asked for has to arrive before we go. */
    wl_display_roundtrip(t->display);
    wl_display_disconnect(t->display);
  }
  free(t->given);
  free(t->taken);
  xkb_state_unref(t->state);
  xkb_keymap_unref(t->keymap);
  xkb_context_unref(t->context);
  free(t);
}

static xkb_keycode_t find(struct xkb_keymap *, xkb_keysym_t, xkb_mod_mask_t *, xkb_layout_index_t *);

/* Goes over to the keymap we were given last, if it is another. Says whether. */
static int take_keymap(Typist *t) {
  if (t->given == NULL || (t->taken && !strcmp(t->given, t->taken))) return 0;
  free(t->taken);
  t->taken = t->given;
  t->given = NULL;
  struct xkb_keymap *new = xkb_keymap_new_from_string(
      t->context, t->taken, XKB_KEYMAP_FORMAT_TEXT_V1, XKB_KEYMAP_COMPILE_NO_FLAGS);
  if (new == NULL) return 0;
  xkb_mod_mask_t with;
  xkb_layout_index_t layout;
  /* It may be of another program that types, with its keys anywhere. On any
     keyboard proper, this is where Return is. */
  if (find(new, XKB_KEY_Return, &with, &layout) != 36) {
    xkb_keymap_unref(new);
    return 0;
  }
  xkb_keymap_unref(t->keymap);
  t->keymap = new;
  return 1;
}

/* A keyboard like the one on the desk, so that every key has the number that it
   has there. Games go by that number, and by nothing else. */
static int plug_in(Typist *t) {
  if (t->keymap == NULL)
    t->keymap = xkb_keymap_new_from_names(t->context, NULL, XKB_KEYMAP_COMPILE_NO_FLAGS);
  xkb_state_unref(t->state);
  t->state = t->keymap ? xkb_state_new(t->keymap) : NULL;
  if (t->state == NULL) return 0;
  char *text = xkb_keymap_get_as_string(t->keymap, XKB_KEYMAP_FORMAT_TEXT_V1);
  if (text == NULL) return 0;
  size_t size = strlen(text) + 1, done = 0;
  int fd = memfd_create("powerdeck-keymap", MFD_CLOEXEC);
  while (fd >= 0 && done < size) {
    ssize_t n = write(fd, text + done, size - done);
    if (n <= 0) break;
    done += (size_t)n;
  }
  free(text);
  if (done == size) {
    if (t->board == NULL)
      t->board = wl_proxy_marshal_constructor(t->boards, CREATE_BOARD, &board_interface, t->seat, NULL);
    if (t->board) {
      wl_proxy_marshal(t->board, BOARD_KEYMAP, WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1, fd, (uint32_t)size);
      tell_modifiers(t, 0, 0);
    }
  }
  if (fd >= 0) close(fd);
  return t->board != NULL && wl_display_roundtrip(t->display) >= 0;
}

/* NULL if the compositor has no way to type, or does not let us. */
Typist *pd_typist_new(void) {
  Typist *t = calloc(1, sizeof *t);
  if (t == NULL) return NULL;
  t->context = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
  t->display = wl_display_connect(NULL);
  if (t->display == NULL) goto no;
  wl_registry_add_listener(wl_display_get_registry(t->display), &typist_registry, t);
  if (wl_display_roundtrip(t->display) < 0 || (t->fake == NULL && (t->boards == NULL || t->seat == NULL))) goto no;
  if (t->fake) wl_proxy_marshal(t->fake, AUTHENTICATE, "PowerDeck", "Keys of a Stream Deck that press keys");
  /* The seat, then its keyboard, then the keymap. */
  for (int i = 0; i < 3; i++)
    if (wl_display_roundtrip(t->display) < 0) goto no;
  take_keymap(t);
  if (t->fake == NULL && !plug_in(t)) goto no;
  return t;
no:
  pd_typist_free(t);
  return NULL;
}

/* The key that gives a symbol, at the lowest level that does, in the first
   layout that has it. */
static xkb_keycode_t find(struct xkb_keymap *m, xkb_keysym_t want,
                          xkb_mod_mask_t *with, xkb_layout_index_t *layout) {
  xkb_keycode_t best = 0;
  xkb_level_index_t at = 0;
  xkb_mod_index_t numlock = xkb_keymap_mod_get_index(m, XKB_MOD_NAME_NUM);
  for (*layout = 0; best == 0 && *layout < xkb_keymap_num_layouts(m); ++*layout)
  for (xkb_keycode_t c = xkb_keymap_min_keycode(m); c <= xkb_keymap_max_keycode(m); c++) {
    xkb_level_index_t levels = xkb_keymap_num_levels_for_key(m, c, *layout);
    for (xkb_level_index_t l = 0; l < levels && (best == 0 || l < at); l++) {
      const xkb_keysym_t *syms;
      if (c < 8 || xkb_keymap_key_get_syms_by_level(m, c, *layout, l, &syms) != 1 || syms[0] != want)
        continue;
      xkb_mod_mask_t masks[8];
      size_t n = xkb_keymap_key_get_mods_for_level(m, c, *layout, l, masks, 8);
      if (n == 0) continue;
      best = c, at = l, *with = masks[0];
      /* Numbers on the keypad: with Shift, it would be another key to some. */
      for (size_t i = 0; i < n && numlock != XKB_MOD_INVALID; i++)
        if (masks[i] == 1u << numlock) *with = masks[i];
    }
  }
  if (best) --*layout;
  return best;
}

/* It is kept between uses, as making it takes longer than typing. 0 if it is of
   no use any more. */
int pd_typist_ready(Typist *t) {
  if (wl_display_roundtrip(t->display) < 0) return 0;
  /* What is down has to come up where it went down. */
  for (unsigned c = 0; c < sizeof t->held; c++) if (t->held[c]) return 1;
  return !take_keymap(t) || t->fake || plug_in(t);
}

/* Whether there is a key for it. KWin finds some way if it can. */
int pd_typist_can(Typist *t, uint32_t symbol) {
  xkb_mod_mask_t with;
  xkb_layout_index_t layout;
  return t->fake || (symbol && find(t->keymap, symbol, &with, &layout));
}

/* 0 is well, 1 means that no key of this layout gives it, 2 that the compositor
   has gone. */
int pd_typist_key(Typist *t, uint32_t symbol, int down) {
  if (t->fake && t->version >= 6) {
    wl_proxy_marshal(t->fake, KEYBOARD_KEYSYM, symbol, (uint32_t)(down != 0));
  } else {
    if (t->keymap == NULL) return 1;
    xkb_mod_mask_t with = 0;
    xkb_layout_index_t layout = 0;
    xkb_keycode_t code = find(t->keymap, symbol, &with, &layout);
    /* KWin does not say which layout is in use, nor take one. */
    if (code == 0 || (t->fake && layout != 0)) return 1;
    if (!down) {
      press(t, code, 0);
      if (code < sizeof t->held && t->held[code] == 0) {
        for (int i = 1; i >= 0; i--) if (t->with[code].holds[i]) press(t, t->with[code].holds[i], 0);
        if (t->with[code].other) tell_modifiers(t, 0, 0);
        memset(&t->with[code], 0, sizeof t->with[code]);
      }
      return wl_display_roundtrip(t->display) < 0 ? 2 : 0;
    }
    if (t->state) with &= ~xkb_state_serialize_mods(t->state, XKB_STATE_MODS_EFFECTIVE);
    /* What it takes to get at the symbol is held as long, so that it repeats. */
    static const struct { const char *mod; xkb_keysym_t key; } needs[] = {
        {XKB_MOD_NAME_SHIFT, XKB_KEY_Shift_L}, {"Mod5", XKB_KEY_ISO_Level3_Shift}};
    xkb_keycode_t holds[2] = {0, 0};
    for (int i = 0; i < 2; i++) {
      xkb_mod_index_t m = xkb_keymap_mod_get_index(t->keymap, needs[i].mod);
      if (m == XKB_MOD_INVALID || !(with & (1u << m))) continue;
      xkb_mod_mask_t ignored;
      xkb_layout_index_t whichever;
      holds[i] = find(t->keymap, needs[i].key, &ignored, &whichever);
      if (holds[i] == 0) {
        if (t->board) continue; /* saying so will do */
        return 1;
      }
      with &= ~(1u << m);
    }
    if (with != 0 && t->fake) return 1;
    for (int i = 0; i < 2; i++) if (holds[i]) press(t, holds[i], 1);
    int other = t->board && (with != 0 || layout != 0);
    if (other) tell_modifiers(t, with, layout);
    int again = code < sizeof t->held && t->held[code] > 0;
    press(t, code, 1);
    if (code < sizeof t->held && !again) {
      memcpy(t->with[code].holds, holds, sizeof holds);
      t->with[code].other = other;
    } else {
      for (int i = 1; i >= 0; i--) if (holds[i]) press(t, holds[i], 0);
      if (other) tell_modifiers(t, 0, 0);
    }
  }
  return wl_display_roundtrip(t->display) < 0 ? 2 : 0;
}

/* The key with this number, whatever is on it. */
int pd_typist_code(Typist *t, uint32_t code, int down) {
  press(t, code + 8, down);
  return wl_display_roundtrip(t->display) < 0 ? 2 : 0;
}

uint32_t pd_symbol_named(const char *name) {
  return xkb_keysym_from_name(name, XKB_KEYSYM_NO_FLAGS);
}

uint32_t pd_symbol_for(uint32_t character) {
  return character == '\n' ? XKB_KEY_Return : xkb_utf32_to_keysym(character);
}

/* Focus -------------------------------------------------------------------- */

typedef struct Window {
  struct Window *next;
  struct Watcher *watcher;
  struct wl_proxy *proxy;
  char *app;
  int active, hidden;
} Window;

typedef struct Watcher {
  struct wl_display *display;
  struct wl_proxy *manager;
  Window *windows;
} Watcher;

static void app_id(Window *w, const char *s) {
  free(w->app);
  w->app = strdup(s ? s : "");
}
static void drop(Window *w) {
  if (wl_proxy_get_version(w->proxy) >= 4) wl_proxy_marshal(w->proxy, DESTROY);
  wl_proxy_destroy(w->proxy);
  free(w->app);
  free(w);
}
static void unmapped(Window *w) {
  for (Window **at = &w->watcher->windows; *at; at = &(*at)->next)
    if (*at == w) {
      *at = w->next;
      break;
    }
  drop(w);
}
/* Called for every event, by its place in the list. */
static int window_event(const void *unused, void *proxy, uint32_t opcode,
                        const struct wl_message *m, union wl_argument *args) {
  Window *w = wl_proxy_get_user_data(proxy);
  (void)unused, (void)m;
  switch (opcode) {
    case 1: app_id(w, args[0].s); break;
    case 2: w->active = (args[0].u & ACTIVE) != 0, w->hidden = (args[0].u & SKIP_TASKBAR) != 0; break;
    case 5: unmapped(w); break;
  }
  return 0;
}

static void new_window(Watcher *watcher, uint32_t id, const char *uuid) {
  Window *w = calloc(1, sizeof *w);
  if (w == NULL) return;
  w->watcher = watcher;
  w->proxy = uuid
      ? wl_proxy_marshal_constructor(watcher->manager, GET_WINDOW_BY_UUID, &window_interface, NULL, uuid)
      : wl_proxy_marshal_constructor(watcher->manager, GET_WINDOW, &window_interface, NULL, id);
  if (w->proxy == NULL) {
    free(w);
    return;
  }
  wl_proxy_add_dispatcher(w->proxy, window_event, NULL, w);
  w->next = watcher->windows;
  watcher->windows = w;
}
static int manager_event(const void *unused, void *proxy, uint32_t opcode,
                         const struct wl_message *m, union wl_argument *args) {
  (void)unused, (void)m;
  if (opcode == 1) new_window(wl_proxy_get_user_data(proxy), args[0].u, NULL);
  if (opcode == 4) new_window(wl_proxy_get_user_data(proxy), 0, args[1].s);
  return 0;
}

static void watcher_global(void *data, struct wl_registry *r, uint32_t name,
                           const char *interface, uint32_t version) {
  Watcher *w = data;
  if (strcmp(interface, manager_interface.name) || w->manager) return;
  w->manager = wl_registry_bind(r, name, &manager_interface, version < 13 ? version : 13);
  wl_proxy_add_dispatcher(w->manager, manager_event, NULL, w);
}
static const struct wl_registry_listener watcher_registry = {watcher_global, global_gone};

void pd_watcher_free(Watcher *w) {
  if (w == NULL) return;
  while (w->windows) {
    Window *next = w->windows->next;
    drop(w->windows);
    w->windows = next;
  }
  if (w->display) wl_display_disconnect(w->display);
  free(w);
}

/* NULL if this is not KWin, or if it does not let us. */
Watcher *pd_watcher_new(void) {
  Watcher *w = calloc(1, sizeof *w);
  if (w == NULL) return NULL;
  w->display = wl_display_connect(NULL);
  if (w->display) {
    wl_registry_add_listener(wl_display_get_registry(w->display), &watcher_registry, w);
    /* The windows there are, then what each of them is. */
    int ok = wl_display_roundtrip(w->display) >= 0 && w->manager != NULL;
    for (int i = 0; i < 2 && ok; i++) ok = wl_display_roundtrip(w->display) >= 0;
    if (ok) return w;
  }
  pd_watcher_free(w);
  return NULL;
}

int pd_watcher_fd(Watcher *w) { return wl_display_get_fd(w->display); }

/* Takes in what has come, without waiting for more. Negative once KWin has gone. */
int pd_watcher_read(Watcher *w) {
  while (wl_display_prepare_read(w->display) != 0)
    if (wl_display_dispatch_pending(w->display) < 0) return -1;
  wl_display_flush(w->display);
  struct pollfd p = {wl_display_get_fd(w->display), POLLIN, 0};
  if (poll(&p, 1, 0) > 0) {
    if (wl_display_read_events(w->display) < 0) return -1;
  } else {
    wl_display_cancel_read(w->display);
  }
  int done = wl_display_dispatch_pending(w->display);
  /* Asking after a new window has to go out now, not with the next one. */
  if (wl_display_flush(w->display) < 0 && errno != EAGAIN) return -1;
  return done;
}

/* The applications of all windows, by number, until NULL. Those that are not in
   the taskbar are left out: they are parts of the desktop. */
const char *pd_watcher_nth(Watcher *w, int n) {
  for (Window *x = w->windows; x; x = x->next)
    if (x->app && x->app[0] && !x->hidden && n-- == 0) return x->app;
  return NULL;
}

/* The application with the focus, or NULL. Good until the next read. */
const char *pd_watcher_app(Watcher *w) {
  for (Window *x = w->windows; x; x = x->next)
    if (x->active && x->app && x->app[0]) return x->app;
  return NULL;
}
