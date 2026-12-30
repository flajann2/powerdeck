/* As much of a Wayland desktop as it takes to type on: it has a keyboard with a
   keymap, takes virtual ones, and writes down which keys come in, and when. */
#define _GNU_SOURCE
#include <pthread.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>
#include <wayland-server.h>
#include <xkbcommon/xkbcommon.h>

typedef struct {
  double at;          /* seconds, by the monotonic clock */
  int32_t code, down;
  uint32_t character; /* what an application would make of it */
} Stroke;

static struct wl_display *display;
static struct wl_event_source *waker;
static int wake[2];
static pthread_t thread;
static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static Stroke strokes[4096];
static int count, boards_made;
static char *keymap_text;
static struct wl_list keyboards;
static struct xkb_context *context;

/* Of the virtual keyboard */
typedef struct { struct xkb_keymap *keymap; struct xkb_state *state; } Board;

static void board_keymap(struct wl_client *c, struct wl_resource *r, uint32_t format, int fd, uint32_t size) {
  Board *b = wl_resource_get_user_data(r);
  (void)c, (void)format;
  char *text = mmap(NULL, size, PROT_READ, MAP_PRIVATE, fd, 0);
  close(fd);
  if (text == MAP_FAILED) return;
  xkb_state_unref(b->state);
  xkb_keymap_unref(b->keymap);
  b->keymap = xkb_keymap_new_from_string(context, text, XKB_KEYMAP_FORMAT_TEXT_V1, XKB_KEYMAP_COMPILE_NO_FLAGS);
  b->state = b->keymap ? xkb_state_new(b->keymap) : NULL;
  munmap(text, size);
}
static void board_key(struct wl_client *c, struct wl_resource *r, uint32_t time, uint32_t code, uint32_t down) {
  Board *b = wl_resource_get_user_data(r);
  struct timespec t;
  (void)c, (void)time;
  clock_gettime(CLOCK_MONOTONIC, &t);
  pthread_mutex_lock(&lock);
  if (count < 4096)
    strokes[count++] = (Stroke){(double)t.tv_sec + (double)t.tv_nsec / 1e9, (int32_t)code, (int32_t)down,
                                b->state ? xkb_state_key_get_utf32(b->state, code + 8) : 0};
  pthread_mutex_unlock(&lock);
}
static void board_modifiers(struct wl_client *c, struct wl_resource *r, uint32_t down, uint32_t latched, uint32_t locked, uint32_t layout) {
  Board *b = wl_resource_get_user_data(r);
  (void)c;
  if (b->state) xkb_state_update_mask(b->state, down, latched, locked, 0, 0, layout);
}
static void gone(struct wl_client *c, struct wl_resource *r) { (void)c; wl_resource_destroy(r); }
static const struct {
  void (*keymap)(struct wl_client *, struct wl_resource *, uint32_t, int, uint32_t);
  void (*key)(struct wl_client *, struct wl_resource *, uint32_t, uint32_t, uint32_t);
  void (*modifiers)(struct wl_client *, struct wl_resource *, uint32_t, uint32_t, uint32_t, uint32_t);
  void (*destroy)(struct wl_client *, struct wl_resource *);
} board_does = {board_keymap, board_key, board_modifiers, gone};

static const struct wl_interface *none[8];
static const struct wl_message board_requests[] = {
    {"keymap", "uhu", none}, {"key", "uuu", none}, {"modifiers", "uuuu", none}, {"destroy", "", none}};
static const struct wl_interface board_interface = {"zwp_virtual_keyboard_v1", 1, 4, board_requests, 0, NULL};
static const struct wl_interface *board_types[] = {&wl_seat_interface, &board_interface};
static const struct wl_message boards_requests[] = {{"create_virtual_keyboard", "on", board_types}};
static const struct wl_interface boards_interface = {"zwp_virtual_keyboard_manager_v1", 1, 1, boards_requests, 0, NULL};

static void unplug(struct wl_resource *r) {
  Board *b = wl_resource_get_user_data(r);
  xkb_state_unref(b->state);
  xkb_keymap_unref(b->keymap);
  free(b);
}
static void make_board(struct wl_client *c, struct wl_resource *r, struct wl_resource *seat, uint32_t id) {
  (void)r, (void)seat;
  struct wl_resource *made = wl_resource_create(c, &board_interface, 1, id);
  wl_resource_set_implementation(made, &board_does, calloc(1, sizeof(Board)), unplug);
  pthread_mutex_lock(&lock);
  boards_made++;
  pthread_mutex_unlock(&lock);
}
static const struct {
  void (*create)(struct wl_client *, struct wl_resource *, struct wl_resource *, uint32_t);
} boards_do = {make_board};
static void bind_boards(struct wl_client *c, void *d, uint32_t version, uint32_t id) {
  wl_resource_set_implementation(wl_resource_create(c, &boards_interface, (int)version, id), &boards_do, d, NULL);
}

static void tell_keymap(struct wl_resource *keyboard) {
  size_t size = strlen(keymap_text) + 1;
  int fd = memfd_create("keymap", MFD_CLOEXEC);
  if (write(fd, keymap_text, size) == (ssize_t)size)
    wl_keyboard_send_keymap(keyboard, WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1, fd, (uint32_t)size);
  close(fd);
}
static const struct wl_keyboard_interface keyboard_does = {.release = gone};
static void forget(struct wl_resource *r) { wl_list_remove(wl_resource_get_link(r)); }
static void get_keyboard(struct wl_client *c, struct wl_resource *r, uint32_t id) {
  struct wl_resource *k = wl_resource_create(c, &wl_keyboard_interface, wl_resource_get_version(r), id);
  wl_resource_set_implementation(k, &keyboard_does, NULL, forget);
  wl_list_insert(&keyboards, wl_resource_get_link(k));
  tell_keymap(k);
}
static void no_such(struct wl_client *c, struct wl_resource *r, uint32_t id) { (void)c, (void)r, (void)id; }
static const struct wl_seat_interface seat_does = {no_such, get_keyboard, no_such, gone};
static void bind_seat(struct wl_client *c, void *d, uint32_t version, uint32_t id) {
  struct wl_resource *r = wl_resource_create(c, &wl_seat_interface, (int)version, id);
  wl_resource_set_implementation(r, &seat_does, d, NULL);
  wl_seat_send_capabilities(r, WL_SEAT_CAPABILITY_KEYBOARD);
}

static char *text_of(const char *layouts) {
  struct xkb_rule_names names = {.rules = "evdev", .model = "pc105", .layout = layouts};
  struct xkb_keymap *m = xkb_keymap_new_from_names(context, &names, XKB_KEYMAP_COMPILE_NO_FLAGS);
  char *text = m ? xkb_keymap_get_as_string(m, XKB_KEYMAP_FORMAT_TEXT_V1) : NULL;
  xkb_keymap_unref(m);
  return text;
}

/* Everything of Wayland's is touched on its own thread only. */
static int woken(int fd, uint32_t mask, void *d) {
  char *text;
  (void)mask, (void)d;
  if (read(fd, &text, sizeof text) != sizeof text) return 0;
  if (text == NULL) {
    wl_display_terminate(display);
    return 0;
  }
  free(keymap_text);
  keymap_text = text;
  struct wl_resource *k;
  wl_resource_for_each(k, &keyboards) tell_keymap(k);
  return 0;
}
static void *run(void *d) {
  wl_display_run(display);
  return d;
}

/* The name of its socket, or NULL. */
const char *desktop_start(const char *layouts) {
  wl_list_init(&keyboards);
  count = boards_made = 0;
  context = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
  keymap_text = text_of(layouts);
  display = wl_display_create();
  if (keymap_text == NULL || display == NULL || pipe(wake) != 0) return NULL;
  const char *name = wl_display_add_socket_auto(display);
  wl_global_create(display, &wl_seat_interface, 1, NULL, bind_seat);
  wl_global_create(display, &boards_interface, 1, NULL, bind_boards);
  waker = wl_event_loop_add_fd(wl_display_get_event_loop(display), wake[0], WL_EVENT_READABLE, woken, NULL);
  if (name == NULL || pthread_create(&thread, NULL, run, NULL) != 0) return NULL;
  return name;
}

static void say(char *text) {
  if (write(wake[1], &text, sizeof text) != sizeof text) abort();
}
void desktop_layouts(const char *layouts) { say(text_of(layouts)); }

void desktop_stop(void) {
  say(NULL);
  pthread_join(thread, NULL);
  wl_event_source_remove(waker);
  wl_display_destroy_clients(display);
  wl_display_destroy(display);
  close(wake[0]), close(wake[1]);
  free(keymap_text);
  xkb_context_unref(context);
}

/* The nth so far. 0 if there have not been that many. */
int desktop_stroke(int n, double *at, int32_t *code, int32_t *down, uint32_t *character) {
  pthread_mutex_lock(&lock);
  int there = n < count;
  if (there) *at = strokes[n].at, *code = strokes[n].code, *down = strokes[n].down, *character = strokes[n].character;
  pthread_mutex_unlock(&lock);
  return there;
}
int desktop_boards(void) {
  pthread_mutex_lock(&lock);
  int n = boards_made;
  pthread_mutex_unlock(&lock);
  return n;
}
