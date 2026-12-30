#include "tray.h"

#include <unistd.h>

static const char ITEM_PATH[] = "/StatusNotifierItem";
static const char MENU_PATH[] = "/MenuBar";
static const char WATCHER[] = "org.kde.StatusNotifierWatcher";

static const char INTERFACES[] =
    "<node>"
    "<interface name='org.kde.StatusNotifierItem'>"
    "<property name='Category' type='s' access='read'/>"
    "<property name='Id' type='s' access='read'/>"
    "<property name='Title' type='s' access='read'/>"
    "<property name='Status' type='s' access='read'/>"
    "<property name='WindowId' type='i' access='read'/>"
    "<property name='IconName' type='s' access='read'/>"
    "<property name='IconPixmap' type='a(iiay)' access='read'/>"
    "<property name='OverlayIconName' type='s' access='read'/>"
    "<property name='AttentionIconName' type='s' access='read'/>"
    "<property name='ToolTip' type='(sa(iiay)ss)' access='read'/>"
    "<property name='ItemIsMenu' type='b' access='read'/>"
    "<property name='Menu' type='o' access='read'/>"
    "<method name='ContextMenu'><arg type='i' direction='in'/><arg type='i' direction='in'/></method>"
    "<method name='Activate'><arg type='i' direction='in'/><arg type='i' direction='in'/></method>"
    "<method name='SecondaryActivate'><arg type='i' direction='in'/><arg type='i' direction='in'/></method>"
    "<method name='Scroll'><arg type='i' direction='in'/><arg type='s' direction='in'/></method>"
    "<signal name='NewIcon'/><signal name='NewToolTip'/>"
    "</interface>"
    "<interface name='com.canonical.dbusmenu'>"
    "<property name='Version' type='u' access='read'/>"
    "<property name='TextDirection' type='s' access='read'/>"
    "<property name='Status' type='s' access='read'/>"
    "<property name='IconThemePath' type='as' access='read'/>"
    "<method name='GetLayout'><arg type='i' direction='in'/><arg type='i' direction='in'/><arg type='as' direction='in'/>"
    "<arg type='u' direction='out'/><arg type='(ia{sv}av)' direction='out'/></method>"
    "<method name='GetGroupProperties'><arg type='ai' direction='in'/><arg type='as' direction='in'/>"
    "<arg type='a(ia{sv})' direction='out'/></method>"
    "<method name='GetProperty'><arg type='i' direction='in'/><arg type='s' direction='in'/><arg type='v' direction='out'/></method>"
    "<method name='Event'><arg type='i' direction='in'/><arg type='s' direction='in'/><arg type='v' direction='in'/><arg type='u' direction='in'/></method>"
    "<method name='EventGroup'><arg type='a(isvu)' direction='in'/><arg type='ai' direction='out'/></method>"
    "<method name='AboutToShow'><arg type='i' direction='in'/><arg type='b' direction='out'/></method>"
    "<method name='AboutToShowGroup'><arg type='ai' direction='in'/><arg type='ai' direction='out'/><arg type='ai' direction='out'/></method>"
    "<signal name='LayoutUpdated'><arg type='u'/><arg type='i'/></signal>"
    "</interface>"
    "</node>";

static struct {
  GDBusConnection *bus;
  TrayCallback chosen;
  char *name;
  char *tip;
  GVariant *icon;
  gboolean watched;
  gboolean deck, dim;
  guint revision;
} tray;

/* The item -------------------------------------------------------------------*/

static GVariant *item_property(GDBusConnection *c, const gchar *s, const gchar *p,
                               const gchar *i, const gchar *name, GError **e,
                               gpointer d) {
  (void)c, (void)s, (void)p, (void)i, (void)e, (void)d;
  if (g_str_equal(name, "Category")) return g_variant_new_string("Hardware");
  if (g_str_equal(name, "Id")) return g_variant_new_string("powerdeck");
  if (g_str_equal(name, "Title")) return g_variant_new_string("PowerDeck");
  if (g_str_equal(name, "Status")) return g_variant_new_string("Active");
  if (g_str_equal(name, "WindowId")) return g_variant_new_int32(0);
  if (g_str_equal(name, "IconPixmap")) return g_variant_ref(tray.icon);
  if (g_str_equal(name, "ToolTip"))
    return g_variant_new("(s@a(iiay)ss)", "",
                         g_variant_new_array(G_VARIANT_TYPE("(iiay)"), NULL, 0),
                         "PowerDeck", tray.tip);
  if (g_str_equal(name, "ItemIsMenu")) return g_variant_new_boolean(FALSE);
  if (g_str_equal(name, "Menu")) return g_variant_new_object_path(MENU_PATH);
  return g_variant_new_string(""); /* the names of icons we do not have */
}

static void item_call(GDBusConnection *c, const gchar *s, const gchar *p,
                      const gchar *i, const gchar *method, GVariant *args,
                      GDBusMethodInvocation *call, gpointer d) {
  (void)c, (void)s, (void)p, (void)i, (void)args, (void)d;
  g_dbus_method_invocation_return_value(call, NULL);
  if (g_str_equal(method, "Activate") || g_str_equal(method, "SecondaryActivate"))
    tray.chosen(TRAY_OPEN);
}

/* Its menu -------------------------------------------------------------------*/

static const struct { int id; const char *label; } ENTRIES[] = {
    {TRAY_OPEN, "Open PowerDeck"}, {TRAY_DIM, "Dim the Deck"}, {3, NULL}, {TRAY_QUIT, "Quit PowerDeck"}};

static GVariant *entry_properties(int id) {
  GVariantBuilder b;
  g_variant_builder_init(&b, G_VARIANT_TYPE_VARDICT);
  if (id == 0)
    g_variant_builder_add(&b, "{sv}", "children-display", g_variant_new_string("submenu"));
  for (gsize n = 0; n < G_N_ELEMENTS(ENTRIES); n++)
    if (ENTRIES[n].id == id) {
      if (ENTRIES[n].label)
        g_variant_builder_add(&b, "{sv}", "label",
                              g_variant_new_string(id == TRAY_DIM && tray.dim ? "Wake the Deck" : ENTRIES[n].label));
      else
        g_variant_builder_add(&b, "{sv}", "type", g_variant_new_string("separator"));
      if (id == TRAY_DIM && !tray.deck)
        g_variant_builder_add(&b, "{sv}", "enabled", g_variant_new_boolean(FALSE));
    }
  return g_variant_builder_end(&b);
}

static GVariant *entry_layout(int id, int depth) {
  GVariantBuilder children;
  g_variant_builder_init(&children, G_VARIANT_TYPE("av"));
  if (id == 0 && depth != 0)
    for (gsize n = 0; n < G_N_ELEMENTS(ENTRIES); n++)
      g_variant_builder_add(&children, "v", entry_layout(ENTRIES[n].id, 0));
  return g_variant_new("(i@a{sv}av)", id, entry_properties(id), &children);
}

static GVariant *menu_property(GDBusConnection *c, const gchar *s, const gchar *p,
                               const gchar *i, const gchar *name, GError **e,
                               gpointer d) {
  (void)c, (void)s, (void)p, (void)i, (void)e, (void)d;
  if (g_str_equal(name, "Version")) return g_variant_new_uint32(3);
  if (g_str_equal(name, "TextDirection")) return g_variant_new_string("ltr");
  if (g_str_equal(name, "Status")) return g_variant_new_string("normal");
  return g_variant_new_strv(NULL, 0);
}

/* Answers first and acts afterwards, since acting may be quitting. */
static gboolean act(gpointer id) {
  tray.chosen(GPOINTER_TO_INT(id));
  return G_SOURCE_REMOVE;
}

static void menu_event(int id, const char *event) {
  if (g_str_equal(event, "clicked") && (id == TRAY_OPEN || id == TRAY_QUIT || id == TRAY_DIM))
    g_timeout_add(50, act, GINT_TO_POINTER(id));
}

static void menu_call(GDBusConnection *c, const gchar *s, const gchar *p,
                      const gchar *i, const gchar *method, GVariant *args,
                      GDBusMethodInvocation *call, gpointer d) {
  (void)c, (void)s, (void)p, (void)i, (void)d;
  GVariant *answer = NULL;
  if (g_str_equal(method, "GetLayout")) {
    int parent, depth;
    g_variant_get(args, "(iias)", &parent, &depth, NULL);
    answer = g_variant_new("(u@(ia{sv}av))", tray.revision + 1, entry_layout(parent, depth));
  } else if (g_str_equal(method, "GetGroupProperties")) {
    GVariantBuilder b;
    GVariantIter *ids;
    int id, any = 0;
    g_variant_builder_init(&b, G_VARIANT_TYPE("a(ia{sv})"));
    g_variant_get(args, "(aias)", &ids, NULL);
    while (g_variant_iter_next(ids, "i", &id)) {
      g_variant_builder_add(&b, "(i@a{sv})", id, entry_properties(id));
      any = 1;
    }
    g_variant_iter_free(ids);
    for (gsize n = 0; !any && n < G_N_ELEMENTS(ENTRIES); n++) /* none means all */
      g_variant_builder_add(&b, "(i@a{sv})", ENTRIES[n].id, entry_properties(ENTRIES[n].id));
    answer = g_variant_new("(a(ia{sv}))", &b);
  } else if (g_str_equal(method, "GetProperty")) {
    int id;
    const char *name;
    g_variant_get(args, "(i&s)", &id, &name);
    GVariant *all = g_variant_ref_sink(entry_properties(id));
    GVariant *one = g_variant_lookup_value(all, name, NULL);
    g_variant_unref(all);
    if (one == NULL) {
      g_dbus_method_invocation_return_error(call, G_DBUS_ERROR, G_DBUS_ERROR_INVALID_ARGS,
                                            "No such property");
      return;
    }
    answer = g_variant_new("(v)", one);
    g_variant_unref(one);
  } else if (g_str_equal(method, "Event")) {
    int id;
    const char *event;
    g_variant_get(args, "(i&svu)", &id, &event, NULL, NULL);
    menu_event(id, event);
  } else if (g_str_equal(method, "EventGroup")) {
    GVariantIter *events;
    int id;
    const char *event;
    g_variant_get(args, "(a(isvu))", &events);
    while (g_variant_iter_next(events, "(i&svu)", &id, &event, NULL, NULL))
      menu_event(id, event);
    g_variant_iter_free(events);
    answer = g_variant_new("(@ai)", g_variant_new_array(G_VARIANT_TYPE_INT32, NULL, 0));
  } else if (g_str_equal(method, "AboutToShow")) {
    answer = g_variant_new("(b)", FALSE);
  } else if (g_str_equal(method, "AboutToShowGroup")) {
    answer = g_variant_new("(@ai@ai)", g_variant_new_array(G_VARIANT_TYPE_INT32, NULL, 0),
                           g_variant_new_array(G_VARIANT_TYPE_INT32, NULL, 0));
  }
  g_dbus_method_invocation_return_value(call, answer);
}

/* Being there ----------------------------------------------------------------*/

static void registered(GObject *bus, GAsyncResult *result, gpointer d) {
  (void)d;
  GVariant *v = g_dbus_connection_call_finish(G_DBUS_CONNECTION(bus), result, NULL);
  tray.watched = v != NULL;
  g_clear_pointer(&v, g_variant_unref);
}

/* Also when a bar is restarted, which then needs telling again. */
static void watcher_came(GDBusConnection *bus, const gchar *name, const gchar *owner,
                         gpointer d) {
  (void)name, (void)owner, (void)d;
  /* A Flatpak may not own that name. Then we go by our connection alone, and
     say where on it the item is, as libappindicator does. */
  g_dbus_connection_call(bus, WATCHER, "/StatusNotifierWatcher", WATCHER,
                         "RegisterStatusNotifierItem", g_variant_new("(s)", tray.name ? tray.name : ITEM_PATH),
                         NULL, G_DBUS_CALL_FLAGS_NONE, -1, NULL, registered, NULL);
}

static void watcher_went(GDBusConnection *bus, const gchar *name, gpointer d) {
  (void)bus, (void)name, (void)d;
  tray.watched = FALSE;
}

static void look_for_bar(GDBusConnection *bus, const gchar *name, gpointer d) {
  (void)name, (void)d;
  g_bus_watch_name_on_connection(bus, WATCHER, G_BUS_NAME_WATCHER_FLAGS_NONE,
                                 watcher_came, watcher_went, NULL, NULL);
}

void tray_start(GDBusConnection *bus, TrayCallback chosen) {
  static const GDBusInterfaceVTable item = {item_call, item_property, NULL, {0}};
  static const GDBusInterfaceVTable menu = {menu_call, menu_property, NULL, {0}};
  if (bus == NULL || tray.icon == NULL) return;
  GDBusNodeInfo *node = g_dbus_node_info_new_for_xml(INTERFACES, NULL);
  tray.bus = bus;
  tray.chosen = chosen;
  g_dbus_connection_register_object(bus, ITEM_PATH, node->interfaces[0], &item, NULL, NULL, NULL);
  g_dbus_connection_register_object(bus, MENU_PATH, node->interfaces[1], &menu, NULL, NULL, NULL);
  g_dbus_node_info_unref(node);
  if (g_file_test("/.flatpak-info", G_FILE_TEST_EXISTS)) {
    look_for_bar(bus, NULL, NULL);
  } else {
    tray.name = g_strdup_printf("org.kde.StatusNotifierItem-%d-1", (int)getpid());
    g_bus_own_name_on_connection(bus, tray.name, G_BUS_NAME_OWNER_FLAGS_NONE,
                                 look_for_bar, NULL, NULL, NULL);
  }
}

void tray_look(const char *tip, const guint8 *pixels, const int *sides, int count) {
  GVariantBuilder b;
  g_variant_builder_init(&b, G_VARIANT_TYPE("a(iiay)"));
  for (int n = 0; n < count; n++) {
    gsize size = (gsize)sides[n] * sides[n] * 4;
    guint8 *argb = g_malloc(size); /* in network order, as the protocol has it */
    for (gsize i = 0; i < size; i += 4) {
      argb[i] = pixels[i + 3];
      argb[i + 1] = pixels[i];
      argb[i + 2] = pixels[i + 1];
      argb[i + 3] = pixels[i + 2];
    }
    g_variant_builder_add(&b, "(ii@ay)", sides[n], sides[n],
                          g_variant_new_fixed_array(G_VARIANT_TYPE_BYTE, argb, size, 1));
    g_free(argb);
    pixels += size;
  }
  g_clear_pointer(&tray.icon, g_variant_unref);
  tray.icon = g_variant_ref_sink(g_variant_builder_end(&b));
  g_free(tray.tip);
  tray.tip = g_strdup(tip);
  if (tray.bus != NULL)
    for (int n = 0; n < 2; n++)
      g_dbus_connection_emit_signal(tray.bus, NULL, ITEM_PATH, "org.kde.StatusNotifierItem",
                                    n ? "NewIcon" : "NewToolTip", NULL, NULL);
}

void tray_dim(int there, int dim) {
  if (tray.deck == !!there && tray.dim == !!dim) return;
  tray.deck = !!there;
  tray.dim = !!dim;
  tray.revision++;
  if (tray.bus != NULL)
    g_dbus_connection_emit_signal(tray.bus, NULL, MENU_PATH, "com.canonical.dbusmenu", "LayoutUpdated",
                                  g_variant_new("(ui)", tray.revision + 1, 0), NULL);
}

int tray_shown(void) { return tray.watched; }
