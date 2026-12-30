/* The few things the window needs that cannot be called from Haskell as they
   are: macros, structs passed by value, and cleaning up after callbacks. */
#include <HsFFI.h>
#include <gtk/gtk.h>

PangoFontDescription *pd_describe(const char *font, PangoFontMap *map);

static void let_go(gpointer callback, GClosure *closure) {
  (void)closure;
  hs_free_fun_ptr((HsFunPtr)callback);
}

/* The callback itself is the user data, so that it is freed with its signal. */
void ui_connect(gpointer object, const char *signal, GCallback callback) {
  g_signal_connect_data(object, signal, callback, (gpointer)callback, let_go, 0);
}

static void let_go_source(gpointer callback) {
  hs_free_fun_ptr((HsFunPtr)callback);
}

void ui_every(guint ms, GSourceFunc callback) {
  g_timeout_add_full(G_PRIORITY_DEFAULT, ms, callback, (gpointer)callback,
                     let_go_source);
}

/* Takes a copy of the pixels. */
GdkTexture *ui_texture(const guint8 *rgb, int width, int height) {
  GBytes *bytes = g_bytes_new(rgb, (gsize)width * height * 3);
  GdkTexture *t = gdk_memory_texture_new(width, height, GDK_MEMORY_R8G8B8,
                                         bytes, (gsize)width * 3);
  g_bytes_unref(bytes);
  return t;
}

void ui_set_colour(GtkColorDialogButton *button, int r, int g, int b) {
  GdkRGBA c = {r / 255.0f, g / 255.0f, b / 255.0f, 1};
  gtk_color_dialog_button_set_rgba(button, &c);
}

void ui_get_colour(GtkColorDialogButton *button, int rgb[3]) {
  const GdkRGBA *c = gtk_color_dialog_button_get_rgba(button);
  rgb[0] = (int)(c->red * 255 + 0.5f);
  rgb[1] = (int)(c->green * 255 + 0.5f);
  rgb[2] = (int)(c->blue * 255 + 0.5f);
}

/* Shows the font that is really used, which may be one of several asked for. */
void ui_set_font(GtkFontDialogButton *button, const char *font) {
  PangoFontMap *map = pango_cairo_font_map_get_default();
  PangoFontDescription *d = pd_describe(font, map);
  PangoContext *context = pango_font_map_create_context(map);
  PangoFont *found = pango_font_map_load_font(map, context, d);
  if (found != NULL) {
    pango_font_description_free(d);
    d = pango_font_describe(found);
    g_object_unref(found);
  }
  g_object_unref(context);
  gtk_font_dialog_button_set_font_desc(button, d);
  pango_font_description_free(d);
}

/* Without the size, which is set on its own. Free with g_free. */
char *ui_get_font(GtkFontDialogButton *button) {
  PangoFontDescription *d = pango_font_description_copy(
      gtk_font_dialog_button_get_font_desc(button));
  pango_font_description_unset_fields(d, PANGO_FONT_MASK_SIZE);
  char *name = pango_font_description_to_string(d);
  pango_font_description_free(d);
  return name;
}

/* Such as "<Control>c", for when the widget or something in it has the focus. */
void ui_shortcut(GtkWidget *widget, const char *keys, GtkShortcutFunc callback) {
  GtkEventController *c = gtk_shortcut_controller_new();
  gtk_shortcut_controller_add_shortcut(
      GTK_SHORTCUT_CONTROLLER(c),
      gtk_shortcut_new(gtk_shortcut_trigger_parse_string(keys),
                       gtk_callback_action_new(callback, (gpointer)callback,
                                               let_go_source)));
  gtk_widget_add_controller(widget, c);
}

/* Dragging carries the number of the key it started from. */
GtkEventController *ui_drag_source(void) {
  GtkDragSource *s = gtk_drag_source_new();
  gtk_drag_source_set_actions(s, GDK_ACTION_MOVE);
  /* Ahead of the button it sits on, which would take the press for a click. */
  gtk_event_controller_set_propagation_phase(GTK_EVENT_CONTROLLER(s),
                                             GTK_PHASE_CAPTURE);
  return GTK_EVENT_CONTROLLER(s);
}

GdkContentProvider *ui_carry_int(int n) {
  return gdk_content_provider_new_typed(G_TYPE_INT, n);
}

GtkEventController *ui_drop_int(void) {
  return GTK_EVENT_CONTROLLER(gtk_drop_target_new(G_TYPE_INT, GDK_ACTION_MOVE));
}

/* Files from a file manager or a browser. */
GtkEventController *ui_drop_files(void) {
  return GTK_EVENT_CONTROLLER(
      gtk_drop_target_new(GDK_TYPE_FILE_LIST, GDK_ACTION_COPY));
}

char *ui_first_file(const GValue *value) {
  GSList *files = gdk_file_list_get_files(g_value_get_boxed(value));
  char *path = files ? g_file_get_path(files->data) : NULL;
  g_slist_free(files);
  return path;
}

void ui_pick_icon(GtkWindow *window, const char *near, GAsyncReadyCallback done) {
  GtkFileDialog *dialog = gtk_file_dialog_new();
  gtk_file_dialog_set_title(dialog, "Choose a Picture");
  GtkFileFilter *pictures = gtk_file_filter_new();
  gtk_file_filter_set_name(pictures, "Pictures");
  static const char *kinds[] = {"webp", "gif", "png", "jpg", "jpeg", "svg",
                                "bmp",  "tif", "tiff", "tga"};
  for (gsize i = 0; i < G_N_ELEMENTS(kinds); i++)
    gtk_file_filter_add_suffix(pictures, kinds[i]);
  GListStore *filters = g_list_store_new(GTK_TYPE_FILE_FILTER);
  g_list_store_append(filters, pictures);
  gtk_file_dialog_set_filters(dialog, G_LIST_MODEL(filters));
  if (near[0]) {
    GFile *file = g_file_new_for_path(near), *folder = g_file_get_parent(file);
    if (folder && g_file_query_exists(folder, NULL))
      gtk_file_dialog_set_initial_folder(dialog, folder);
    g_clear_object(&folder);
    g_object_unref(file);
  }
  gtk_file_dialog_open(dialog, window, NULL, done, NULL);
  g_object_unref(pictures);
  g_object_unref(filters);
  g_object_unref(dialog);
}

char *ui_picked_icon(GtkFileDialog *dialog, GAsyncResult *result) {
  GFile *file = gtk_file_dialog_open_finish(dialog, result, NULL);
  if (file == NULL) return NULL; /* cancelled */
  char *path = g_file_get_path(file);
  g_object_unref(file);
  return path;
}

char *ui_buffer_text(GtkTextBuffer *buffer) {
  GtkTextIter a, b;
  gtk_text_buffer_get_bounds(buffer, &a, &b);
  return gtk_text_buffer_get_text(buffer, &a, &b, FALSE);
}

void ui_css(const char *css) {
  GtkCssProvider *p = gtk_css_provider_new();
  gtk_css_provider_load_from_string(p, css);
  gtk_style_context_add_provider_for_display(
      gdk_display_get_default(), GTK_STYLE_PROVIDER(p),
      GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
  g_object_unref(p);
}

/* So that the request is sent before this process ends. */
void ui_flush(GApplication *app) {
  GDBusConnection *bus = g_application_get_dbus_connection(app);
  if (bus) g_dbus_connection_flush_sync(bus, NULL, NULL);
}

void ui_notify(GApplication *app, const char *title, const char *body) {
  GNotification *n = g_notification_new(title);
  g_notification_set_body(n, body);
  g_application_send_notification(app, "powerdeck", n);
  g_object_unref(n);
}

/* Sees every key before anything in the window does. The callback gets whether
   it went down, its number, XKB name, character and modifiers, and says whether
   to keep it from the rest. */
typedef int (*KeyCallback)(int down, int code, const char *name, int character,
                           int modifiers);

static int key_event(GtkEventController *c, int down, guint keyval, guint code,
                     GdkModifierType state, KeyCallback callback) {
  /* Caps Lock and Num Lock are not held by anyone. */
  int held = (state & GDK_CONTROL_MASK ? 1 : 0) | (state & GDK_ALT_MASK ? 2 : 0) |
             (state & GDK_SHIFT_MASK ? 4 : 0) | (state & GDK_SUPER_MASK ? 8 : 0);
  /* With Ctrl held, the character is still the one on the key. */
  guint32 character = gdk_keyval_to_unicode(keyval);
  const char *name = gdk_keyval_name(keyval);
  (void)c;
  return callback(down, (int)code, name ? name : "", (int)character, held);
}

static gboolean key_down(GtkEventController *c, guint keyval, guint code,
                         GdkModifierType state, gpointer callback) {
  return key_event(c, 1, keyval, code, state, (KeyCallback)callback);
}

static void key_up(GtkEventController *c, guint keyval, guint code,
                   GdkModifierType state, gpointer callback) {
  key_event(c, 0, keyval, code, state, (KeyCallback)callback);
}

void ui_on_every_key(GtkWidget *window, KeyCallback callback) {
  GtkEventController *c = gtk_event_controller_key_new();
  gtk_event_controller_set_propagation_phase(c, GTK_PHASE_CAPTURE);
  g_signal_connect(c, "key-pressed", G_CALLBACK(key_down), (gpointer)callback);
  g_signal_connect(c, "key-released", G_CALLBACK(key_up), (gpointer)callback);
  gtk_widget_add_controller(window, c);
}

/* Asks the desktop to leave its own shortcuts alone. It may refuse. */
void ui_keep_shortcuts(GtkWindow *window, int keep) {
  GdkSurface *s = gtk_native_get_surface(GTK_NATIVE(window));
  if (s == NULL || !GDK_IS_TOPLEVEL(s)) return;
  if (keep)
    gdk_toplevel_inhibit_system_shortcuts(GDK_TOPLEVEL(s), NULL);
  else
    gdk_toplevel_restore_system_shortcuts(GDK_TOPLEVEL(s));
}

/* Asks for a file of settings: one to read, or if given a name, one to write. */
void ui_pick_settings(GtkWindow *window, const char *name, GAsyncReadyCallback done) {
  GtkFileDialog *dialog = gtk_file_dialog_new();
  GtkFileFilter *kind = gtk_file_filter_new();
  if (g_str_has_suffix(name, ".powerdeck")) {
    gtk_file_filter_set_name(kind, "Pages with pictures (.powerdeck)");
    gtk_file_filter_add_suffix(kind, "powerdeck");
  } else if (name[0]) {
    gtk_file_filter_set_name(kind, "Pages (.json)");
    gtk_file_filter_add_suffix(kind, "json");
  } else {
    gtk_file_filter_set_name(kind, "Pages (.powerdeck, .json)");
    gtk_file_filter_add_suffix(kind, "powerdeck");
    gtk_file_filter_add_suffix(kind, "zip");
    gtk_file_filter_add_suffix(kind, "json");
  }
  GListStore *filters = g_list_store_new(GTK_TYPE_FILE_FILTER);
  g_list_store_append(filters, kind);
  gtk_file_dialog_set_filters(dialog, G_LIST_MODEL(filters));
  if (name[0]) {
    gtk_file_dialog_set_title(dialog, "Export Pages");
    gtk_file_dialog_set_initial_name(dialog, name);
    gtk_file_dialog_save(dialog, window, NULL, done, NULL);
  } else {
    gtk_file_dialog_set_title(dialog, "Import Pages");
    gtk_file_dialog_open(dialog, window, NULL, done, NULL);
  }
  g_object_unref(kind);
  g_object_unref(filters);
  g_object_unref(dialog);
}

char *ui_picked_settings(GtkFileDialog *dialog, GAsyncResult *result, int writing) {
  GFile *file = writing ? gtk_file_dialog_save_finish(dialog, result, NULL)
                        : gtk_file_dialog_open_finish(dialog, result, NULL);
  if (file == NULL) return NULL; /* cancelled */
  char *path = g_file_get_path(file);
  g_object_unref(file);
  return path;
}
