#pragma once
/* A status bar icon, the way bars on Linux expect one: a StatusNotifierItem
   with a com.canonical.dbusmenu menu, spoken over GDBus. GTK 4 has none. */
#include <gio/gio.h>

enum { TRAY_OPEN = 1, TRAY_QUIT = 2 };

typedef void (*TrayCallback)(int chosen);

void tray_start(GDBusConnection *bus, TrayCallback chosen);
/* Pixels are RGBA, one square after another, with their sides listed. */
void tray_look(const char *tip, const guint8 *pixels, const int *sides, int count);
/* Whether some bar is there to show it. */
int tray_shown(void);
