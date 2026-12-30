/* Text labels and SVG icons, drawn with Pango and librsvg into RGBA pixels. */
#include <fontconfig/fontconfig.h>

#include <fontconfig/fcfreetype.h> /* needs the one above first */
#include <librsvg/rsvg.h>
#include <pango/pangocairo.h>
#include <pango/pangofc-fontmap.h>
#include <stdint.h>
#include <string.h>

/* Cairo keeps native-endian, premultiplied ARGB; everyone else wants RGBA. */
static int finish(cairo_surface_t *surface, int side, uint8_t *out) {
  cairo_surface_flush(surface);
  int ok = cairo_surface_status(surface) == CAIRO_STATUS_SUCCESS;
  if (ok) {
    const uint8_t *pixels = cairo_image_surface_get_data(surface);
    int stride = cairo_image_surface_get_stride(surface);
    for (int y = 0; y < side; y++)
      for (int x = 0; x < side; x++) {
        uint32_t p;
        memcpy(&p, pixels + y * stride + x * 4, 4);
        uint32_t a = p >> 24;
        uint8_t *q = out + (y * side + x) * 4;
        for (int c = 0; c < 3; c++) {
          uint32_t v = (p >> (16 - 8 * c)) & 255;
          q[c] = a ? (v * 255 + a / 2) / a : 0;
        }
        q[3] = a;
      }
  }
  cairo_surface_destroy(surface);
  return ok;
}

int pd_svg(const uint8_t *bytes, size_t size, int side, uint8_t *out) {
  RsvgHandle *svg = rsvg_handle_new_from_data(bytes, size, NULL);
  if (svg == NULL) return 0;
  cairo_surface_t *surface =
      cairo_image_surface_create(CAIRO_FORMAT_ARGB32, side, side);
  cairo_t *cr = cairo_create(surface);
  RsvgRectangle all = {0, 0, side, side};
  int ok = rsvg_handle_render_document(svg, cr, &all, NULL);
  cairo_destroy(cr);
  g_object_unref(svg);
  return finish(surface, side, out) && ok;
}

int pd_colour(const char *text, uint8_t rgb[3]) {
  PangoColor c;
  if (!pango_color_parse(&c, text)) return 0;
  rgb[0] = c.red >> 8;
  rgb[1] = c.green >> 8;
  rgb[2] = c.blue >> 8;
  return 1;
}

/* Also used by the window, so not static.
   A font can be given as a file, installed or not, or as a family name. */
PangoFontDescription *pd_describe(const char *font, PangoFontMap *map) {
  if (font[0] == '/') {
    int faces;
    FcPattern *found =
        FcFreeTypeQuery((const FcChar8 *)font, 0, NULL, &faces);
    if (found != NULL) {
      if (FcConfigAppFontAddFile(NULL, (const FcChar8 *)font))
        pango_fc_font_map_config_changed(PANGO_FC_FONT_MAP(map));
      PangoFontDescription *d = pango_fc_font_description_from_pattern(found, FALSE);
      FcPatternDestroy(found);
      return d;
    }
    font = "";
  }
  return pango_font_description_from_string(font[0] ? font : "Roboto, Sans");
}

/* across: -1 left, 0 centre, 1 right. down: 0 top to 4 bottom. */
int pd_text(const char *text, const char *font, int pixels,
            const uint8_t rgb[3], int across, int down, int edge,
            int side, uint8_t *out) {
  cairo_surface_t *surface =
      cairo_image_surface_create(CAIRO_FORMAT_ARGB32, side, side);
  cairo_t *cr = cairo_create(surface);
  PangoFontMap *map = pango_cairo_font_map_get_default();
  PangoLayout *layout = pango_cairo_create_layout(cr);
  PangoFontDescription *d = pd_describe(font, map);
  pango_font_description_set_absolute_size(d, pixels * PANGO_SCALE);
  pango_layout_set_font_description(layout, d);
  pango_font_description_free(d);
  pango_layout_set_text(layout, text, -1);
  pango_layout_set_alignment(layout, across < 0   ? PANGO_ALIGN_LEFT
                                     : across > 0 ? PANGO_ALIGN_RIGHT
                                                  : PANGO_ALIGN_CENTER);
  int w, h;
  pango_layout_get_pixel_size(layout, &w, &h);
  cairo_move_to(cr, (side - w) * (across + 1) / 2.0, (side - h) * down / 4.0);
  /* An edge keeps the label readable over any picture. */
  cairo_save(cr);
  cairo_set_line_join(cr, CAIRO_LINE_JOIN_ROUND);
  cairo_set_line_width(cr, edge);
  pango_cairo_layout_path(cr, layout);
  /* Black, or white around dark letters. */
  if (77 * rgb[0] + 150 * rgb[1] + 29 * rgb[2] < 80 * 256) cairo_set_source_rgb(cr, 1, 1, 1);
  cairo_stroke(cr);
  cairo_restore(cr);
  cairo_set_source_rgb(cr, rgb[0] / 255.0, rgb[1] / 255.0, rgb[2] / 255.0);
  cairo_move_to(cr, (side - w) * (across + 1) / 2.0, (side - h) * down / 4.0);
  pango_cairo_show_layout(cr, layout);
  g_object_unref(layout);
  cairo_destroy(cr);
  return finish(surface, side, out);
}

/* The file behind a font, for programs that only know files. Free with free. */
char *pd_font_file(const char *font) {
  PangoFontMap *map = pango_cairo_font_map_get_default();
  PangoContext *context = pango_font_map_create_context(map);
  PangoFontDescription *d = pd_describe(font, map);
  PangoFont *found = pango_font_map_load_font(map, context, d);
  FcPattern *pattern = NULL;
  FcChar8 *file = NULL;
  char *copy = NULL;
  if (found != NULL && PANGO_IS_FC_FONT(found)) {
    g_object_get(found, "pattern", &pattern, NULL);
    if (pattern && FcPatternGetString(pattern, FC_FILE, 0, &file) == FcResultMatch)
      copy = strdup((const char *)file);
  }
  g_clear_object(&found);
  pango_font_description_free(d);
  g_object_unref(context);
  return copy;
}
