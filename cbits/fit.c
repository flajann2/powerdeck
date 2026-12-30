/* Scaling pictures down to a key. This is where nearly all of the time of
   loading an animation goes, so it is worth doing here. See
   PowerDeck.Image.Resize for what it does. */
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
  int first, count;
  float *weights;
} Taps;

/* Which source pixels make up each of the results along one side, and how much
   of each: a triangle as wide as one result pixel is in the source. */
static Taps *new_taps(int from, int to) {
  float scale = (float)from / (float)to;
  float support = scale > 1 ? scale : 1;
  int most = (int)(2 * support) + 3;
  Taps *taps = malloc(to * sizeof *taps + (size_t)to * most * sizeof(float));
  if (taps == NULL) return NULL;
  float *weights = (float *)(taps + to);
  for (int d = 0; d < to; d++, weights += most) {
    float centre = ((float)d + 0.5f) * scale - 0.5f;
    int first = -1, count = 0;
    float total = 0;
    int start = (int)(centre - support);
    if (start < 0) start = 0;
    for (int k = start; k < from && count < most; k++) {
      float off = (float)k - centre;
      float w = 1 - (off < 0 ? -off : off) / support;
      if (w <= 0) {
        if (count > 0) break;
        continue;
      }
      if (count == 0) first = k;
      weights[count++] = w;
      total += w;
    }
    if (count == 0) {
      first = (int)(centre + 0.5f);
      if (first < 0) first = 0;
      if (first > from - 1) first = from - 1;
      weights[count++] = total = 1;
    }
    for (int i = 0; i < count; i++) weights[i] /= total;
    taps[d] = (Taps){first, count, weights};
  }
  return taps;
}

/* RGBA of w by h to RGB of dw by dh, over a background. 0 if out of memory. */
int pd_fit(const uint8_t *restrict from, int w, int h, int dw, int dh,
           int red, int green, int blue, uint8_t *restrict to) {
  const float under[3] = {(float)red, (float)green, (float)blue};
  Taps *across = new_taps(w, dw), *down = new_taps(h, dh);
  float *line = malloc((size_t)w * 4 * sizeof(float));
  float *narrow = malloc((size_t)dw * 4 * sizeof(float));
  float *sums = calloc((size_t)dw * dh * 4, sizeof(float));
  int ok = across && down && line && narrow && sums;
  int begin = 0;   /* results before this one are complete */
  for (int y = 0; y < h && ok; y++) {
    while (begin < dh && down[begin].first + down[begin].count <= y) begin++;
    if (begin == dh) break;
    if (down[begin].first > y) continue;
    const uint8_t *s = from + (size_t)y * w * 4;
    /* Weighted by alpha, so that clear pixels do not colour their neighbours. */
    for (int x = 0; x < w; x++) {
      float a = (float)s[4 * x + 3] / 255.0f;
      line[4 * x] = (float)s[4 * x] * a;
      line[4 * x + 1] = (float)s[4 * x + 1] * a;
      line[4 * x + 2] = (float)s[4 * x + 2] * a;
      line[4 * x + 3] = a;
    }
    for (int x = 0; x < dw; x++) {
      float sum[4] = {0, 0, 0, 0};
      const float *p = line + 4 * (size_t)across[x].first, *weights = across[x].weights;
      for (int k = 0; k < across[x].count; k++)
        for (int c = 0; c < 4; c++) sum[c] += weights[k] * p[4 * k + c];
      memcpy(narrow + 4 * x, sum, sizeof sum);
    }
    for (int d = begin; d < dh && down[d].first <= y; d++) {
      int k = y - down[d].first;
      if (k >= down[d].count) continue;
      float weight = down[d].weights[k], *out = sums + (size_t)d * dw * 4;
      for (int i = 0; i < dw * 4; i++) out[i] += weight * narrow[i];
    }
  }
  for (int i = 0; i < dw * dh && ok; i++)
    for (int c = 0; c < 3; c++) {
      float v = sums[4 * i + c] + (1 - sums[4 * i + 3]) * under[c];
      to[3 * i + c] = (uint8_t)((v < 0 ? 0 : v > 255 ? 255 : v) + 0.5f);
    }
  free(across), free(down), free(line), free(narrow), free(sums);
  return ok;
}
