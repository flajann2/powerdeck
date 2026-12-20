/* WebPAnimDecoder's constructors are inline functions taking structs, which
   the Haskell FFI cannot call directly. Still images decode as one frame. */
#include <stddef.h>
#include <stdint.h>
#include <webp/demux.h>

WebPAnimDecoder *sd_webp_open(const uint8_t *bytes, size_t size,
                              uint32_t info[4]) {
  WebPAnimDecoderOptions options;
  WebPAnimInfo found;
  WebPData data = {bytes, size};
  if (!WebPAnimDecoderOptionsInit(&options)) return NULL;
  options.color_mode = MODE_RGBA;
  options.use_threads = 0;
  WebPAnimDecoder *decoder = WebPAnimDecoderNew(&data, &options);
  if (decoder == NULL) return NULL;
  if (!WebPAnimDecoderGetInfo(decoder, &found)) {
    WebPAnimDecoderDelete(decoder);
    return NULL;
  }
  info[0] = found.canvas_width;
  info[1] = found.canvas_height;
  info[2] = found.loop_count;
  info[3] = found.frame_count;
  return decoder;
}
