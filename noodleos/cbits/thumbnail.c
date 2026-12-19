// A small picture of a picture, for NoodleOS.Thumbnail: read (stb_image),
// made smaller, turned the way up it was taken, and written again as a JPEG,
// or as a PNG where it has see-through parts.
#include <stdlib.h>
#include <string.h>

#define STBI_NO_STDIO
#define STBI_NO_HDR
#define STBI_NO_LINEAR
#define STB_IMAGE_STATIC
#define STB_IMAGE_IMPLEMENTATION
#include <stb_image.h>

#define STBI_WRITE_NO_STDIO
#define STB_IMAGE_WRITE_STATIC
#define STB_IMAGE_WRITE_IMPLEMENTATION
#include <stb_image_write.h>

// An image of more pixels than this isn't read: it's held whole, four bytes a pixel.
#define MOST_PIXELS (100 * 1000 * 1000)

typedef struct { unsigned char *bytes; int length, room; } buffer;

static void append(void *to, void *data, int size) {
  buffer *b = to;
  if (!b->bytes && b->room) return;                 // out of memory earlier
  if (b->length + size > b->room) {
    int room = b->room ? b->room : 16384;
    while (room < b->length + size) room *= 2;
    unsigned char *grown = realloc(b->bytes, room);
    if (!grown) { free(b->bytes); b->bytes = NULL; return; }
    b->bytes = grown; b->room = room;
  }
  memcpy(b->bytes + b->length, data, size);
  b->length += size;
}

// The image (RGBA, w by h) no larger than `most` on its longer side: each
// pixel of the result is the average of the pixels it stands for.
static unsigned char *shrink(const unsigned char *px, int w, int h, int most, int *w2, int *h2) {
  int longer = w > h ? w : h;
  int nw = longer <= most ? w : (int)((long long)w * most / longer), nh = longer <= most ? h : (int)((long long)h * most / longer);
  if (nw < 1) nw = 1;
  if (nh < 1) nh = 1;
  unsigned char *out = malloc((size_t)nw * nh * 4);
  if (!out) return NULL;
  for (int y = 0; y < nh; y++) {
    int y0 = (int)((long long)y * h / nh), y1 = (int)((long long)(y + 1) * h / nh);
    if (y1 <= y0) y1 = y0 + 1;
    for (int x = 0; x < nw; x++) {
      int x0 = (int)((long long)x * w / nw), x1 = (int)((long long)(x + 1) * w / nw);
      if (x1 <= x0) x1 = x0 + 1;
      // (Colour counts by how solid it is: what's see-through has none to add.)
      unsigned long long r = 0, g = 0, b = 0, a = 0;
      for (int yy = y0; yy < y1; yy++) {
        const unsigned char *p = px + ((size_t)yy * w + x0) * 4;
        for (int xx = x0; xx < x1; xx++, p += 4) { r += p[0] * p[3]; g += p[1] * p[3]; b += p[2] * p[3]; a += p[3]; }
      }
      unsigned char *o = out + ((size_t)y * nw + x) * 4;
      unsigned long long n = (unsigned long long)(x1 - x0) * (y1 - y0);
      o[0] = a ? (unsigned char)(r / a) : 0; o[1] = a ? (unsigned char)(g / a) : 0; o[2] = a ? (unsigned char)(b / a) : 0;
      o[3] = (unsigned char)(a / n);
    }
  }
  *w2 = nw; *h2 = nh;
  return out;
}

// The image the way up its EXIF orientation says (1: as it is).
static unsigned char *upright(unsigned char *px, int *w, int *h, int how) {
  if (how < 2 || how > 8) return px;
  int sw = *w, sh = *h, turned = how >= 5, nw = turned ? sh : sw, nh = turned ? sw : sh;
  unsigned char *out = malloc((size_t)nw * nh * 4);
  if (!out) { free(px); return NULL; }
  for (int y = 0; y < nh; y++)
    for (int x = 0; x < nw; x++) {
      int sx, sy;
      switch (how) {
        case 2:  sx = sw - 1 - x; sy = y;          break;   // mirrored
        case 3:  sx = sw - 1 - x; sy = sh - 1 - y; break;   // upside down
        case 4:  sx = x;          sy = sh - 1 - y; break;   // flipped
        case 5:  sx = y;          sy = x;          break;   // mirrored, on its side
        case 6:  sx = y;          sy = sh - 1 - x; break;   // on its side (turn right)
        case 7:  sx = sw - 1 - y; sy = sh - 1 - x; break;   // mirrored, on its other side
        default: sx = sw - 1 - y; sy = x;          break;   // on its other side (turn left)
      }
      memcpy(out + ((size_t)y * nw + x) * 4, px + ((size_t)sy * sw + sx) * 4, 4);
    }
  free(px);
  *w = nw; *h = nh;
  return out;
}

// The thumbnail of the image in `source`: its bytes (to be freed), their
// length in *length, and in *png whether they're a PNG (else a JPEG). NULL
// if the bytes can't be read as an image.
unsigned char *noodleos_thumbnail(const unsigned char *source, int size, int most, int orientation, int quality, int *length, int *png) {
  int w, h, n;
  if (!stbi_info_from_memory(source, size, &w, &h, &n) || w < 1 || h < 1 || (long long)w * h > MOST_PIXELS) return NULL;
  unsigned char *whole = stbi_load_from_memory(source, size, &w, &h, &n, 4);
  if (!whole) return NULL;
  int sw, sh;
  unsigned char *small = shrink(whole, w, h, most, &sw, &sh);
  stbi_image_free(whole);
  if (!small) return NULL;
  small = upright(small, &sw, &sh, orientation);
  if (!small) return NULL;

  int clear = 0;
  for (size_t i = 0, pixels = (size_t)sw * sh; i < pixels && !clear; i++) clear = small[i * 4 + 3] != 255;
  buffer out = { NULL, 0, 0 };
  int written;
  if (clear) written = stbi_write_png_to_func(append, &out, sw, sh, 4, small, sw * 4);
  else {
    for (size_t i = 0, pixels = (size_t)sw * sh; i < pixels; i++) memmove(small + i * 3, small + i * 4, 3);
    written = stbi_write_jpg_to_func(append, &out, sw, sh, 3, small, quality);
  }
  free(small);
  if (!written || !out.bytes) { free(out.bytes); return NULL; }
  *length = out.length; *png = clear;
  return out.bytes;
}
