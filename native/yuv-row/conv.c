/* I420 row -> X8R8G8B8 screen row, BT.601 limited range, bit-exact with glass %YCC-RGB:
   c = 298(Y-16), d = U-128, e = V-128; r = (c+409e+128)>>8, g = (c-100d-208e+128)>>8,
   b = (c+516d+128)>>8, each clamped to 0..255.  Arguments in the block at 0x0F4FF0C0 (u32):
   +0 Y of the first pixel  +4 the chroma row's U  +8 its V  +12 x of the first pixel
   +16 pixels  +20 destination  +24 K: each pixel K times across
   +28 bytes a destination pixel: 4, a raw X8R8G8B8 word (the screen); 8, a Modus pixel vector's
       slot, the word as a fixnum (value << 1); 2, A WHOLE FRAME as packed YUYV (a video plane's
       4:2:2): +0 Y +4 U +8 V (the frame's planes), +12 width (even) +16 height +20 destination
       +24 Y's stride +32 U's and V's stride +36 the destination's stride; chroma rows repeat in
       pairs (4:2:0 to 4:2:2). */
#include <emmintrin.h>
#include <stdint.h>

static inline int clamp(int v) { return v < 0 ? 0 : v > 255 ? 255 : v; }
static inline uint32_t px1(int y, int u, int v) {
  int c = 298 * (y - 16), d = u - 128, e = v - 128;
  return (uint32_t)clamp((c + 409 * e + 128) >> 8) << 16 | (uint32_t)clamp((c - 100 * d - 208 * e + 128) >> 8) << 8
         | (uint32_t)clamp((c + 516 * d + 128) >> 8);
}

static inline void store4(__m128i w, void *out, int wide) {
  if (!wide) { _mm_storeu_si128((__m128i *)out, w); return; }
  const __m128i z = _mm_setzero_si128();
  _mm_storeu_si128((__m128i *)out, _mm_slli_epi64(_mm_unpacklo_epi32(w, z), 1));
  _mm_storeu_si128((__m128i *)out + 1, _mm_slli_epi64(_mm_unpackhi_epi32(w, z), 1));
}

/* 8 pixels: Y (8 x u16, y-16), D and E (8 x u16, already per pixel) -> 8 pixels at OUT */
static inline void conv8(__m128i y, __m128i d, __m128i e, uint8_t *out, int wide) {
  const __m128i k_r = _mm_set1_epi32(298 | (409 << 16));            /* (c,e).(298,409) */
  const __m128i k_b = _mm_set1_epi32(298 | (516 << 16));            /* (c,d).(298,516) */
  const __m128i k_g1 = _mm_set1_epi32(298 | ((-100 & 0xffff) << 16)); /* (c,d).(298,-100) */
  const __m128i k_g2 = _mm_set1_epi32((-208 & 0xffff) | (128 << 16)); /* (e,1).(-208,128) */
  const __m128i r128 = _mm_set1_epi32(128), one = _mm_set1_epi16(1), z = _mm_setzero_si128();
  __m128i ye_l = _mm_unpacklo_epi16(y, e), ye_h = _mm_unpackhi_epi16(y, e);
  __m128i yd_l = _mm_unpacklo_epi16(y, d), yd_h = _mm_unpackhi_epi16(y, d);
  __m128i e1_l = _mm_unpacklo_epi16(e, one), e1_h = _mm_unpackhi_epi16(e, one);
  __m128i r_l = _mm_srai_epi32(_mm_add_epi32(_mm_madd_epi16(ye_l, k_r), r128), 8);
  __m128i r_h = _mm_srai_epi32(_mm_add_epi32(_mm_madd_epi16(ye_h, k_r), r128), 8);
  __m128i b_l = _mm_srai_epi32(_mm_add_epi32(_mm_madd_epi16(yd_l, k_b), r128), 8);
  __m128i b_h = _mm_srai_epi32(_mm_add_epi32(_mm_madd_epi16(yd_h, k_b), r128), 8);
  __m128i g_l = _mm_srai_epi32(_mm_add_epi32(_mm_madd_epi16(yd_l, k_g1), _mm_madd_epi16(e1_l, k_g2)), 8);
  __m128i g_h = _mm_srai_epi32(_mm_add_epi32(_mm_madd_epi16(yd_h, k_g1), _mm_madd_epi16(e1_h, k_g2)), 8);
  __m128i r = _mm_packus_epi16(_mm_packs_epi32(r_l, r_h), z);   /* 8 bytes, clamped 0..255 */
  __m128i g = _mm_packus_epi16(_mm_packs_epi32(g_l, g_h), z);
  __m128i b = _mm_packus_epi16(_mm_packs_epi32(b_l, b_h), z);
  __m128i bg = _mm_unpacklo_epi8(b, g), r0 = _mm_unpacklo_epi8(r, z);
  store4(_mm_unpacklo_epi16(bg, r0), out, wide);
  store4(_mm_unpackhi_epi16(bg, r0), out + (wide ? 32 : 16), wide);
}

static void yuyv_frame(volatile uint32_t *blk) {
  const uint8_t *Y = (const uint8_t *)(uintptr_t)blk[0];
  const uint8_t *U = (const uint8_t *)(uintptr_t)blk[1];
  const uint8_t *V = (const uint8_t *)(uintptr_t)blk[2];
  uint32_t w = blk[3] & ~1u, h = blk[4], ys = blk[6], cs = blk[8], ds = blk[9];
  uint8_t *dst = (uint8_t *)(uintptr_t)blk[5];
  for (uint32_t r = 0; r < h; r++) {
    const uint8_t *y = Y + (uintptr_t)r * ys, *u = U + (uintptr_t)(r >> 1) * cs, *v = V + (uintptr_t)(r >> 1) * cs;
    uint8_t *o = dst + (uintptr_t)r * ds;
    uint32_t i = 0;
    for (; i + 16 <= w; i += 16, o += 32) {
      __m128i yy = _mm_loadu_si128((const __m128i *)(y + i));
      __m128i uv = _mm_unpacklo_epi8(_mm_loadl_epi64((const __m128i *)(u + (i >> 1))),
                                     _mm_loadl_epi64((const __m128i *)(v + (i >> 1))));   /* U0 V0 U1 V1 .. */
      _mm_storeu_si128((__m128i *)o, _mm_unpacklo_epi8(yy, uv));                          /* Y0 U0 Y1 V0 .. */
      _mm_storeu_si128((__m128i *)o + 1, _mm_unpackhi_epi8(yy, uv));
    }
    for (; i < w; i += 2, o += 4) { o[0] = y[i]; o[1] = u[i >> 1]; o[2] = y[i + 1]; o[3] = v[i >> 1]; }
  }
}

void yuv_row(void) {
  volatile uint32_t *blk = (volatile uint32_t *)0x0F4FF0C0UL;
  if (blk[7] == 2) { yuyv_frame(blk); return; }
  const uint8_t *Y = (const uint8_t *)(uintptr_t)blk[0];
  const uint8_t *U = (const uint8_t *)(uintptr_t)blk[1];
  const uint8_t *V = (const uint8_t *)(uintptr_t)blk[2];
  uint32_t x = blk[3], n = blk[4], k = blk[6];
  int wide = blk[7] == 8, pb = wide ? 8 : 4;
  uint8_t *out = (uint8_t *)(uintptr_t)blk[5];
#define PUT(p) do { if (wide) *(uint64_t *)out = (uint64_t)(p) << 1; else *(uint32_t *)out = (p); out += pb; } while (0)
  uint32_t i = 0;
  if (k != 1) {
    for (; i < n; i++, x++) {
      uint32_t p = px1(Y[i], U[x >> 1], V[x >> 1]);
      for (uint32_t j = 0; j < k; j++) PUT(p);
    }
    return;
  }
  if ((x & 1) && i < n) { PUT(px1(Y[i], U[x >> 1], V[x >> 1])); i++; x++; }
  const __m128i z = _mm_setzero_si128(), k16 = _mm_set1_epi16(16), k128 = _mm_set1_epi16(128);
  for (; i + 16 <= n; i += 16, x += 16, out += 16 * pb) {
    __m128i y = _mm_loadu_si128((const __m128i *)(Y + i));
    __m128i u = _mm_loadl_epi64((const __m128i *)(U + (x >> 1)));
    __m128i v = _mm_loadl_epi64((const __m128i *)(V + (x >> 1)));
    __m128i d = _mm_sub_epi16(_mm_unpacklo_epi8(_mm_unpacklo_epi8(u, u), z), k128);  /* u0 u0 u1 u1 .. u3 */
    __m128i d2 = _mm_sub_epi16(_mm_unpackhi_epi8(_mm_unpacklo_epi8(u, u), z), k128); /* u4 u4 .. u7 */
    __m128i e = _mm_sub_epi16(_mm_unpacklo_epi8(_mm_unpacklo_epi8(v, v), z), k128);
    __m128i e2 = _mm_sub_epi16(_mm_unpackhi_epi8(_mm_unpacklo_epi8(v, v), z), k128);
    conv8(_mm_sub_epi16(_mm_unpacklo_epi8(y, z), k16), d, e, out, wide);
    conv8(_mm_sub_epi16(_mm_unpackhi_epi8(y, z), k16), d2, e2, out + 8 * pb, wide);
  }
  for (; i < n; i++, x++) PUT(px1(Y[i], U[x >> 1], V[x >> 1]));
}
