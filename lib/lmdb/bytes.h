/* Numbers and texts in bytes. The numbers of BSON begin with the lowest byte, and those of keys with the highest, so that they sort as texts do. */

#ifndef BURROW_BYTES_H
#define BURROW_BYTES_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

typedef const uint8_t *bytes;

#if __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
#define little32(n) __builtin_bswap32(n)
#define little64(n) __builtin_bswap64(n)
#define big32(n) (n)
#define big64(n) (n)
#else
#define little32(n) (n)
#define little64(n) (n)
#define big32(n) __builtin_bswap32(n)
#define big64(n) __builtin_bswap64(n)
#endif

static inline uint32_t load32(bytes p) { uint32_t n; memcpy(&n, p, 4); return little32(n); }
static inline uint64_t load64(bytes p) { uint64_t n; memcpy(&n, p, 8); return little64(n); }
static inline double load_double(bytes p) { uint64_t n = load64(p); double d; memcpy(&d, &n, 8); return d; }
static inline uint64_t load_big(bytes p) { uint64_t n; memcpy(&n, p, 8); return big64(n); }
static inline uint32_t load_big32(bytes p) { uint32_t n; memcpy(&n, p, 4); return big32(n); }

/* the first eight bytes of a text, with zeros behind a shorter one: where they differ, the texts are in the order of these */
static inline uint64_t first_eight(bytes p, size_t size) {
  if (size >= 8) return load_big(p);
  if (size == 0) return 0;
  const unsigned last = 64 - 8 * (unsigned)size; /* so far from the end */
  if (size >= 4) return (uint64_t)load_big32(p) << 32 | (uint64_t)load_big32(p + size - 4) << last;
  return (uint64_t)p[0] << 56 | (uint64_t)p[size / 2] << (56 - 8 * (size / 2)) | (uint64_t)p[size - 1] << last;
}

/* a text comes before the longer ones that begin with it */
static inline int compare_text(const void *a, size_t n, const void *b, size_t m) {
  if (n >= 8 && m >= 8) {
    uint64_t x = load_big(a), y = load_big(b);
    if (x != y) return x < y ? -1 : 1;
  }
  const size_t both = n < m ? n : m;
  int c = both == 0 ? 0 : memcmp(a, b, both); /* an empty text may be nowhere */
  return c ? (c > 0) - (c < 0) : (n > m) - (n < m);
}

#endif
