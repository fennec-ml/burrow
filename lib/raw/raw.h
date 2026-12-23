/* BSON as it lies in the file: loading numbers and walking documents. No length is trusted. What leads out of its document
   makes that BROKEN, and is left to Codec, which says why. */

#ifndef BURROW_RAW_H
#define BURROW_RAW_H

#include <stdint.h>
#include <string.h>

#include "bson.h"

typedef const uint8_t *bytes;

#if __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
#define little32(n) __builtin_bswap32(n)
#define little64(n) __builtin_bswap64(n)
#define big64(n) (n)
#else
#define little32(n) (n)
#define little64(n) (n)
#define big64(n) __builtin_bswap64(n)
#endif

static inline uint32_t load32(bytes p) { uint32_t n; memcpy(&n, p, 4); return little32(n); }
static inline uint64_t load64(bytes p) { uint64_t n; memcpy(&n, p, 8); return little64(n); }
static inline double load_double(bytes p) { uint64_t n = load64(p); double d; memcpy(&d, &n, 8); return d; }

enum type {
  DOUBLE = 0x01, STRING, DOCUMENT, ARRAY, BINARY, UNDEFINED, OBJECT_ID, BOOL, DATE, NOTHING, REGEX, POINTER, CODE, SYMBOL,
  CODE_WITH_SCOPE, INT32, TIMESTAMP, INT64, DECIMAL, MAX_KEY = 0x7f, MIN_KEY = 0xff
};

typedef struct { bytes at; uint32_t size; uint8_t type; } raw;

/* No document that is kept is nested more deeply. What is has been damaged, and is left to Codec as well: whoever calls itself for
   what is inside counts, for a thread can have a small stack. */
enum { LEVELS = 200 };

/* ---- fields ------------------------------------------------------------------------------ */

typedef struct { bytes at, end; } rest;
typedef struct { bytes name; uint32_t name_size; raw value; } field;
enum { END, FOUND, BROKEN };

static inline uint64_t zeros(uint64_t w) { return (w - 0x0101010101010101ull) & ~w & 0x8080808080808080ull; }

/* the next zero byte, or the end */
static inline bytes zero(bytes p, bytes end) {
  for (; end - p >= 8; p += 8) {
    uint64_t z = zeros(load64(p));
    if (z) return p + (__builtin_ctzll(z) >> 3);
  }
  while (p < end && *p) p++;
  return p;
}

/* How long a value is: FIXED bytes, or so many and as many more as the first four of them say. */
enum { FIXED = 0x40, MEASURED = 0x80 };
static const uint8_t lengths[256] = {
  [DOUBLE] = FIXED | 8, [STRING] = MEASURED | 4, [DOCUMENT] = MEASURED, [ARRAY] = MEASURED, [BINARY] = MEASURED | 5, [UNDEFINED] = FIXED,
  [OBJECT_ID] = FIXED | 12, [BOOL] = FIXED | 1, [DATE] = FIXED | 8, [NOTHING] = FIXED, [POINTER] = MEASURED | 16, [CODE] = MEASURED | 4,
  [SYMBOL] = MEASURED | 4, [CODE_WITH_SCOPE] = MEASURED, [INT32] = FIXED | 4, [TIMESTAMP] = FIXED | 8, [INT64] = FIXED | 8, [DECIMAL] = FIXED | 16,
  [MAX_KEY] = FIXED, [MIN_KEY] = FIXED
};

/* whether there is such a value at p, and its size */
static inline int measure(int type, bytes p, bytes end, uint32_t *size) {
  uint64_t left = end - p, n = lengths[type] & 0x3f;
  if (lengths[type] & MEASURED) {
    if (left < 4) return 0;
    n += load32(p);
  } else if (!(lengths[type] & FIXED)) {
    if (type != REGEX) return 0;
    bytes q = zero(p, end);
    if (q < end) q = zero(q + 1, end);
    n = q - p + 1;
  }
  *size = (uint32_t)n;
  return n <= left;
}

/* what is in a document or an array */
static inline rest inside(raw v) {
  if (v.size < 5 || load32(v.at) != v.size || v.at[v.size - 1] != 0) return (rest){ v.at + 1, v.at };
  return (rest){ v.at + 4, v.at + v.size - 1 };
}

static inline int next(rest *r, field *f) {
  if (r->at >= r->end) return r->at == r->end ? END : BROKEN;
  f->value.type = *r->at;
  f->name = r->at + 1;
  bytes e = zero(f->name, r->end);
  if (e >= r->end) return BROKEN;
  f->name_size = (uint32_t)(e - f->name);
  f->value.at = e + 1;
  if (!measure(f->value.type, e + 1, r->end, &f->value.size)) return BROKEN;
  r->at = f->value.at + f->value.size;
  return FOUND;
}

/* The field with this name, a string of OCaml. The first eight bytes are compared at once, with the zero behind the name if
   that is one of them: in OCaml's strings there is one as well. */
static inline int lookup(rest r, value of, raw *v) {
  const char *name = String_val(of);
  size_t size = string_size(of);
  uint64_t start = load64((bytes)name), mask = size < 7 ? (1ull << (8 * (size + 1))) - 1 : ~0ull;
  while (r.at < r.end) {
    int type = *r.at++;
    bytes e;
    if (r.end - r.at >= 8) {
      uint64_t w = load64(r.at);
      if (((w ^ start) & mask) == 0
          && (size < 8 || ((uint64_t)(r.end - r.at) > size && r.at[size] == 0 && memcmp(r.at + 8, name + 8, size - 8) == 0))) {
        v->type = type;
        v->at = r.at + size + 1;
        return measure(type, v->at, r.end, &v->size) ? FOUND : BROKEN;
      }
      uint64_t z = zeros(w);
      e = z ? r.at + (__builtin_ctzll(z) >> 3) : zero(r.at + 8, r.end);
    } else {
      e = zero(r.at, r.end);
      if ((size_t)(e - r.at) == size && memcmp(r.at, name, size) == 0 && e < r.end) {
        v->type = type;
        v->at = e + 1;
        return measure(type, v->at, r.end, &v->size) ? FOUND : BROKEN;
      }
    }
    uint32_t n;
    if (e >= r.end || !measure(type, e + 1, r.end, &n)) return BROKEN;
    r.at = e + 1 + n;
  }
  return r.at == r.end ? END : BROKEN;
}

/* the text of a string, code or symbol, whose zero at the end does not count */
static inline bytes text(raw v) { return v.at + 4; }
static inline uint32_t text_size(raw v) { return v.size < 5 ? 0 : v.size - 5; }

#endif
