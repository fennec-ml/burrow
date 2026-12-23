/* BSON as it lies in the file: walking documents. No length is trusted. What leads out of its document
   makes that BROKEN, and is left to Codec, which says why. */

#ifndef BURROW_RAW_H
#define BURROW_RAW_H

#include "bson.h"
#include "bytes.h"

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

/* How long a value is, and one more: so many bytes, or with MEASURED so many and as many more as the first four of them say. */
enum { LONGEST_FIXED = 16, MEASURED = 0x40 };
static const uint8_t lengths[256] = {
  [DOUBLE] = 9, [STRING] = MEASURED + 5, [DOCUMENT] = MEASURED + 1, [ARRAY] = MEASURED + 1, [BINARY] = MEASURED + 6, [UNDEFINED] = 1,
  [OBJECT_ID] = 13, [BOOL] = 2, [DATE] = 9, [NOTHING] = 1, [POINTER] = MEASURED + 17, [CODE] = MEASURED + 5, [SYMBOL] = MEASURED + 5,
  [CODE_WITH_SCOPE] = MEASURED + 1, [INT32] = 5, [TIMESTAMP] = 9, [INT64] = 9, [DECIMAL] = 17, [MAX_KEY] = 1, [MIN_KEY] = 1
};

/* whether there is such a value at p, and its size */
static inline int measure(int type, bytes p, bytes end, uint32_t *size) {
  uint64_t left = end - p, n = (uint64_t)lengths[type] - 1;
  if (n > LONGEST_FIXED) {
    if (n <= UINT8_MAX) {
      if (left < 4) return 0;
      n = n - MEASURED + load32(p);
    } else {
      if (type != REGEX) return 0;
      bytes q = zero(p, end);
      if (q < end) q = zero(q + 1, end);
      n = q - p + 1;
    }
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

static inline int found_at(raw *v, int type, bytes at, bytes end) {
  *v = (raw){ at, 0, type };
  return measure(type, at, end, &v->size) ? FOUND : BROKEN;
}

/* The field with this name, a string of OCaml; to [others] is added how many come before it. The first eight bytes are compared at once, with
   the zero behind the name if that is one of them: in OCaml's strings there is one as well. */
static inline int lookup_counting(rest r, value of, raw *v, size_t *others) {
  const char *name = String_val(of);
  size_t size = string_size(of), passed = 0;
  uint64_t start = load64((bytes)name), mask = size < 7 ? (1ull << (8 * (size + 1))) - 1 : ~0ull;
  for (; r.at < r.end; passed++) {
    int type = *r.at++;
    bytes e;
    uint32_t n;
    if (r.end - r.at >= 8) {
      uint64_t w = load64(r.at), z = zeros(w);
      if (((w ^ start) & mask) == 0
          && (size < 8 || ((uint64_t)(r.end - r.at) > size && r.at[size] == 0 && memcmp(r.at + 8, name + 8, size - 8) == 0))) {
        *others += passed;
        return found_at(v, type, r.at + size + 1, r.end);
      }
      e = z ? r.at + (__builtin_ctzll(z) >> 3) : zero(r.at + 8, r.end);
    } else {
      e = zero(r.at, r.end);
      if ((size_t)(e - r.at) == size && memcmp(r.at, name, size) == 0 && e < r.end) {
        *others += passed;
        return found_at(v, type, e + 1, r.end);
      }
    }
    if (e >= r.end || !measure(type, e + 1, r.end, &n)) return BROKEN;
    r.at = e + 1 + n;
  }
  *others += passed;
  return r.at == r.end ? END : BROKEN;
}

static inline int lookup(rest r, value of, raw *v) { size_t others = 0; return lookup_counting(r, of, v, &others); }

/* the text of a string, code or symbol, whose zero at the end does not count */
static inline bytes text(raw v) { return v.at + 4; }
static inline uint32_t text_size(raw v) { return v.size < 5 ? 0 : v.size - 5; }

#endif
