/* What is the same to a group, to $eq and to $in: 5 and 5.0, null and undefined. A value becomes a key, and two values are the same if their keys
   are. */

#ifndef BURROW_ALIKE_H
#define BURROW_ALIKE_H

#include <math.h>

#include "batch.h"
#include "compare.h"
#include "decimal.h"
#include "hash.h"

/* The type of a key that lies elsewhere: what encode of key.h makes of a document or an array, and with a collation of a text. */
enum { WRITTEN = 0xb0 };
/* and what stays in the [names] of a key is the type that the value had, or one of these: a zero below zero, and not a number */
enum { MINUS_ZERO = 0x91, NO_NUMBER };

/* The key of a double or an int32 in its place. */
static inline void number_as_key(slot *s) {
  const double x = real_in(s);
  s->names = s->type;
  s->type = DOUBLE;
  s->real = x;
  if (__builtin_expect(s->whole == INT64_MIN, 0)) { s->names = MINUS_ZERO; s->whole = 0; }
  if (__builtin_expect(x != x, 0)) { s->names = NO_NUMBER; s->size = (uint32_t)((uint64_t)s->whole >> 32); s->real = NAN; }
}

/* A decimal that is as much as a double or an int64 is the same as that. Any other stays where it is. */
static inline void decimal_as_key(slot *s) {
  const decimal d = decimal_at(s->at);
  double f;
  int64_t n;
  if (d.kind != FINITE) { s->type = DOUBLE; s->real = d.kind == NOT_A_NUMBER ? NAN : d.is_negative ? -INFINITY : INFINITY; }
  else if (double_below(&d, &f) == ITSELF) { s->type = DOUBLE; s->real = d.is_negative && f > 0 ? -f : f; }
  else if (f >= 0x1p53 && whole_below(&d, &n) == ITSELF) { s->type = INT64; s->whole = d.is_negative ? -n : n; }
}

/* The key of a value in its place. 0 if it has to be written, or is nothing that C knows. */
static inline int as_key(slot *s, value letters) {
  s->names = s->type;
  switch (s->type) {
    case DOUBLE: case INT32: number_as_key(s); return 1;
    case INT64: {
      const double f = (double)s->whole;
      if (compare_long_double(s->whole, f) == 0) { s->type = DOUBLE; s->real = f; }
      return 1;
    }
    case DECIMAL: decimal_as_key(s); return 1;
    case BOOL: s->whole = s->whole != 0; return 1;
    case TIMESTAMP: s->whole = (int64_t)load64(s->at); return 1;
    case UNDEFINED: s->type = NOTHING; s->whole = 0; return 1;
    case ABSENT: case NOTHING: case MIN_KEY: case MAX_KEY: s->whole = 0; return 1;
    case SYMBOL: s->type = STRING; return !letters;
    case STRING: return !letters;
    case DATE: case OBJECT_ID: case BINARY: case REGEX: case CODE: return 1;
    default: return 0;
  }
}

/* Where a value is that lies in its slot: there, from now on as in a document. */
static inline raw in_place(slot *s) {
  if (!is_here(s->type)) return (raw){ s->at, s->size, s->type };
  s->whole = (int64_t)little64((uint64_t)s->whole);
  return (raw){ (bytes)&s->whole, s->size, s->type };
}

/* the value that such a key was made of, and it is none any more */
static inline raw shown(slot *s) {
  const uint8_t was = s->names;
  switch (was) {
    case MINUS_ZERO: *s = (slot){ .type = DOUBLE, .size = 8, .real = -0. }; break;
    case NO_NUMBER: *s = (slot){ .type = DOUBLE, .size = 8, .whole = (int64_t)((uint64_t)s->size << 32) }; break;
    case INT32: case INT64: if (s->type == DOUBLE) s->whole = (int64_t)s->real; s->type = was; break;
    case TIMESTAMP: s->whole = (int64_t)little64((uint64_t)s->whole); return (raw){ (bytes)&s->whole, s->size, was };
    default: s->type = was;
  }
  return in_place(s);
}

/* Whether all of a key is in its slot, but for its type. What a decimal was that is one of these is still where that was. */
static inline int is_short(int type) {
  return is_here(type) || type == TIMESTAMP || type == NOTHING || type == ABSENT || type == MIN_KEY || type == MAX_KEY;
}

static inline int same_bytes(bytes a, bytes b, size_t n) {
  if (n > 64) return memcmp(a, b, n) == 0;
  if (n >= 8) {
    for (size_t i = 0; i + 8 < n; i += 8) if (load64(a + i) != load64(b + i)) return 0;
    return load64(a + n - 8) == load64(b + n - 8);
  }
  if (n >= 4) return load32(a) == load32(b) && load32(a + n - 4) == load32(b + n - 4);
  for (size_t i = 0; i < n; i++) if (a[i] != b[i]) return 0;
  return 1;
}

/* 0.1 is as much as 0.10, whose bytes are others */
static inline int is_same_key(const slot *a, const slot *b) {
  if (a->type != b->type) return 0;
  if (is_short(a->type)) return a->whole == b->whole;
  return (a->size == b->size && same_bytes(a->at, b->at, a->size)) || (a->type == DECIMAL && compare_decimals(decimal_at(a->at), decimal_at(b->at)) == 0);
}

static inline uint64_t hash_of_decimal(bytes at) {
  const decimal d = without_zeros(decimal_at(at));
  uint8_t alike[16];
  put_decimal(alike, &d);
  return hash(alike, sizeof alike);
}

static inline uint64_t hash_of(const slot *key) {
  if (is_short(key->type)) return mix((uint64_t)key->whole ^ burrow_seed, 0x9e3779b97f4a7c15ull ^ key->type);
  return key->type == DECIMAL ? hash_of_decimal(key->at) : hash(key->at, key->size);
}

#endif
