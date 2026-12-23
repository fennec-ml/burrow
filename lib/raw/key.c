#include "key.h"

#include <math.h>
#include <stdio.h>
#include <stdlib.h>

#include "cell.h"
#include "collate.h"
#include "compare.h"

/* ---- bytes ---------------------------------------------------------------------------------- */

static inline int make_room(buffer *b, size_t n) {
  if (b->size + n <= b->room) return 1;
  size_t room = 2 * (b->size + n) + 64;
  uint8_t *at = realloc(b->at, room);
  if (!at) return 0;
  b->at = at;
  b->room = room;
  return 1;
}

int put(buffer *b, const void *p, size_t n) {
  if (!make_room(b, n)) return 0;
  memcpy(b->at + b->size, p, n);
  b->size += n;
  return 1;
}

void turn_around(buffer *b, size_t from) {
  uint8_t *p = b->at + from, *end = b->at + b->size;
  for (uint64_t n; end - p >= 8; p += 8) { memcpy(&n, p, 8); n = ~n; memcpy(p, &n, 8); }
  for (; p < end; p++) *p = ~*p;
}

static int put_byte(buffer *b, uint8_t byte) { return put(b, &byte, 1); }
static int put64(buffer *b, uint64_t n) { n = big64(n); return put(b, &n, 8); }
static int put32(buffer *b, uint32_t n) { uint64_t big = big64((uint64_t)n << 32); return put(b, &big, 4); }

/* a zero byte becomes 0 255, and 0 0 is the end */
static int put_text(buffer *b, bytes p, size_t n) {
  if (!memchr(p, 0, n)) return put(b, p, n) && put(b, "\0", 2);
  for (size_t i = 0; i < n; i++)
    if (!(p[i] ? put_byte(b, p[i]) : put(b, "\0\377", 2))) return 0;
  return put(b, "\0", 2);
}

/* Collation.entry. A symbol, which nobody has, stays a text there and is left to it. */
static int put_sort_key(buffer *b, raw v) {
  if (v.type == SYMBOL || !make_room(b, key_room(text_size(v)))) return 0;
  const ptrdiff_t size = collate(b->plain, text(v), text_size(v), b->at + b->size);
  if (size < 0) return 0;
  b->size += size;
  return put(b, "\0", 2);
}

/* ---- numbers -------------------------------------------------------------------------------- */

static uint64_t sortable(double f) {
  uint64_t bits;
  if (isnan(f)) return 0;
  f += 0.;
  memcpy(&bits, &f, 8);
  return bits >> 63 ? ~bits : bits | 1ull << 63;
}

static int put_double(buffer *b, double f) {
  uint8_t all[9] = { 0 };
  uint64_t n = big64(sortable(f));
  memcpy(all, &n, 8);
  return put(b, all, 9);
}

/* an integer that is no double: the largest one below it, then its digits */
static int put_long(buffer *b, int64_t n) {
  double f = (double)n;
  int c = compare_long_double(n, f);
  if (c == 0) return put_double(b, f);
  char digits[24];
  uint8_t s[27];
  uint64_t magnitude = n < 0 ? 0 - (uint64_t)n : (uint64_t)n;
  int length = snprintf(digits, sizeof digits, "%llu", (unsigned long long)magnitude), size = length;
  while (size > 1 && digits[size - 1] == '0') size--;
  s[0] = 0x40 + (length >> 8);
  s[1] = length & 255;
  memcpy(s + 2, digits, size);
  s[2 + size] = 0;
  if (n < 0) for (int i = 0; i < size + 3; i++) s[i] = ~s[i];
  return put64(b, sortable(c < 0 ? nextafter(f, -INFINITY) : f)) && put_byte(b, 1) && put(b, s, size + 3);
}

/* ---- values ------------------------------------------------------------------------------------- */

static int tag(int type) { int rank = raw_rank(type); return rank == 0 ? 1 : rank + 2; }

static int put_value(buffer *b, raw v, int levels) {
  field f;
  int found;
  switch (v.type) {
    case MIN_KEY: case MAX_KEY: case NOTHING: case UNDEFINED: return 1;
    case INT32: return put_double(b, (int32_t)load32(v.at));
    case INT64: return put_long(b, load64(v.at));
    case DOUBLE: return put_double(b, load_double(v.at));
    case STRING: case SYMBOL: if (b->plain) return v.size >= 5 && put_sort_key(b, v); /* fall through */
    case CODE: return v.size >= 5 && put_text(b, text(v), text_size(v));
    case OBJECT_ID: return put(b, v.at, 12);
    case BOOL: return put_byte(b, *v.at != 0);
    case DATE: return put64(b, load64(v.at) ^ 1ull << 63);
    case TIMESTAMP: return put32(b, load32(v.at + 4)) && put32(b, load32(v.at));
    case BINARY: return put32(b, v.size - 5) && put_byte(b, v.at[4]) && put(b, v.at + 5, v.size - 5);
    case REGEX: {
      size_t pattern = strlen((const char *)v.at);
      return put_text(b, v.at, pattern) && put_text(b, v.at + pattern + 1, v.size - pattern - 2);
    }
    case DOCUMENT: case ARRAY:
      if (levels == 0) return 0;
      for (rest r = inside(v); (found = next(&r, &f)) == FOUND;) {
        if (!put_byte(b, tag(f.value.type)) || (v.type == DOCUMENT && !put(b, f.name, f.name_size + 1)) || !put_value(b, f.value, levels - 1)) return 0;
      }
      return found == END && put_byte(b, 0);
    default: return 0;
  }
}

int encode(buffer *b, raw v) {
  if (v.type == EMPTY) return put_byte(b, 2);
  if (v.type == ABSENT) v.type = NOTHING;
  return put_byte(b, tag(v.type)) && put_value(b, v, LEVELS);
}

/* ---- passing over one --------------------------------------------------------------------------------- */

static bytes behind_byte(bytes p, bytes end, uint8_t byte) {
  p = p < end ? memchr(p, byte, end - p) : NULL;
  return p ? p + 1 : NULL;
}

static bytes behind_text(bytes p, bytes end, uint8_t turn) {
  while ((p = behind_byte(p, end, turn)) && p < end)
    if (*p++ == turn) return p;
  return NULL;
}

static bytes behind_tag(int tag, bytes p, bytes end, uint8_t turn, int levels) {
  size_t size = 0;
  if (levels == 0) return NULL;
  if (tag >= 0x20) return end - p >= CELL - 1 ? p + CELL - 1 : NULL;
  switch (tag) {
    case 1: case 2: case 3: case 16: break; /* all there is of its type */
    case 4: {
      if (end - p < 12 && !(end - p >= 9 && p[8] == turn)) return NULL;
      size = 9;
      /* the digits of a number that is no double are turned around if it is negative */
      if (p[8] != turn) return behind_byte(p + 11, end, (p[0] ^ turn) & 0x80 ? turn : ~turn);
      break;
    }
    case 5: case 14: return behind_text(p, end, turn);
    case 13: return (p = behind_text(p, end, turn)) ? behind_text(p, end, turn) : NULL;
    case 15:
      if (!(p = behind_text(p, end, turn))) return NULL; /* fall through */
    case 6:
      while (p && p < end) {
        int inner = *p++ ^ turn;
        if (inner == 0) return p;
        if ((p = behind_byte(p, end, turn))) p = behind_tag(inner, p, end, turn, levels - 1);
      }
      return NULL;
    case 7:
      while (p && p < end) {
        int inner = *p++ ^ turn;
        if (inner == 0) return p;
        p = behind_tag(inner, p, end, turn, levels - 1);
      }
      return NULL;
    case 8:
      if (end - p < 5) return NULL;
      for (int i = 0; i < 4; i++) size = size << 8 | (p[i] ^ turn);
      size += 5;
      break;
    case 9: size = 12; break;
    case 10: size = 1; break;
    case 11: case 12: size = 8; break;
    default: return NULL;
  }
  return (size_t)(end - p) >= size ? p + size : NULL;
}

bytes behind(bytes p, bytes end, uint8_t turn) { return p < end ? behind_tag(*p ^ turn, p + 1, end, turn, LEVELS) : NULL; }

/* ---- for a sort ------------------------------------------------------------------------------------ */

/* the best so far is at the end of the buffer, from [start] on */
typedef struct { buffer *b; size_t start; int down; } best;

static int better(void *context, raw v) {
  best *s = context;
  buffer *b = s->b;
  size_t middle = b->size;
  if (!encode(b, v)) return 0;
  if (middle == s->start) return 1;
  int c = compare_text(b->at + middle, b->size - middle, b->at + s->start, middle - s->start);
  if (s->down ? c > 0 : c < 0) {
    memmove(b->at + s->start, b->at + middle, b->size - middle);
    b->size -= middle - s->start;
  } else b->size = middle;
  return 1;
}

int encode_for_sort(buffer *b, value fields, raw doc) {
  for (int arrays = 0; fields != Val_emptylist; fields = Field(fields, 1)) {
    value path = Field(Field(fields, 0), 1);
    best s = { b, b->size, Long_val(Field(Field(fields, 0), 2)) < 0 };
    raw v = doc;
    if (!follow(&path, &v)) return 0;
    if (v.type != ARRAY ? !encode(b, v) : arrays++ || has_number(path) || !values_at(path, v, better, &s)) return 0;
    if (s.down) turn_around(b, s.start);
  }
  return 1;
}
