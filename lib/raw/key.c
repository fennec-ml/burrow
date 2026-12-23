#include "key.h"

#include <math.h>
#include <stdio.h>
#include <stdlib.h>

#include "compare.h"

/* ---- bytes ---------------------------------------------------------------------------------- */

static uint8_t *more(buffer *b, size_t n) {
  if (b->size + n > b->room) {
    size_t room = 2 * (b->size + n) + 64;
    uint8_t *at = realloc(b->at, room);
    if (!at) return NULL;
    b->at = at;
    b->room = room;
  }
  b->size += n;
  return b->at + b->size - n;
}

static int put(buffer *b, const void *p, size_t n) {
  uint8_t *to = more(b, n);
  if (to) memcpy(to, p, n);
  return to != NULL;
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

/* ---- numbers -------------------------------------------------------------------------------- */

static uint64_t sortable(double f) {
  uint64_t bits;
  if (isnan(f)) return 0;
  f += 0.;
  memcpy(&bits, &f, 8);
  return bits >> 63 ? ~bits : bits | 1ull << 63;
}

static int put_double(buffer *b, double f) { return put64(b, sortable(f)) && put_byte(b, 0); }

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

static int put_value(buffer *b, raw v) {
  field f;
  int found;
  switch (v.type) {
    case MIN_KEY: case MAX_KEY: case NOTHING: case UNDEFINED: return 1;
    case INT32: return put_double(b, (int32_t)load32(v.at));
    case INT64: return put_long(b, load64(v.at));
    case DOUBLE: return put_double(b, load_double(v.at));
    case STRING: case SYMBOL: case CODE: return v.size >= 5 && put_text(b, text(v), text_size(v));
    case OBJECT_ID: return put(b, v.at, 12);
    case BOOL: return put_byte(b, *v.at != 0);
    case DATE: return put64(b, load64(v.at) ^ 1ull << 63);
    case TIMESTAMP: return put32(b, load32(v.at + 4)) && put32(b, load32(v.at));
    case BINARY: {
      bytes at = v.at + 5;
      uint32_t size = v.size - 5;
      if (v.at[4] == 2 && size >= 4) at += 4, size -= 4;
      return put32(b, size) && put_byte(b, v.at[4]) && put(b, at, size);
    }
    case REGEX: {
      size_t pattern = strlen((const char *)v.at);
      return put_text(b, v.at, pattern) && put_text(b, v.at + pattern + 1, v.size - pattern - 2);
    }
    case DOCUMENT: case ARRAY:
      for (rest r = inside(v); (found = next(&r, &f)) == FOUND;) {
        if (!put_byte(b, tag(f.value.type)) || (v.type == DOCUMENT && !put(b, f.name, f.name_size + 1)) || !put_value(b, f.value)) return 0;
      }
      return found == END && put_byte(b, 0);
    default: return 0;
  }
}

int encode(buffer *b, raw v) {
  if (v.type == EMPTY) return put_byte(b, 2);
  if (v.type == ABSENT) v.type = NOTHING;
  return put_byte(b, tag(v.type)) && put_value(b, v);
}

/* ---- at a path ------------------------------------------------------------------------------------- */

static int elements(raw array, int (*visit)(void *, raw), void *context) {
  rest r = inside(array);
  field f;
  int found, any = 0;
  while ((found = next(&r, &f)) == FOUND) {
    any = 1;
    if (!visit(context, f.value)) return 0;
  }
  return found == END && (any || visit(context, (raw){ array.at, 0, EMPTY }));
}

int values_at(value path, raw v, int (*visit)(void *, raw), void *context) {
  value name = Field(path, 0), more = Field(path, 2);
  raw absent = { v.at, 0, ABSENT }, x;
  if (v.type == DOCUMENT) {
    switch (lookup(inside(v), name, &x)) {
      case BROKEN: return 0;
      case END: return visit(context, absent);
    }
    if (Is_some(more)) return values_at(Some_val(more), x, visit, context);
    return x.type == ARRAY ? elements(x, visit, context) : visit(context, x);
  }
  if (v.type != ARRAY) return v.type != POINTER && visit(context, absent);
  /* a number means the element, unless there are documents that have such a field */
  intnat index = Long_val(Field(path, 1)), i = 0;
  raw chosen = absent;
  int found, any = 0;
  field f;
  for (rest r = inside(v); (found = next(&r, &f)) == FOUND; i++) {
    any = 1;
    if (i == index) chosen = f.value;
    if (index >= 0 && f.value.type == DOCUMENT && lookup(inside(f.value), name, &x) == FOUND) index = -1;
  }
  if (found == BROKEN) return 0;
  if (index >= 0 && chosen.type != ABSENT) {
    if (Is_some(more)) return values_at(Some_val(more), chosen, visit, context);
    return chosen.type == ARRAY ? elements(chosen, visit, context) : visit(context, chosen);
  }
  if (!any) return visit(context, absent);
  for (rest r = inside(v); next(&r, &f) == FOUND;)
    if (!(f.value.type == DOCUMENT ? values_at(path, f.value, visit, context) : visit(context, absent))) return 0;
  return 1;
}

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

int encode_for_sort(buffer *b, value path, int down, raw doc) {
  best s = { b, b->size, down };
  if (!values_at(path, doc, better, &s)) return 0;
  if (down) for (size_t i = s.start; i < b->size; i++) b->at[i] = ~b->at[i];
  return 1;
}
