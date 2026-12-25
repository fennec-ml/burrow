#include "column.h"

#include <math.h>

#include "key.h"

_Static_assert(sizeof(head) == 32, "a head as it lies on disk");

enum { AGAIN, NOTHING_THERE, WHOLE, INTEGER, NEAR };

/* ---- steps ------------------------------------------------------------------------------------------ */

enum { LONGEST = 10 };

static uint32_t write_number(uint8_t *p, uint64_t n) {
  uint32_t size = 0;
  for (; n >= 128; n >>= 7) p[size++] = (uint8_t)(n | 128);
  p[size++] = (uint8_t)n;
  return size;
}

static int read_number(bytes *p, bytes end, uint64_t *n) {
  *n = 0;
  for (int shift = 0; shift < 64 && *p < end; shift += 7) {
    uint8_t byte = *(*p)++;
    *n |= (uint64_t)(byte & 127) << shift;
    if (byte < 128) return 1;
  }
  return 0;
}

/* small ones for small differences in both directions */
static uint64_t folded(uint64_t d) { return d << 1 ^ (uint64_t)((int64_t)d >> 63); }
static uint64_t unfolded(uint64_t n) { return n >> 1 ^ -(n & 1); }

/* a difference of more bits than this is not near */
enum { CLOSE = 54, FAR_FOR_EXACT = 28 };
static int is_within(uint64_t d, int bits) { return folded(d) >> bits == 0; }

static int put_step(buffer *b, int kind, uint64_t n) {
  uint8_t bytes[LONGEST];
  return put(b, bytes, write_number(bytes, kind == NEAR ? n << 1 : n << 3 | (uint64_t)kind << 1 | 1));
}

static int read_step(bytes *p, bytes end, int *kind, uint64_t *n) {
  if (!read_number(p, end, n)) return 0;
  *kind = *n & 1 ? (int)(*n >> 1 & 3) : NEAR;
  *n >>= *n & 1 ? 3 : 1;
  return 1;
}

/* ---- values as numbers ---------------------------------------------------------------------------------- */

/* A double is a whole number of so many decimals, or as exact as it is: then its bits are one. */
enum { SCALES = 9, EXACT = 255 };
static const double powers[SCALES] = { 1, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8 };

static double unscaled(uint64_t n, int scale) {
  double x;
  if (scale < SCALES) return (double)(int64_t)n / powers[scale];
  memcpy(&x, &n, 8);
  return x;
}

static int scaled(double x, int scale, uint64_t *n) {
  if (scale >= SCALES) { memcpy(n, &x, 8); return 1; }
  double y = x * powers[scale];
  if (!(fabs(y) < 0x1p52)) return 0;
  *n = (uint64_t)llrint(y);
  double back = unscaled(*n, scale);
  return memcmp(&back, &x, 8) == 0;
}

static int scale_of(double x, int least) {
  uint64_t n;
  int scale = least;
  while (scale < SCALES && !scaled(x, scale, &n)) scale++;
  return scale < SCALES ? scale : EXACT;
}

/* An ObjectId is four bytes of seconds, five that say which process made it, and a counter. */
enum { PROCESS_AT = 4, PROCESS = 5 };
static uint64_t of_object_id(bytes p) { return (uint64_t)__builtin_bswap32(load32(p)) << 24 | (uint64_t)p[9] << 16 | (uint64_t)p[10] << 8 | p[11]; }

/* whether it is a number that can follow this literal */
static int number_of(raw v, raw literal, int scale, uint64_t *n) {
  if (v.type != literal.type) return 0;
  switch (v.type) {
    case INT32: *n = (uint64_t)(int64_t)(int32_t)load32(v.at); return 1;
    case INT64: case DATE: case TIMESTAMP: *n = load64(v.at); return 1;
    case BOOL: *n = *v.at; return 1;
    case DOUBLE: return scaled(load_double(v.at), scale, n);
    case OBJECT_ID: *n = of_object_id(v.at); return memcmp(v.at + PROCESS_AT, literal.at + PROCESS_AT, PROCESS) == 0;
    default: return 0;
  }
}

/* ---- the head ---------------------------------------------------------------------------------------------- */

int column_at(bytes p, bytes end, head *h, uint32_t *name_size) {
  if (end - p <= (ptrdiff_t)sizeof *h) return 0;
  memcpy(h, p, sizeof *h);
  if (h->size > (size_t)(end - p) || h->size <= sizeof *h || h->literal >= h->size || h->again >= h->size) return 0;
  bytes name = name_of(p), e = zero(name, p + h->size);
  *name_size = (uint32_t)(e - name);
  return e < p + h->size;
}

/* the type and the scale stand before the value */
static int read_whole(bytes *p, bytes end, raw *v) {
  if (*p >= end) return 0;
  v->type = *(*p)++;
  v->at = *p;
  if (!measure(v->type, v->at, end, &v->size)) return 0;
  *p += v->size;
  return 1;
}

static int last_whole(const buffer *b, const head *h, raw *v, int *scale) {
  uint64_t n;
  int kind;
  bytes p = b->at + h->literal, end = b->at + b->size;
  if (!h->literal || !read_step(&p, end, &kind, &n) || kind != WHOLE) return 0;
  *scale = n < SCALES ? (int)n : EXACT;
  return read_whole(&p, end, v);
}

/* ---- writing --------------------------------------------------------------------------------------------------- */

int column_begin(buffer *b, bytes name, uint32_t name_size) {
  head h = { 0 };
  return put(b, &h, sizeof h) && put(b, name, name_size) && put(b, "", 1);
}

static int add_again(buffer *b, head *h) {
  int kind;
  uint64_t n = 0;
  if (h->again) {
    bytes p = b->at + h->again;
    if (!read_step(&p, b->at + b->size, &kind, &n)) n = 0;
    b->size = h->again;
  }
  h->again = (uint32_t)b->size;
  return put_step(b, AGAIN, n + 1);
}

static int add_whole(buffer *b, head *h, raw v, int scale) {
  h->literal = (uint32_t)b->size;
  h->again = 0;
  h->step = 0;
  number_of(v, v, scale, &h->last);
  return put_step(b, WHOLE, (uint64_t)scale) && put(b, &v.type, 1) && put(b, v.at, v.size);
}

static int add_near(buffer *b, head *h, int kind, uint64_t n) {
  uint64_t step = n - h->last;
  h->last = n;
  h->again = 0;
  if (kind == NEAR) h->step = step;
  return put_step(b, kind, folded(step));
}

/* Among exact doubles one with few decimals may be the first of many. */
static int is_better_whole(raw v, int scale, uint64_t step) {
  return !is_within(step, CLOSE) || (v.type == DOUBLE && scale == EXACT && !is_within(step, FAR_FOR_EXACT) && scale_of(load_double(v.at), 0) != EXACT);
}

static int is_same(raw a, raw b) { return a.type == b.type && a.size == b.size && memcmp(a.at, b.at, a.size) == 0; }

/* an int32 as so many of the last decimal */
static int integer_among_doubles(raw v, raw literal, int scale, uint64_t *n) {
  if (v.type != INT32 || literal.type != DOUBLE || scale >= SCALES) return 0;
  *n = (uint64_t)((int32_t)load32(v.at) * (int64_t)powers[scale]);
  return 1;
}

static int add_value(buffer *b, head *h, raw v) {
  raw literal = { NULL, 0, 0 };
  int scale = 0;
  uint64_t n;
  if (last_whole(b, h, &literal, &scale)) {
    if (number_of(v, literal, scale, &n)) {
      if (n - h->last == h->step) { h->last = n; return add_again(b, h); }
      if (!is_better_whole(v, scale, n - h->last)) return add_near(b, h, NEAR, n);
    } else if (integer_among_doubles(v, literal, scale, &n) && is_within(n - h->last, CLOSE)) return add_near(b, h, INTEGER, n);
    else if (is_same(v, literal)) return add_again(b, h);
  }
  const int least = literal.type == DOUBLE && scale != EXACT ? scale : 0;
  return add_whole(b, h, v, v.type == DOUBLE ? scale_of(load_double(v.at), least) : 0);
}

int column_add(buffer *b, uint32_t row, raw v) {
  head h;
  memcpy(&h, b->at, sizeof h);
  if (h.rows > row) return 1;
  if (h.rows < row) {
    h.again = 0;
    if (!put_step(b, NOTHING_THERE, row - h.rows)) return 0;
  }
  if (!add_value(b, &h, v)) return 0;
  h.rows = row + 1;
  h.size = (uint32_t)b->size;
  memcpy(b->at, &h, sizeof h);
  return 1;
}

/* ---- reading ------------------------------------------------------------------------------------------------------ */

void column_open(reader *r, bytes column, const head *h, uint32_t name_size) {
  memset(r, 0, sizeof *r);
  r->at = name_of(column) + name_size + 1;
  r->end = column + h->size;
}

void column_same(reader *r, raw v) {
  memset(r, 0, sizeof *r);
  r->literal = v;
  r->scale = EXACT;
  r->kind = AGAIN;
  r->left = UINT32_MAX;
  number_of(v, v, EXACT, &r->last);
}

static raw of_number(reader *r, int type) {
  uint64_t n = r->last;
  double x;
  switch (type) {
    case DOUBLE: x = unscaled(n, r->scale); memcpy(&n, &x, 8); break;
    case INT32: if (r->literal.type == DOUBLE && r->scale < SCALES) n = (uint64_t)((int64_t)n / (int64_t)powers[r->scale]); break;
    case OBJECT_ID:
      memcpy(r->room + PROCESS_AT, r->literal.at + PROCESS_AT, PROCESS);
      for (int i = 0; i < 4; i++) r->room[i] = (uint8_t)(n >> (48 - 8 * i));
      for (int i = 0; i < 3; i++) r->room[9 + i] = (uint8_t)(n >> (16 - 8 * i));
      return (raw){ r->room, 12, OBJECT_ID };
    case INT64: case DATE: case TIMESTAMP: case BOOL: break;
    default: return r->literal;
  }
  n = little64(n);
  memcpy(r->room, &n, 8);
  return (raw){ r->room, type == INT32 ? 4 : r->literal.size, (uint8_t)type };
}

/* what is damaged has no more values */
static raw over(reader *r) {
  r->at = r->end;
  r->left = 0;
  return (raw){ r->end, 0, ABSENT };
}

raw column_next(reader *r) {
  uint64_t n;
  int kind;
  if (r->left == 0) {
    if (!read_step(&r->at, r->end, &kind, &n)) return over(r);
    if (kind == WHOLE) {
      r->scale = n < SCALES ? (uint8_t)n : EXACT;
      r->step = 0;
      if (!read_whole(&r->at, r->end, &r->literal)) return over(r);
      number_of(r->literal, r->literal, r->scale, &r->last);
      return r->literal;
    }
    if (kind != NOTHING_THERE && r->literal.size == 0 && r->literal.at == NULL) return over(r);
    if (kind == NEAR) r->last += r->step = unfolded(n);
    if (kind == INTEGER) r->last += unfolded(n);
    if (kind == NEAR || kind == INTEGER) return of_number(r, kind == NEAR ? r->literal.type : INT32);
    if (n == 0 || n > UINT32_MAX) return over(r);
    r->kind = (uint8_t)kind;
    r->left = (uint32_t)n;
  }
  r->left--;
  if (r->kind == NOTHING_THERE) return (raw){ r->end, 0, ABSENT };
  r->last += r->step;
  return of_number(r, r->literal.type);
}

/* ---- many at once ----------------------------------------------------------------------------------------------------- */

/* The same as read_number for one that ends within eight bytes, and a step has mostly one or two, in any order: so nothing is guessed about that. */
static inline int read_short(bytes *p, bytes end, uint64_t *n) {
  if (end - *p < 8) return read_number(p, end, n);
  uint64_t x = load64(*p);
  const uint64_t last = ~x & 0x8080808080808080ull;
  if (__builtin_expect(last == 0, 0)) return read_number(p, end, n);
  *p += (__builtin_ctzll(last) >> 3) + 1;
  x &= (last ^ (last - 1)) & 0x7f7f7f7f7f7f7f7full;
  x = (x & 0x007f007f007f007full) | (x & 0x7f007f007f007f00ull) >> 1;
  x = (x & 0x00003fff00003fffull) | (x & 0x3fff00003fff0000ull) >> 2;
  *n = (x & 0x000000000fffffffull) | (x & 0x0fffffff00000000ull) >> 4;
  return 1;
}

static int has_steps(int type) {
  return type == DOUBLE || type == INT32 || type == INT64 || type == DATE || type == TIMESTAMP || type == BOOL || type == OBJECT_ID;
}

static enum alike none_of(reader *r, uint32_t most, uint32_t *rows) { over(r); *rows = most; return NONE_THERE; }

/* As many as the last step still stands for. */
static enum alike rest_of_step(reader *r, uint32_t most, uint64_t *numbers, uint32_t *rows) {
  const uint32_t n = *rows = r->left < most ? r->left : most;
  r->left -= n;
  if (r->kind == NOTHING_THERE) return NONE_THERE;
  if (!has_steps(r->literal.type)) return THE_SAME;
  const uint64_t last = r->last, step = r->step;
  for (uint32_t i = 0; i < n; i++) numbers[i] = last + (i + 1) * step;
  r->last = last + n * step;
  return NUMBERS;
}

enum alike column_run(reader *r, uint32_t most, uint64_t *numbers, uint32_t *rows) {
  uint32_t n = 0;
  if (r->left > 0) {
    const enum alike kind = rest_of_step(r, most, numbers, rows);
    if (kind != NUMBERS) return kind;
    n = *rows;
  }
  while (n < most) {
    bytes at = r->at;
    uint64_t said;
    if (!read_short(&at, r->end, &said)) { if (n > 0) break; return none_of(r, most, rows); }
    if (!(said & 1) && has_steps(r->literal.type)) {
      r->at = at;
      numbers[n++] = r->last += r->step = unfolded(said >> 1);
      continue;
    }
    const int kind = said & 1 ? (int)(said >> 1 & 3) : NEAR;
    const uint64_t of = said >> 3;
    if (kind == AGAIN && has_steps(r->literal.type)) {
      if (of == 0 || of > UINT32_MAX) { if (n > 0) break; return none_of(r, most, rows); }
      r->at = at;
      r->kind = AGAIN;
      r->left = (uint32_t)of;
      uint32_t more;
      rest_of_step(r, most - n, numbers + n, &more);
      n += more;
      continue;
    }
    /* what is not alike comes next */
    if (n > 0) break;
    if (kind == INTEGER && r->literal.size > 0) {
      r->at = at;
      numbers[0] = r->last += unfolded(of);
      *rows = 1;
      return INTEGERS;
    }
    if (kind == WHOLE) {
      const raw first = column_next(r);
      if (first.type == ABSENT) return none_of(r, most, rows);
      if (!has_steps(first.type)) { *rows = 1; return THE_SAME; }
      numbers[n++] = r->last;
      continue;
    }
    if (kind == NEAR || of == 0 || of > UINT32_MAX || (kind == AGAIN && r->literal.at == NULL)) return none_of(r, most, rows);
    r->at = at;
    r->kind = (uint8_t)kind;
    r->left = (uint32_t)of;
    return rest_of_step(r, most, numbers, rows);
  }
  *rows = n;
  return NUMBERS;
}

void as_doubles(const reader *r, uint64_t *numbers, uint32_t rows) {
  if (r->scale >= SCALES) return;
  const double power = powers[r->scale];
  for (uint32_t i = 0; i < rows; i++) {
    const double x = (double)(int64_t)numbers[i] / power;
    memcpy(&numbers[i], &x, 8);
  }
}

raw number_at(reader *r, enum alike kind, uint64_t number) {
  const uint64_t last = r->last;
  r->last = number;
  const raw v = of_number(r, kind == INTEGERS ? INT32 : r->literal.type);
  r->last = last;
  return v;
}
