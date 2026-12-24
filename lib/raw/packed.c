#include "packed.h"

#include <math.h>

#include "hash.h"

/* What lies in the file: this head, a number or a code for each row, a bit for each that is an int32, a bit for each that is something else, and the values
   that are written out, each behind its type. All but these begin at a multiple of eight if the column has pages of its own. */
typedef struct {
  uint16_t rows, count; /* CODES: so many different values */
  uint8_t form, type;
  uint8_t bits; /* of each number or code */
  uint8_t with; /* INTS, OTHERS */
  int64_t base; /* to be added to each number */
} head;

enum { INTS = 1, OTHERS = 2 };

static size_t whole_words(size_t bits) { return (bits + 63) / 64 * 8; }

/* ---- packing --------------------------------------------------------------------------------------------------- */

static int put_value(buffer *to, const slot *s) {
  uint8_t bytes[8];
  const raw v = as_raw(s, bytes);
  return put(to, &s->type, 1) && (is_said(s->type) || put(to, v.at, v.size));
}

static uint8_t *put_zeros(buffer *to, size_t size) {
  uint8_t *at = more(to, size);
  return at ? memset(at, 0, size) : NULL;
}

/* A code for each row, unless there are too many different values. */
static int count_different(bench *b, const slot *slots, uint32_t rows) {
  enum { PLACES = sizeof b->places / sizeof *b->places };
  b->count = 0;
  memset(b->places, 0, sizeof b->places);
  for (uint32_t row = 0; row < rows; row++) {
    const slot *s = &slots[row];
    if (row > 0 && is_equal(s, s - 1)) { b->codes[row] = b->codes[row - 1]; continue; }
    const uint64_t h = is_here(s->type) ? mix((uint64_t)s->whole ^ burrow_seed, 0x9e3779b97f4a7c15ull ^ s->type) : hash(s->at, s->size) ^ s->type;
    uint32_t i = h & (PLACES - 1);
    while (b->places[i] && !is_equal(b->different[b->places[i] - 1], s)) i = (i + 1) & (PLACES - 1);
    if (!b->places[i]) {
      if (b->count == 256) return 0;
      b->different[b->count] = s;
      b->places[i] = (uint16_t)++b->count;
    }
    b->codes[row] = (uint8_t)(b->places[i] - 1);
  }
  return 1;
}

static int put_codes(buffer *to, const bench *b, uint32_t rows) {
  const uint32_t n = b->count;
  const uint8_t bits = n == 1 ? 0 : n == 2 ? 1 : n <= 4 ? 2 : n <= 16 ? 4 : 8;
  const head h = { .rows = (uint16_t)rows, .count = (uint16_t)n, .form = n == 1 ? SAME : CODES, .bits = bits };
  if (!put(to, &h, sizeof h)) return 0;
  uint8_t *at = put_zeros(to, whole_words((size_t)rows * h.bits));
  if (!at) return 0;
  for (uint32_t row = 0; row < rows && h.bits; row++) at[row * h.bits / 8] |= (uint8_t)(b->codes[row] << row * h.bits % 8);
  for (uint32_t i = 0; i < n; i++) if (!put_value(to, b->different[i])) return 0;
  return 1;
}

/* a double that is a whole number, and that every other whole double of its size is told from */
static int is_whole_double(double d) { return d >= -0x1p53 && d <= 0x1p53 && d == trunc(d) && !(d == 0 && signbit(d)); }

/* So many bits have to do for each of them, once the least is taken away. */
static uint8_t bits_for(uint64_t most) { return most <= UINT8_MAX ? 8 : most <= UINT16_MAX ? 16 : most <= UINT32_MAX ? 32 : 64; }

/* Those of the [types] are numbers of this form, one at least. Doubles are written as the whole numbers that they are, if these are shorter. */
static int put_numbers(buffer *to, enum form form, uint8_t type, uint64_t types, const slot *slots, uint32_t rows, bench *b) {
  int whole = 1, ints = 0, others = 0;
  int64_t least = INT64_MAX, most = INT64_MIN;
  memset(b->ints, 0, sizeof b->ints);
  memset(b->others, 0, sizeof b->others);
  for (uint32_t row = 0; row < rows; row++) {
    const slot *s = &slots[row];
    int64_t n = s->whole;
    if (!(types & ONE_TYPE(s->type))) { set_bit(b->others, row); others = 1; continue; }
    if (s->type == DOUBLE) { whole &= is_whole_double(s->real); n = whole ? (int64_t)s->real : 0; }
    else if (form == DOUBLES) { set_bit(b->ints, row); ints = 1; }
    if (n < least) least = n;
    if (n > most) most = n;
    b->numbers[row] = (uint64_t)n;
  }
  head h = { .rows = (uint16_t)rows, .form = (uint8_t)form, .type = type, .with = (uint8_t)(ints * INTS | others * OTHERS) };
  h.bits = whole ? bits_for((uint64_t)most - (uint64_t)least) : 64;
  if (h.bits < 64) h.base = least;
  const uint64_t base = (uint64_t)h.base;
  if (!put(to, &h, sizeof h)) return 0;
  uint8_t *at = put_zeros(to, whole_words((size_t)rows * h.bits));
  if (!at) return 0;
  for (uint32_t row = 0; row < rows; row++) {
    if (has_bit(b->others, row)) continue;
    uint64_t n = b->numbers[row] - base;
    if (form == DOUBLES && h.bits == 64) { const double d = real_in(&slots[row]); memcpy(&n, &d, 8); }
    switch (h.bits) {
      case 8: at[row] = (uint8_t)n; break;
      case 16: { const uint16_t m = (uint16_t)n; memcpy(at + 2 * row, &m, 2); break; }
      case 32: { const uint32_t m = (uint32_t)n; memcpy(at + 4 * row, &m, 4); break; }
      default: memcpy(at + 8 * row, &n, 8);
    }
  }
  if ((ints && !put(to, b->ints, words(rows) * 8)) || (others && !put(to, b->others, words(rows) * 8))) return 0;
  for_each_row(row, b->others, rows) if (!put_value(to, &slots[row])) return 0;
  return 1;
}

static int put_slots(buffer *to, const slot *slots, uint32_t rows) {
  const head h = { .rows = (uint16_t)rows, .form = SLOTS };
  if (!put(to, &h, sizeof h)) return 0;
  for (uint32_t row = 0; row < rows; row++) if (!put_value(to, &slots[row])) return 0;
  return 1;
}

int pack(buffer *to, const slot *slots, uint32_t rows, bench *b) {
  if (count_different(b, slots, rows) && (b->count == 1 || 2 * b->count <= rows)) return put_codes(to, b, rows);
  uint32_t of[256] = { 0 };
  for (uint32_t row = 0; row < rows; row++) of[slots[row].type]++;
  /* a few of them may be something else */
  const uint32_t enough = rows - rows / 8;
  static const uint8_t longs[] = { INT32, INT64, DATE };
  for (size_t i = 0; i < sizeof longs; i++) if (of[longs[i]] >= enough) return put_numbers(to, LONGS, longs[i], ONE_TYPE(longs[i]), slots, rows, b);
  if (of[DOUBLE] + of[INT32] >= enough) return put_numbers(to, DOUBLES, DOUBLE, ONE_TYPE(DOUBLE) | ONE_TYPE(INT32), slots, rows, b);
  return put_slots(to, slots, rows);
}

/* ---- reading ---------------------------------------------------------------------------------------------------- */

/* The next value, and what is behind it; NULL if it is none. */
static inline bytes read_value(bytes p, bytes end, slot *to) {
  if (!p || p >= end) return NULL;
  const uint8_t type = *p++;
  uint32_t size = 0;
  if (!is_said(type) && !measure(type, p, end, &size)) return NULL;
  *to = as_slot((raw){ p, size, type });
  return p + size;
}

static bytes read_values(bytes p, bytes end, slot *to, uint32_t n) {
  for (uint32_t i = 0; i < n && p; i++) p = read_value(p, end, &to[i]);
  return p;
}

/* eight codes of 1, 2 or 4 bits each, that begin with the lowest one, in a byte each */
static inline uint64_t spread(uint64_t x, int bits) {
  if (bits == 4) {
    x = (x | x << 16) & 0x0000ffff0000ffffull;
    x = (x | x << 8) & 0x00ff00ff00ff00ffull;
    return (x | x << 4) & 0x0f0f0f0f0f0f0f0full;
  }
  if (bits == 2) {
    x = (x | x << 24) & 0x000000ff000000ffull;
    x = (x | x << 12) & 0x000f000f000f000full;
    return (x | x << 6) & 0x0303030303030303ull;
  }
  x = (x | x << 28) & 0x0000000f0000000full;
  x = (x | x << 14) & 0x0003000300030003ull;
  return (x | x << 7) & 0x0101010101010101ull;
}

/* there is room for ROWS of them, which is a multiple of eight */
static const uint8_t *read_codes(bytes p, int bits, uint32_t rows, uint8_t *codes) {
  if (bits == 8) return p;
  for (uint32_t row = 0; row < rows; row += 8, p += bits) {
    uint32_t some = 0;
    memcpy(&some, p, (size_t)bits);
    const uint64_t eight = little64(spread(little32(some), bits));
    memcpy(codes + row, &eight, 8);
  }
  return codes;
}

static uint8_t largest(const uint8_t *codes, uint32_t rows) {
  uint8_t most = 0;
  for (uint32_t row = 0; row < rows; row++) most = codes[row] > most ? codes[row] : most;
  return most;
}

/* where it lies, or a copy if that is no place for such numbers */
static const uint64_t *in_place(bytes p, size_t size, uint64_t *copy) { return (uintptr_t)p % 8 == 0 ? (const uint64_t *)p : memcpy(copy, p, size); }

/* The numbers of so many bits, each with the base, as [made] of them. */
#define EACH(bits, made)                       \
  for (uint32_t row = 0; row < rows; row++) {  \
    uint##bits##_t n;                          \
    memcpy(&n, p + bits / 8 * row, sizeof n);  \
    to[row] = made;                            \
  }

static const int64_t *read_longs(bytes p, int bits, uint64_t base, uint32_t rows, uint64_t *numbers) {
  int64_t *to = (int64_t *)numbers;
  if (bits == 8) EACH(8, (int64_t)(base + n))
  else if (bits == 16) EACH(16, (int64_t)(base + n))
  else if (bits == 32) EACH(32, (int64_t)(base + n))
  else return (const int64_t *)in_place(p, (size_t)rows * 8, numbers);
  return to;
}

static const double *read_doubles(bytes p, int bits, uint64_t base, uint32_t rows, uint64_t *numbers) {
  const double from = (double)(int64_t)base;
  double *to = (double *)numbers;
  if (bits == 8) EACH(8, from + n)
  else if (bits == 16) EACH(16, from + n)
  else if (bits == 32) EACH(32, from + n)
  else return (const double *)in_place(p, (size_t)rows * 8, numbers);
  return to;
}

int unpack(vector *v, MDB_val packed, uint32_t rows, room *r) {
  head h;
  if (packed.mv_size < sizeof h) return 0;
  memcpy(&h, packed.mv_data, sizeof h);
  const bytes first = (bytes)packed.mv_data + sizeof h, end = (bytes)packed.mv_data + packed.mv_size;
  const size_t numbers = whole_words((size_t)rows * h.bits), bits = words(rows) * 8;
  if (h.rows != rows || rows == 0 || rows > ROWS || h.bits > 64) return 0;
  if ((size_t)(end - first) < numbers + (h.with & INTS ? bits : 0) + (h.with & OTHERS ? bits : 0)) return 0;
  bytes p = first + numbers;
  *v = (vector){ .form = h.form, .type = h.type, .count = h.count, .slots = r->slots };
  switch (h.form) {
    case SAME: return read_value(p, end, r->slots) != NULL;
    case SLOTS: return read_values(p, end, r->slots, rows) != NULL;
    case CODES:
      if (h.count == 0 || h.count > 256 || !(h.bits == 1 || h.bits == 2 || h.bits == 4 || h.bits == 8)) return 0;
      v->codes = read_codes(first, h.bits, rows, r->codes);
      return largest(v->codes, rows) < h.count && read_values(p, end, r->slots, h.count) != NULL;
    case DOUBLES: case LONGS: break;
    default: return 0;
  }
  if (!(h.bits == 8 || h.bits == 16 || h.bits == 32 || h.bits == 64)) return 0;
  if (h.form == DOUBLES) v->doubles = read_doubles(first, h.bits, (uint64_t)h.base, rows, r->numbers);
  else if (h.type == INT32 || h.type == INT64 || h.type == DATE) v->longs = read_longs(first, h.bits, (uint64_t)h.base, rows, r->numbers);
  else return 0;
  if (h.with & INTS) { v->ints = in_place(p, bits, r->ints); p += bits; }
  if (!(h.with & OTHERS)) return 1;
  v->others = in_place(p, bits, r->others);
  p += bits;
  for_each_row(row, v->others, rows) if (row >= rows || !(p = read_value(p, end, &r->slots[row]))) return 0;
  return 1;
}
