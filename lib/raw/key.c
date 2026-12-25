#include "key.h"

#include <math.h>
#include <stdlib.h>

#include "cell.h"
#include "collate.h"
#include "compare.h"
#include "decimal.h"

/* ---- bytes ---------------------------------------------------------------------------------- */

void turn_around(buffer *b, size_t from) {
  uint8_t *p = b->at + from, *end = b->at + b->size;
  for (uint64_t n; end - p >= 8; p += 8) { memcpy(&n, p, 8); n = ~n; memcpy(p, &n, 8); }
  for (; p < end; p++) *p = ~*p;
}

static int put_byte(buffer *b, uint8_t byte) { return put(b, &byte, 1); }
static int put32(buffer *b, uint32_t n) { uint64_t big = big64((uint64_t)n << 32); return put(b, &big, 4); }

/* a one, and the last eight bytes of it that are said */
static int put_long_one(buffer *b, uint8_t first, uint64_t n, size_t size) {
  uint8_t *to = more(b, 1 + size);
  if (!to) return 0;
  n = big64(n);
  *to = first;
  memcpy(to + 1, (bytes)&n + 8 - size, size);
  return 1;
}

/* ---- texts ---------------------------------------------------------------------------------- */

/* whether a byte of it is 0 or 1 */
static int has_low(bytes p, size_t n) {
  uint64_t eight;
  for (; n >= 8; p += 8, n -= 8) {
    memcpy(&eight, p, 8);
    if ((eight - 0x0202020202020202ull) & ~eight & 0x8080808080808080ull) return 1;
  }
  for (; n > 0; n--) if (*p++ < 2) return 1;
  return 0;
}

/* a zero byte becomes 1 1, and a one 1 2, for zero is the end */
static uint8_t *spell(uint8_t *to, bytes p, size_t n) {
  for (bytes end = p + n; p < end; p++) {
    if (*p < 2) *to++ = 1;
    *to++ = *p < 2 ? *p + 1 : *p;
  }
  *to++ = 0;
  return to;
}

static int put_text(buffer *b, bytes p, size_t n) {
  const int is_low = has_low(p, n);
  uint8_t *to = more(b, (is_low ? 2 * n : n) + 1);
  if (!to) return 0;
  if (is_low) b->size = spell(to, p, n) - b->at;
  else memcpy(to, p, n), to[n] = 0;
  return 1;
}

/* Collation.entry. A symbol, which nobody has, stays a text there and is left to it. The key is made behind the place where it is spelled. */
static int put_sort_key(buffer *b, raw v, value letters) {
  const size_t from = b->size, room = key_room(text_size(v));
  uint8_t *to = v.type == SYMBOL || text_size(v) > LONGEST_COLLATED ? NULL : more(b, 2 * room);
  const ptrdiff_t size = to ? collate(letters, text(v), text_size(v), to + room) : -1;
  b->size = size < 0 ? from : (size_t)(spell(to, to + room, size) - b->at);
  return size >= 0;
}

/* ---- numbers -------------------------------------------------------------------------------- */

/* Key_codec.add_float. Or if a number is between this one and the next, what comes before its digits. */
static int put_double(buffer *b, double f, int is_between) {
  uint8_t *to = more(b, 9);
  if (!to) return 0;
  /* a negative one is turned around, and so is NaN */
  const uint64_t turned = f >= 0 ? 0 : ~0ull;
  uint64_t bits, n;
  f = fabs(f);
  memcpy(&bits, &f, 8);
  const int power = (int)(bits >> 52) - 1023;
  int first, size = 8;
  if (power >= -7 && power < 53) {
    /* 52 bits, seven to a byte, and in all but the last byte that has some a one behind them */
    first = A_ONE + power;
    n = bits << 12 >> 8;
    n = (n & 0x00fffffff0000000ull) << 4 | (n & 0x000000000fffffffull);
    n = (n & 0x0fffc0000fffc000ull) << 2 | (n & 0x00003fff00003fffull);
    n = (n & 0x3f803f803f803f80ull) << 2 | (n & 0x007f007f007f007full) << 1;
    size = is_between ? 8 : n ? 8 - __builtin_ctzll(n) / 8 : 1;
    n |= 0x0101010101010100ull << 8 * (8 - size);
  }
  else if (bits == 0 && !is_between) first = A_ZERO, n = 0, size = 0;
  else if (power >= 53 && power < 63) first = A_WHOLE, n = (uint64_t)f << 1;
  else first = power < 0 ? A_SMALL : A_GREAT, n = isnan(f) ? 0x7ff8ull << 49 : bits << 1;
  n |= (uint64_t)is_between;
  *to = (uint8_t)(first ^ turned);
  n = big64(n ^ turned);
  memcpy(to + 1, &n, 8);
  b->size -= 8 - size;
  return 1;
}

static int put_long(buffer *b, int64_t n) {
  const uint64_t turned = n < 0 ? ~0ull : 0, positive = n < 0 ? 0 - (uint64_t)n : (uint64_t)n;
  if (positive < 1ull << 53 || n == INT64_MIN) return put_double(b, (double)n, 0);
  return put_long_one(b, (uint8_t)(A_WHOLE ^ turned), positive << 1 ^ turned, 8);
}

/* Key_codec.add_digits */
static int put_digits(buffer *b, const decimal *d) {
  char digits[MOST_DIGITS];
  int size = spell_digits(d->digits, digits);
  const int power = d->power + size + 0x4000;
  while (size > 1 && digits[size - 1] == '0') size--;
  return put_byte(b, (uint8_t)(power >> 8)) && put_byte(b, (uint8_t)power) && put(b, digits, (size_t)size) && put_byte(b, 0);
}

/* Key_codec.add_decimal */
static int put_decimal_key(buffer *b, bytes at) {
  const decimal d = decimal_at(at);
  double f;
  int64_t n;
  if (d.kind != FINITE) return put_double(b, d.kind == NOT_A_NUMBER ? NAN : d.is_negative ? -INFINITY : INFINITY, 0);
  if (double_below(&d, &f) == ITSELF) return put_double(b, d.is_negative ? -f : f, 0);
  const int whole = f >= 0x1p53 ? whole_below(&d, &n) : BEYOND;
  if (whole == ITSELF) return put_long(b, d.is_negative ? -n : n);
  const size_t from = b->size;
  if (!(whole == BETWEEN ? put_long_one(b, A_WHOLE, (uint64_t)n << 1 | 1, 8) : put_double(b, f, 1)) || !put_digits(b, &d)) return 0;
  if (d.is_negative) turn_around(b, from);
  return 1;
}

/* Key_codec.add_date: nearly all are not 4,000 years away from 1970 */
static int put_date(buffer *b, int64_t n) {
  const int64_t far = 1ll << 47;
  if (n >= -far && n < far) return put_long_one(b, A_DATE, n + far, 6);
  return put_long_one(b, n < 0 ? AN_EARLY_DATE : A_LATE_DATE, n, 8);
}

/* ---- values ------------------------------------------------------------------------------------- */

static uint8_t first_byte(int type) {
  static const uint8_t of_rank[] = {
    A_MIN_KEY, A_NULL, A_NUMBER, A_TEXT, A_DOCUMENT, AN_ARRAY, A_BINARY, AN_ID, A_FALSE, AN_EARLY_DATE, A_TIMESTAMP, A_REGEX, A_CODE, A_CODE_WITH_SCOPE, A_MAX_KEY };
  return of_rank[raw_rank(type)];
}

/* whether that is no part of the value itself */
static int begins_with_type(int type) { return type != INT32 && type != INT64 && type != DOUBLE && type != DECIMAL && type != BOOL && type != DATE; }

static int put_value(buffer *b, raw v, value letters, int levels) {
  field f;
  int found;
  switch (v.type) {
    case MIN_KEY: case MAX_KEY: case NOTHING: case UNDEFINED: return 1;
    case INT32: return put_double(b, (int32_t)load32(v.at), 0);
    case INT64: return put_long(b, load64(v.at));
    case DOUBLE: return put_double(b, load_double(v.at), 0);
    case DECIMAL: return put_decimal_key(b, v.at);
    case STRING: case SYMBOL: if (letters) return v.size >= 5 && put_sort_key(b, v, letters); /* fall through */
    case CODE: return v.size >= 5 && put_text(b, text(v), text_size(v));
    case OBJECT_ID: return put(b, v.at, 12);
    case BOOL: return put_byte(b, *v.at ? A_TRUE : A_FALSE);
    case DATE: return put_date(b, load64(v.at));
    case TIMESTAMP: return put32(b, load32(v.at + 4)) && put32(b, load32(v.at));
    case BINARY: {
      const uint32_t size = v.size - 5;
      return (size < 255 ? put_byte(b, size) : put_byte(b, 255) && put32(b, size)) && put_byte(b, v.at[4]) && put(b, v.at + 5, size);
    }
    case REGEX: {
      size_t pattern = strlen((const char *)v.at);
      return put_text(b, v.at, pattern) && put_text(b, v.at + pattern + 1, v.size - pattern - 2);
    }
    case DOCUMENT: case ARRAY:
      if (levels == 0) return 0;
      for (rest r = inside(v); (found = next(&r, &f)) == FOUND;) {
        if ((v.type == DOCUMENT || begins_with_type(f.value.type)) && !put_byte(b, first_byte(f.value.type))) return 0;
        if ((v.type == DOCUMENT && !put(b, f.name, f.name_size + 1)) || !put_value(b, f.value, letters, levels - 1)) return 0;
      }
      return found == END && put_byte(b, 0);
    default: return 0;
  }
}

int encode(buffer *b, raw v, value letters) {
  if (v.type == EMPTY) return put_byte(b, AN_ABSENT);
  if (v.type == ABSENT) v.type = NOTHING;
  return (!begins_with_type(v.type) || put_byte(b, first_byte(v.type))) && put_value(b, v, letters, LEVELS);
}

/* ---- passing over one --------------------------------------------------------------------------------- */

static bytes behind_number(bytes p, bytes end, uint8_t turn) {
  uint8_t first = *p ^ turn;
  if (first < A_POSITIVE) first = ~first, turn = ~turn;
  if (first == A_ZERO) return p + 1;
  if (first != A_SMALL && first < A_WHOLE)
    for (int i = 1; i < 8 && i < end - p; i++) if (!((p[i] ^ turn) & 1)) return p + i + 1;
  if (end - p < 9) return NULL;
  /* the digits of one that is between two */
  return (p[8] ^ turn) & 1 ? end - p > 11 ? behind_text(p + 11, end, turn) : NULL : p + 9;
}

static bytes behind_value(bytes p, bytes end, uint8_t turn, int levels);

/* what comes behind the first byte, if that is no part of the value */
static bytes behind_rest(uint8_t first, bytes p, bytes end, uint8_t turn, int levels) {
  size_t size = 0;
  switch (first) {
    case A_MIN_KEY: case AN_ABSENT: case A_NULL: case A_MAX_KEY: break; /* all there is of its type */
    case A_TEXT: case A_CODE: return behind_text(p, end, turn);
    case A_REGEX: return (p = behind_text(p, end, turn)) ? behind_text(p, end, turn) : NULL;
    case A_CODE_WITH_SCOPE:
      if (!(p = behind_text(p, end, turn))) return NULL; /* fall through */
    case A_DOCUMENT:
      while (p && p < end) {
        const uint8_t inner = *p++ ^ turn;
        if (inner == 0) return p;
        if (!(p = behind_text(p, end, turn))) return NULL;
        const int has_its_own = is_number(inner) || (inner >= A_FALSE && inner <= A_LATE_DATE);
        p = has_its_own ? behind_value(p, end, turn, levels - 1) : levels > 1 ? behind_rest(inner, p, end, turn, levels - 1) : NULL;
      }
      return NULL;
    case AN_ARRAY:
      while (p && p < end) {
        if (*p == turn) return p + 1;
        p = behind_value(p, end, turn, levels - 1);
      }
      return NULL;
    case A_BINARY:
      if (p == end) return NULL;
      if ((size = *p++ ^ turn) == 255) {
        if (end - p < 4) return NULL;
        size = 0;
        for (int i = 0; i < 4; i++) size = size << 8 | (*p++ ^ turn);
      }
      size++;
      break;
    case AN_ID: size = 12; break;
    case A_TIMESTAMP: size = 8; break;
    default: return NULL;
  }
  return (size_t)(end - p) >= size ? p + size : NULL;
}

static bytes behind_value(bytes p, bytes end, uint8_t turn, int levels) {
  if (p == end || levels == 0) return NULL;
  const uint8_t first = *p ^ turn;
  size_t size;
  if (is_number(first)) return behind_number(p, end, turn);
  if (first >= POINTS && first < A_NUMBER) size = CELL;
  else if (first == A_FALSE || first == A_TRUE) size = 1;
  else if (first >= AN_EARLY_DATE && first <= A_LATE_DATE) size = first == A_DATE ? 7 : 9;
  else return behind_rest(first, p + 1, end, turn, levels);
  return (size_t)(end - p) >= size ? p + size : NULL;
}

bytes behind_any(bytes p, bytes end, uint8_t turn) { return behind_value(p, end, turn, LEVELS); }

/* ---- for a sort ------------------------------------------------------------------------------------ */

/* the best so far is at the end of the buffer, from [start] on */
typedef struct { buffer *b; size_t start; int down; value letters; } best;

static int better(void *context, raw v) {
  best *s = context;
  buffer *b = s->b;
  size_t middle = b->size;
  if (!encode(b, v, s->letters)) return 0;
  if (middle == s->start) return 1;
  int c = compare_text(b->at + middle, b->size - middle, b->at + s->start, middle - s->start);
  if (s->down ? c > 0 : c < 0) {
    memmove(b->at + s->start, b->at + middle, b->size - middle);
    b->size -= middle - s->start;
  } else b->size = middle;
  return 1;
}

int encode_for_sort(buffer *b, value fields, raw doc, value letters, const key_text *last) {
  const size_t start = b->size;
  const uint32_t all = last ? length(fields) : 0;
  int arrays = 0;
  for (uint32_t k = 0; fields != Val_emptylist; k++, fields = Field(fields, 1)) {
    value path = Field(Field(fields, 0), 1);
    best s = { b, b->size, Long_val(Field(Field(fields, 0), 2)) < 0, letters };
    raw v = doc;
    if (!follow(&path, &v)) return 0;
    if (v.type != ARRAY ? !encode(b, v, letters) : arrays++ || has_number(path) || !values_at(path, v, better, &s)) return 0;
    if (s.down) turn_around(b, s.start);
    if (last && arrays == 0 && may_stop_behind(k, all) && is_beyond(b, start, last)) {
      b->size = start;
      return BEYOND_LAST;
    }
  }
  return ENCODED;
}
