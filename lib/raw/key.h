/* Values as bytes that sort as the values do: Key_codec.encode, byte for byte. */

#ifndef BURROW_KEY_H
#define BURROW_KEY_H

#include "buffer.h"
#include "path.h"

/* What these answer is whether they could: not in broken documents or too deep in one, for a DBPointer, code with a scope and texts that [collate] does not
   know, and without memory. Texts go by the collation that has this [letters], if it is not 0. */

int encode(buffer *b, raw v, value letters);

/* what goes down has all its bytes turned around */
void turn_around(buffer *b, size_t from);

/* What values begin with, in the order of their types: see key_codec.ml. A number, a bool and a date have a part of themselves there: of a
   positive number it is the power of two that is in it, and a negative one is all turned around. */
enum {
  A_MIN_KEY = 1, AN_ABSENT = 2, A_NULL = 3,
  A_NUMBER = 0x40, A_POSITIVE = 0x80, A_ZERO = 0x80, A_SMALL = 0x81, A_ONE = 0x89, A_WHOLE = 0xbe, A_GREAT = 0xbf,
  A_TEXT = 0xc0, A_DOCUMENT, AN_ARRAY, A_BINARY, AN_ID, A_FALSE, A_TRUE, AN_EARLY_DATE, A_DATE, A_LATE_DATE, A_TIMESTAMP, A_REGEX, A_CODE,
  A_CODE_WITH_SCOPE, A_MAX_KEY
};

static inline int is_number(uint8_t first) { return first >= A_NUMBER && first < A_TEXT; }

/* What comes behind the value at p, whose bytes are all turned around if [turn] is 255 and not 0. NULL if it does not end, or is
   nested too deeply. */
bytes behind_any(bytes p, bytes end, uint8_t turn);

/* from its first letter on */
static inline bytes behind_text(bytes p, bytes end, uint8_t turn) {
  const uint64_t turned = turn ? ~0ull : 0;
  for (; end - p >= 8; p += 8) {
    const uint64_t z = zeros(load64(p) ^ turned);
    if (z) return p + (__builtin_ctzll(z) >> 3) + 1;
  }
  while (p < end) if (*p++ == turn) return p;
  return NULL;
}

/* The same, soon for those that are the most frequent. */
static inline bytes behind(bytes p, bytes end, uint8_t turn) {
  static const uint8_t sizes[256] = {
    [A_MIN_KEY] = 1, [AN_ABSENT] = 1, [A_NULL] = 1, [AN_ID] = 13, [A_FALSE] = 1, [A_TRUE] = 1, [AN_EARLY_DATE] = 9, [A_DATE] = 7, [A_LATE_DATE] = 9,
    [A_TIMESTAMP] = 9, [A_MAX_KEY] = 1 };
  if (p >= end) return NULL;
  uint8_t first = *p ^ turn;
  if (is_number(first) && end - p >= 9) {
    const uint64_t turned = (first < A_POSITIVE) != (turn != 0) ? ~0ull : 0;
    if (first < A_POSITIVE) first = ~first;
    if (first == A_ZERO) return p + 1;
    /* its last byte is the first that has no one at the end */
    uint64_t last = ~(load_big(p + 1) ^ turned) & 0x0101010101010101ull;
    if (first == A_SMALL || first >= A_WHOLE) last &= 1;
    if (last) return p + 2 + __builtin_clzll(last) / 8;
  }
  if (first == A_TEXT) return behind_text(p + 1, end, turn);
  const size_t size = sizes[first];
  return size && (size_t)(end - p) >= size ? p + size : behind_any(p, end, turn);
}

/* Whether a value that begins with this byte is null, or stands for nothing: a key does not tell them apart. */
static inline int is_null(uint8_t first, uint8_t turn) { return (first ^ turn) == AN_ABSENT || (first ^ turn) == A_NULL; }

/* What a sort goes by: of each field the least value at its path, or the greatest and all bytes turned around. Which elements
   belong together, if there are arrays in two fields, and what a number in a path means in one, is for Path.tuples to say.

   Most documents come behind the last one that is wanted, if there is a [last], and their first field says so. Then the others are not looked for: BEYOND_LAST, and
   nothing is written. */
enum { NOT_ENCODED = 0, ENCODED = 1, BEYOND_LAST = 2 };
typedef struct { size_t at, size; } key_text; /* where the last one is in the same buffer */
int encode_for_sort(buffer *b, value fields, raw doc, value letters, const key_text *last);

/* Whether a sort can stop there, behind this field of so many: two others could be arrays, which is a mistake that has to be told. */
static inline int may_stop_behind(uint32_t field, uint32_t fields) { return field + 1 < fields && field + 2 >= fields; }

/* whether all that begin with the text from there to the end come behind the last one */
static inline int is_beyond(const buffer *b, size_t from, const key_text *last) {
  const size_t size = b->size - from;
  return memcmp(b->at + from, b->at + last->at, size < last->size ? size : last->size) > 0;
}

#endif
