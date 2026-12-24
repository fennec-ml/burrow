#include "beside.h"

#include <math.h>

#include "path.h"

/* What has a type of its own, or the usual one of several. A text is among them if it is not by a collation. */
enum { PLAIN = 1 << ABSENT | 1 << INT32 | 1 << OBJECT_ID | 1 << BOOL | 1 << DATE | 1 << TIMESTAMP };
static inline uint32_t plain_ones(int is_collated) { return PLAIN | (uint32_t)!is_collated << STRING; }

static int which_other(const raw *v) {
  switch (v->type) {
    case MIN_KEY: case MAX_KEY: return 0;
    case NOTHING: case UNDEFINED: return 1;
    case INT64: { const int64_t n = load64(v->at); return n == (int32_t)n ? 2 : 1; }
    case DOUBLE: {
      const uint64_t bits = load64(v->at);
      const double f = load_double(v->at);
      if (bits == 1ull << 63 || (isnan(f) && bits != 0x7ff8ull << 48)) return ONLY_THE_DOCUMENT;
      return f >= INT32_MIN && f <= INT32_MAX && f == (int32_t)f;
    }
    case BINARY: return v->at[4] == 2 ? ONLY_THE_DOCUMENT : 0;
    default: return ONLY_THE_DOCUMENT;
  }
}

/* which one a value is of those with the same key */
static inline uint64_t which(const raw *v, uint32_t plain) { return v->type < 32 && plain >> v->type & 1 ? 0 : which_other(v); }

/* Of the _id, by which it lies, it can only be said if that comes before all the values. */
static uint64_t which_later_id(raw doc, const raw *values, uint32_t n, uint32_t plain) {
  field f;
  rest r = inside(doc);
  while (next(&r, &f) == FOUND) {
    if (f.name_size != 3 || memcmp(f.name, "_id", 3) != 0) continue;
    for (uint32_t i = 0; i < n; i++) if (values[i].type != ABSENT && values[i].at < f.value.at) return ONLY_THE_DOCUMENT;
    return which(&f.value, plain);
  }
  return ONLY_THE_DOCUMENT;
}

static inline uint64_t which_id(int ids, raw doc, size_t size, const raw *values, uint32_t n) {
  static const uint8_t name[4] = "_id";
  if (ids == NUMBERS || size >= LONGEST_ID) return ONLY_THE_DOCUMENT;
  const uint32_t plain = plain_ones(ids == COLLATED);
  /* nearly always it is the first field */
  if (doc.size > 9 && load32(doc.at + 5) == load32(name) && doc.at[4] < 32 && plain >> doc.at[4] & 1) return 0;
  return which_later_id(doc, values, n, plain);
}

/* Values lie in a document as its fields do. 0 if they do so in the same order as here. */
static uint64_t order_of(const raw *values, uint32_t n) {
  uint64_t order = 0;
  for (uint32_t i = 0; i < n; i++) {
    uint32_t before = 0;
    if (values[i].type != ABSENT) for (uint32_t k = i + 1; k < n; k++) before += values[k].type != ABSENT && values[k].at < values[i].at;
    order = order * (n - i) + before;
  }
  return order;
}

/* the bytes that have room for all orders of so many */
static const uint8_t room[MOST_IN_ORDER + 1] = { 0, 0, 1, 1, 1, 1, 2, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8 };

void put_beside(beside *b, saying how, raw doc, size_t id, const raw *values, uint32_t n) {
  uint32_t size = 1;
  b->at[0] = id < LONG_ID ? id : LONG_ID;
  if (id >= LONG_ID) b->at[1] = id >> 8, b->at[2] = id, size = 3;
  if (how.ids == OF_ROWS) {
    b->at[0] |= SEVERAL;
    b->size = size;
    return;
  }
  if (n > MOST_SAID) n = 0;
  const uint32_t plain = plain_ones(how.is_collated);
  uint64_t all = which_id(how.ids, doc, id, values, n), order;
  for (uint32_t i = 0; i < n; i++) all |= which(&values[i], plain) << 2 * (i + 1);
  if (n > MOST_IN_ORDER) b->at[0] |= MOVED;
  else if (n > 1 && (order = order_of(values, n)) != 0) {
    b->at[0] |= MOVED;
    order = little64(order);
    memcpy(b->at + size, &order, sizeof order);
    size += room[n];
  }
  b->size = size + (all ? (71 - __builtin_clzll(all)) / 8 : 0);
  all = little64(all);
  memcpy(b->at + size, &all, sizeof all);
}
