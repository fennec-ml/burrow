#include "order.h"

#include "decimal.h"
#include "key.h"

int compare_with_decimals(const slot *a, const slot *b) {
  if (a->type != DECIMAL) return -compare_with_decimals(b, a);
  const decimal x = decimal_at(a->at);
  if (b->type == DOUBLE) return compare_with_double(&x, b->real);
  return compare_decimals(x, b->type == DECIMAL ? decimal_at(b->at) : decimal_of_long(b->whole));
}

/* No document has so much. But folds and programs can compare the same large value many times. */
enum { LARGE = 1 << 24 };

static int compare_others_at(const slot *a, const slot *b, value letters, buffer *written, int *c, int levels);

/* Two documents or two arrays, by what is in them: of a field its type, then its name, and then its value. */
static int compare_inside(raw a, raw b, value letters, buffer *written, int *c, int levels) {
  rest x = inside(a), y = inside(b);
  if (levels == 0) return 0;
  for (;;) {
    field f, g;
    const int more = next(&x, &f), also = next(&y, &g);
    if (more == BROKEN || also == BROKEN) return 0;
    if (more != FOUND || also != FOUND) { *c = (more == FOUND) - (also == FOUND); return 1; }
    if (a.type == DOCUMENT) {
      if ((*c = raw_rank(f.value.type) - raw_rank(g.value.type))) return 1;
      if ((*c = compare_text(f.name, f.name_size, g.name, g.name_size))) return 1;
    }
    const slot v = as_slot(f.value), w = as_slot(g.value);
    if (are_numbers(&v, &w)) *c = compare_numbers(&v, &w);
    else if (!compare_others_at(&v, &w, letters, written, c, levels - 1)) return 0;
    if (*c) return 1;
  }
}

static int compare_others_at(const slot *a, const slot *b, value letters, buffer *written, int *c, int levels) {
  if ((*c = raw_rank(a->type) - raw_rank(b->type))) return 1;
  switch (a->type) {
    case NOTHING: case UNDEFINED: case MIN_KEY: case MAX_KEY: *c = 0; return 1;
    case DOUBLE: case INT32: case INT64: case DECIMAL: *c = compare_with_decimals(a, b); return 1;
    case DATE: *c = compare_long(a->whole, b->whole); return 1;
    case BOOL: *c = (a->whole != 0) - (b->whole != 0); return 1;
    case TIMESTAMP: { const uint64_t x = load64(a->at), y = load64(b->at); *c = (x > y) - (x < y); return 1; }
    case OBJECT_ID: *c = memcmp(a->at, b->at, 12); return 1;
    default: break;
  }
  const raw x = { a->at, a->size, a->type }, y = { b->at, b->size, b->type };
  if (x.type == STRING && y.type == STRING && !letters) { *c = compare_text(text(x), text_size(x), text(y), text_size(y)); return 1; }
  if (x.type == y.type && (x.type == DOCUMENT || x.type == ARRAY)) return compare_inside(x, y, letters, written, c, levels);
  written->size = 0;
  if ((size_t)x.size + y.size > 2 * LARGE || !encode(written, x, letters)) return 0;
  const size_t middle = written->size;
  if (!encode(written, y, letters)) return 0;
  *c = compare_text(written->at, middle, written->at + middle, written->size - middle);
  return 1;
}

int compare_others(const slot *a, const slot *b, value letters, buffer *written, int *c) { return compare_others_at(a, b, letters, written, c, LEVELS); }
