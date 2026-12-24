/* Sums: Query.Total does the same with the same numbers, but for decimals. */

#ifndef BURROW_TOTAL_H
#define BURROW_TOTAL_H

#include "batch.h"

/* A sum, what rounding took from it, and the same without that care, which knows infinities. How many numbers there were, and of which kinds. */
typedef struct { double sum, lost, plain; uint64_t numbers : 62, longs : 1, doubles : 1; } total;

static inline void add_double(total *t, double x) {
  const double sum = t->sum, part = x + t->lost, taken = t->lost - (part - x), whole = sum + part, back = whole - sum;
  t->sum = whole;
  t->lost = taken + (sum - (whole - back) + (part - back));
  t->plain += x;
}

/* a double holds only half of its digits */
static inline void add_long(total *t, int64_t n) {
  const int64_t high = n / (1ll << 32) * (1ll << 32);
  add_double(t, (double)(n - high));
  add_double(t, (double)high);
}

/* What is no number does not count. False for what only OCaml can add. */
static inline int add_slot(total *t, const slot *s) {
  switch (s->type) {
    case DOUBLE: add_double(t, s->real); t->doubles = 1; break;
    case INT32: add_double(t, (double)s->whole); break;
    case INT64: add_long(t, s->whole); t->longs = 1; break;
    default: return s->type != DECIMAL && s->type != ODD;
  }
  t->numbers++;
  return 1;
}

#endif
