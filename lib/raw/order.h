/* The order of two values in their slots, as Collation.compare has it. */

#ifndef BURROW_ORDER_H
#define BURROW_ORDER_H

#include "batch.h"
#include "buffer.h"
#include "compare.h"

/* what a double is without more ado, and all numbers but decimals */
#define REALS (ONE_TYPE(DOUBLE) | ONE_TYPE(INT32))
#define NUMBERS (REALS | ONE_TYPE(INT64))

static inline int compare_numbers(const slot *a, const slot *b) {
  if (a->type == DOUBLE) return b->type == DOUBLE ? compare_double(a->real, b->real) : -compare_long_double(b->whole, a->real);
  return b->type == DOUBLE ? compare_long_double(a->whole, b->real) : compare_long(a->whole, b->whole);
}

/* the same if one of them is a decimal at least */
int compare_with_decimals(const slot *a, const slot *b);

int compare_others(const slot *a, const slot *b, value letters, buffer *written, int *c);

/* [*c] is less than 0 if a comes first. What this answers is whether it could: see encode of key.h, which needs some room for values that are not simple. */
static inline int compare_slots(const slot *a, const slot *b, value letters, buffer *written, int *c) {
  if (NUMBERS & ONE_TYPE(a->type) && NUMBERS & ONE_TYPE(b->type)) { *c = compare_numbers(a, b); return 1; }
  return compare_others(a, b, letters, written, c);
}

#endif
