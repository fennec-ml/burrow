/* How far numbers are from their mean, one after the other: Fold.deviation does the same with the same bits. */

#ifndef BURROW_MOMENTS_H
#define BURROW_MOMENTS_H

#include <math.h>

#include "decimal.h"
#include "order.h"

typedef struct { double count, mean, squares; } moments;

static inline void add_moment(moments *m, double x) {
  const double off = x - m->mean;
  m->count++;
  m->mean += off / m->count;
  m->squares += off * (x - m->mean);
}

/* what is no number does not count */
static inline void add_any_moment(moments *m, const slot *v) {
  if (v->type == DECIMAL) { const decimal d = decimal_at(v->at); add_moment(m, double_of_decimal(&d)); }
  else if (NUMBERS & ONE_TYPE(v->type)) add_moment(m, v->type == DOUBLE ? v->real : (double)v->whole);
}

/* of all of them, or of a sample */
static inline slot deviation_in(const moments *m, int of_sample) {
  const double by = of_sample ? m->count - 1 : m->count;
  if (by <= 0) return (slot){ .type = NOTHING, .at = (bytes) "" };
  return (slot){ .type = DOUBLE, .size = 8, .real = sqrt(m->squares / by) };
}

#endif
