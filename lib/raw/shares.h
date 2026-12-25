/* All numbers of a group, and which of them are at some percentiles: as Fold.percentiles has them. */

#ifndef BURROW_SHARES_H
#define BURROW_SHARES_H

#include "arena.h"
#include "batch.h"

/* So many numbers in a row, each as a whole number that has the same order, see [ordered_bits]. */
typedef struct run { struct run *next; uint32_t count, room; int64_t all[]; } run;
typedef struct { run *first, *last; uint64_t count; } numbers;

enum { FEW_NUMBERS = 6, MANY_NUMBERS = 1 << 13 };

/* The bits of a negative double go down where it goes up. Of the two zeros the negative one comes first. */
static inline int64_t ordered_bits(double x) { int64_t n; memcpy(&n, &x, 8); return n ^ (int64_t)((uint64_t)(n >> 63) >> 1); }
static inline double of_ordered_bits(int64_t n) { double x; n ^= (int64_t)((uint64_t)(n >> 63) >> 1); memcpy(&x, &n, 8); return x; }

/* NaN is none. False without memory. */
static inline int add_number_to(numbers *l, double x, arena **to) {
  run *r = l->last;
  if (x != x) return 1;
  if (!r || r->count == r->room) {
    const uint32_t room = !r ? FEW_NUMBERS : r->room < MANY_NUMBERS / 2 ? 2 * r->room : MANY_NUMBERS;
    if (!(r = allot(to, sizeof(run) + room * sizeof(int64_t)))) return 0;
    *r = (run){ .room = room };
    if (l->last) l->last->next = r;
    else l->first = r;
    l->last = r;
  }
  r->all[r->count++] = ordered_bits(x);
  l->count++;
  return 1;
}

/* The numbers at these shares, each from 0 to 1. There is one at least. False without memory. */
int numbers_at(const numbers *l, const double *shares, uint32_t n, double *to, arena **made);

#endif
