/* The rows that $unwind makes of others: one for each element of an array that they have. */

#ifndef BURROW_UNWOUND_H
#define BURROW_UNWOUND_H

#include "arena.h"
#include "batch.h"

/* A Calculation.unwound, outside of the heap. */
typedef struct {
  int array;       /* the rows above have it in this column, */
  uint32_t names;  /* and its path has so many */
  int keeps;       /* who has no element is a row as well */
  value inside;    /* the paths that are asked for in the unwound */
  value places;    /* where each field of the new rows is: a Calculation.place */
} unwinding;

typedef struct unwound unwound;

/* All of it is in this arena. NULL without memory. */
unwound *unwound_of(const unwinding *asked, arena **all);

/* These rows are next, and stay until all of their elements have come. */
void begin_unwound(unwound *e, const batch *above, const uint64_t *rows);

/* The next ones, or none if all have come. Their vectors are good until the one after them. False without memory. */
int next_unwound(unwound *e, batch *b);

/* whose element a row of the last batch is, and its number among those */
uint32_t row_above(const unwound *e, uint32_t row);
uint32_t number_there(const unwound *e, uint32_t row);

#endif
