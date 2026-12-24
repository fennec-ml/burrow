/* What is asked of rows, many at once: a Calculation.test. */

#ifndef BURROW_CONDITION_H
#define BURROW_CONDITION_H

#include "arena.h"
#include "batch.h"

typedef struct condition condition;

/* The test stays where it is, see outside.h. NULL without memory. */
const condition *condition_of(value test, arena **all);

/* The same for a single Selector.At, whatever its path is: it is asked of the first of the fields. */
const condition *condition_on(value at, arena **all);

/* Which of the [open] rows pass, and of which only OCaml can say. [fields] are the vectors that the test names. The [work] is that of filter.h: once there is
   TOO_MUCH, OCaml is to say it of all the others. */
void ask_rows(const condition *c, const vector *fields, uint32_t rows, const uint64_t *open, uint64_t *passed, uint64_t *maybe, size_t *work);

#endif
