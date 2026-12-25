/* The measurements of a time series as rows, out of the columns of their buckets: see buckets.mli. Nobody makes documents of them, but for somebody who asks for
   one. */

#ifndef BURROW_BUCKETS_H
#define BURROW_BUCKETS_H

#include "arena.h"
#include "batch.h"

typedef struct buckets buckets;

/* [series] is a Buckets.t, and the fields are as those of a gathering: neither is moved. All of it is in this arena. NULL without memory. */
buckets *buckets_of(value series, value fields, uint32_t deciding, arena **all);

/* The next ones, which stay where they are as long as there are rows of them. */
void begin_buckets(buckets *b, const item *found, uint32_t n);

/* As many rows as there is room for, with what decides which of them count and which are sure; none, and there have to be others. What does not lie in the file is
   made in the arena, and is there until who has it lets go of it. */
int next_measurements(buckets *b, batch *to, arena **made);

/* the other fields, if any of the rows is still chosen */
int fill_measurements(buckets *b, batch *to, arena **made);

/* one of them as a document */
int find_measurement(buckets *b, uint32_t row, item *to, arena **made);

/* so many buckets have been opened */
size_t so_many_opened(const buckets *b);

#endif
