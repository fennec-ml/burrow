/* The fields that are asked for, out of documents: a source of batches. Each document is gone through once, however many fields there are. */

#ifndef BURROW_GATHER_H
#define BURROW_GATHER_H

#include "arena.h"
#include "batch.h"

typedef struct gathering gathering;

/* An array of Path.t that nobody moves, see outside.h, and how many of them decide which documents count. All of it is in this arena, which stays where it is.
   NULL without memory. */
gathering *gathering_of(value paths, uint32_t deciding, arena **all);

/* So many documents are best in one go for who calculates with them. */
enum { GATHERED = 256 };

/* Makes a batch of these, which can be ROWS, but for what only its source knows: which rows count, and where the first one is among all. They stay where they
   are until it has the others too, which can come at once. False without memory. */
int gather_rows(gathering *g, const item *documents, uint32_t rows, batch *b);

/* the fields that do not decide, for the rows that are [chosen] by now */
int gather_others(gathering *g, batch *b);

#endif
