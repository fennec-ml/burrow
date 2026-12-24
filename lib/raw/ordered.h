/* Rows in an order, or only the first ones of it, or those that count as they come: of each no more than what its source keeps of it, and what it goes by. */

#ifndef BURROW_ORDERED_H
#define BURROW_ORDERED_H

#include "grouped.h"

typedef struct ordered ordered;

/* The [Rows] of a Calculation.result, and the arena, stay where they are. NULL without memory. */
ordered *ordered_of(value rows, arena **to);
void forget_ordered(ordered *o);

/* Adds these rows of a batch that is from there, as all batches are. It ASKS for what some of them go by, if only OCaml can say it, and then the same call goes
   on. [letters] are those of the collation, or 0. What went wrong is in [rc], if it is not DONE: NO_MEMORY can also be something else. */
enum outcome order_rows(ordered *o, const batch *b, const uint64_t *rows, source *from, value letters, int *rc);

/* Those that it asks for, and what they go by, a list of texts: of all that still have a bit then. It answers 0, or what went wrong. */
uint64_t *rows_in_question(ordered *o);
int take_texts(ordered *o, const batch *b, source *from, value texts);

/* Whether nothing that comes later can change what comes of it. */
int has_enough(const ordered *o);

/* When all rows are there it has to pass over the first ones, some with each call. Is it done? */
int pass_over(ordered *o);
size_t so_many_rows(const ordered *o); /* that come of it */

/* The next one, as its source has kept it, or NULL at the end; and all of them if they are groups. */
bytes next_kept(ordered *o);
sequence *in_order(ordered *o);

#endif
