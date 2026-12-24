/* Rows whose values in some fields are the same come together, and of others each group has a sum or the like. */

#ifndef BURROW_GROUP_H
#define BURROW_GROUP_H

#include "batch.h"

typedef struct groups groups;

/* A TOTAL has what a sum and an average need. The others give a value: the least one that is not null, the greatest, that of the first row, and of the last. */
enum kind { TOTAL, LEAST, GREATEST, FIRST, LAST };
enum { WHOLE = -1 /* the field of a fold that is of the documents themselves */ };
typedef struct { enum kind kind; int field; } fold;

/* The rows are grouped by so many fields. Both arrays stay where they are. NULL without memory. */
groups *groups_of(const int *by, uint32_t n_by, const fold *folds, uint32_t n_folds);
void forget_groups(groups *g);

/* PAUSE: it has taken long enough, and the same call goes on. ASKS: there are values whose keys only OCaml can write, and with these the same call goes on.
   TOO_LARGE: so are the keys of all these rows. Then none of them was added, and it is to be tried with less, if there is more than one. */
enum outcome { DONE, PAUSE, ASKS, TOO_LARGE, NO_MEMORY };

/* Adds these rows in their order, of which each stands for so many documents. [letters] are those of the collation, or 0. No value is INSIDE, but for that of a
   TOTAL, where it does not count, and none is ODD. */
enum outcome group_rows(groups *g, const batch *b, const uint64_t *rows, int64_t times, value letters);

/* What it ASKS: a list of places as in Calculate.group, and the answer is a list of texts, see Key_codec.encode. False without memory. */
value unwritten(groups *g);
int write_them(groups *g, value keys);

/* The next groups for OCaml, in the order of their first rows: a list of Calculate.group, which is empty at the end. */
value next_groups(groups *g);

#endif
