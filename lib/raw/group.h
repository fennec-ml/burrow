/* Rows whose values in some fields are the same come together, and of others each group has a sum or the like. */

#ifndef BURROW_GROUP_H
#define BURROW_GROUP_H

#include "keys.h"

typedef struct groups groups;

/* A TOTAL has what a sum and an average need. The others give a value: the least one that is not null, the greatest, that of the first row, and of the last. */
enum kind { TOTAL, LEAST, GREATEST, FIRST, LAST };
enum { WHOLE = -1 /* the field of a fold that is of the documents themselves */ };
typedef struct { enum kind kind; int field; } fold;

/* The rows are grouped by so many fields. Both arrays stay where they are. If [others] have groups of the same rows, it is written down where the first row
   of each group was. NULL without memory. */
groups *groups_of(const int *by, uint32_t n_by, const fold *folds, uint32_t n_folds, int others);
void forget_groups(groups *g);

/* Adds these rows in their order, of which there is one at least and each stands for so many documents. Their keys are made. [letters] are those of the
   collation, or 0. No value is INSIDE, but for that of a TOTAL, where it does not count, and none is ODD. It ASKS for two values that only OCaml can compare. */
enum outcome group_rows(groups *g, const batch *b, const keys *made, const uint64_t *rows, int64_t times, value letters);
unwritten *unwritten_in(groups *g);

/* The next groups for OCaml, in the order of their first rows, wherever they are: a list of Calculate.group, which is empty at the end. */
value next_groups(groups *const *all, uint32_t n);

#endif
