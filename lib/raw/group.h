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
   collation, or 0. No value is INSIDE, but for that of a TOTAL, where it does not count. That of a FIRST can be ODD and is the document
   then, which waits until the end; no other one is. It ASKS for two values that only OCaml can compare. */
enum outcome group_rows(groups *g, const batch *b, const keys *made, const uint64_t *rows, int64_t times, value letters);
unwritten *unwritten_in(groups *g);

/* When all rows are there: whether some groups wait for what they begin with. Then these are the next ones of them in the order of their first rows, wherever they
   are: their documents, and of each the fields as these [folds] have them, see list_odd. What is there comes back in the same way. */
int are_waiting(groups *const *all, uint32_t n);
value list_waiting(groups *const *all, uint32_t n, const fold *folds);
int take_firsts(groups *first, value written);

/* The next groups for OCaml, in the same order: a list of Calculate.group, which is empty at the end. None waits any more. */
value next_groups(groups *const *all, uint32_t n);

#endif
