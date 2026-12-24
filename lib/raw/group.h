/* Rows whose values in some fields are the same come together, and of others each group has a sum or the like. */

#ifndef BURROW_GROUP_H
#define BURROW_GROUP_H

#include "batch.h"

typedef struct groups groups;

/* A TOTAL has what a sum and an average need. The others give a value: the least one that is not null, the greatest, that of the first row, and of the last. */
enum kind { TOTAL, LEAST, GREATEST, FIRST, LAST };
enum { WHOLE = -1 /* the field of a fold that is of the documents themselves */ };
typedef struct { enum kind kind; int field; } fold;

/* What these answer. NOT_KNOWN: there is something that only OCaml knows, as a decimal. The groups are of no use then, for some folds may have the row. */
enum outcome { DONE, NOT_KNOWN, NO_MEMORY };

/* The rows are grouped by so many fields. Both arrays stay where they are. NULL without memory. */
groups *groups_of(const int *by, uint32_t n_by, const fold *folds, uint32_t n_folds);
void forget_groups(groups *g);

/* Adds these rows in their order, of which each stands for so many documents. [letters] are those of the collation, or 0. */
enum outcome group_rows(groups *g, const batch *b, const uint64_t *rows, int64_t times, value letters);

/* one value, for groups by one field and without folds */
enum outcome group_value(groups *g, raw v, int passing, value letters);

/* The next groups for OCaml, in the order of their first rows: a list of Calculate.group, which is empty at the end. */
value next_groups(groups *g);

#endif
