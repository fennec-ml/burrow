/* What has changed in a table from one state to a later one, while both can be read. Nobody writes to a page that somebody can
   see. So where both trees lead to the same page all below it is the same, and is passed over: what a few writes have changed is
   found with a few look-ups, however large the table is. It can also be another table that has taken the place of the first. */

#ifndef BURROW_BETWEEN_H
#define BURROW_BETWEEN_H

#include "leaves.h"

/* so they are called in the program, see leaves.h */
#define between_close burrow_close_between
#define between_next burrow_next_between
#define between_open burrow_open_between

typedef struct between between;

/* [*b] is NULL if nothing has changed. In table 0 and in one that was not known yet there is nothing. */
int between_open(MDB_txn *was, MDB_dbi its, MDB_txn *now, MDB_dbi table, between **b);

/* The next ones in the order of their keys, two entries each: as it was, and as it is, with no data.mv_data where there is
   none. At the end there are no more. */
int between_next(between *, entry *into, uint32_t room, uint32_t *n);

void between_close(between *);

#endif
