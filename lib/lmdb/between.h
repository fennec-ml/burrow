/* What has changed in a table from one state to a later one, while both can be read. Nobody writes to a page that somebody can
   see. So where both trees lead to the same page all below it is the same, and is passed over: what a few writes have changed is
   found with a few look-ups, however large the table is. It can also be another table that has taken the place of the first. */

#ifndef BURROW_BETWEEN_H
#define BURROW_BETWEEN_H

#include "leaves.h"

/* so they are called in the program, see leaves.h */
#define between_next burrow_next_between
#define between_open burrow_open_between
#define between_size burrow_size_of_between

/* It can be moved, and needs no end. */
typedef struct between between;
extern const size_t between_size;

/* 0 if nothing has changed. In table 0 and in one that was not known yet there is nothing. */
int between_open(MDB_txn *was, MDB_dbi its, MDB_txn *now, MDB_dbi table, between *);

/* The next ones in the order of their keys, two entries each: as it was, and as it is, with no data.mv_data where there is
   none. At the end there are no more. What cannot be read, in a file that is damaged, counts as not there, and why that is so is
   returned at the end instead of 0. */
int between_next(between *, entry *into, uint32_t room, uint32_t *n);

#endif
