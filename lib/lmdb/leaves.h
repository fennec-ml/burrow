/* What LMDB has no functions for: the entries of a table by the leaf, and many records at once. Nothing here writes, and what
   is found lies in the map: it is good until the transaction ends, or writes. */

#ifndef BURROW_LEAVES_H
#define BURROW_LEAVES_H

#include <stdint.h>

#include "mdb_names.h"
#include "lmdb.h"

/* so they are called in the program, which can have functions with such names of its own */
#define check burrow_check
#define entry_by_chance burrow_entry_by_chance
#define expect_twigs burrow_expect_twigs
#define find_all burrow_find_all
#define leaves_are_far burrow_leaves_are_far
#define so_many_together burrow_so_many_together
#define walk_around burrow_walk_around
#define walk_estimate burrow_walk_estimate
#define walk_between burrow_walk_between
#define walk_leap burrow_walk_leap
#define walk_next burrow_walk_next
#define walk_on burrow_walk_on
#define walk_ready burrow_walk_ready
#define walk_skip burrow_walk_skip
#define walk_spread burrow_walk_spread
#define walk_start burrow_walk_start
#define walk_to burrow_walk_to

typedef struct { MDB_val key, data; int sure; /* for whoever reads them, nothing here looks at it */ } entry;

enum { LONGEST_KEY = 4096 /* longer than any that LMDB takes */ };

/* As many as [find_all] looks up in one go, and as [MOST_TOGETHER] if they come from the disk, which brings many in the time of one. */
enum { TOGETHER = 32, MOST_TOGETHER = 128 };

/* What is on its way for somebody who goes through a table; see ahead.c. A leaf is known by what [left] is when the way is there. */
typedef struct {
  uint64_t since, look; /* the last look at the clock, and the leaf before which the next one is */
  uint64_t leaf;        /* the documents that have pages of their own, up to an entry of this leaf */
  uint32_t entry;
  uint32_t pages;       /* so many of these are not used yet */
  uint32_t leaves;      /* so many leaves behind the one where the way was at the last look */
  uint32_t pace;        /* so many leaves from one look to the next */
} coming;

/* A key that is looked for, and its first eight bytes, with zeros behind a shorter one: these decide nearly always. */
typedef struct { MDB_val key; uint64_t eight; } sought;

/* A way through a table. LMDB does not know of it, so there is nothing to close. One with only zeros in it is at its end. */
typedef struct {
  uint64_t cursor[52];
  uint64_t left; /* so many leaves it can still come to */
  sought lo, hi;
  uint32_t at, end; /* what is left of the leaf */
  int backwards, more; /* more: the next leaf counts, too */
  coming ahead;
} walk;

/* From lo to before hi, or that turned around. An empty lo is before everything, and no hi.mv_data behind it. */
int walk_start(walk *w, MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, int backwards);

/* The same for a way that has been in this table without a leap, or in none. If the range comes behind the last one of it, it goes there from where it is, and
   not from the root. */
int walk_on(walk *w, MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, int backwards);

/* the next ones, all from one leaf; none at the end */
int walk_next(walk *w, entry *into, uint32_t room, uint32_t *n);

/* passes over so many without a look at them; fewer at the end */
int walk_skip(walk *w, size_t most, size_t *passed);

/* On to the first key that is not before this one; backwards, to the last one that is. The key may be gone afterwards.
   [far] says whether that has saved more than it took. */
int walk_to(walk *w, MDB_val key, int *far);

/* The ends of the leaf in which the way is, be they in the range or not; 0 if there is nothing. */
int walk_around(const walk *w, entry *first, entry *last);

/* The same, forwards, and about how many entries there are. It is exact if they are in one leaf or in two. */
int walk_estimate(walk *w, MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, size_t *n);

/* The same, and as many ways into the range: the first begins at its beginning, and the others behind equal parts of it. If it is empty there are none. */
int walk_spread(MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, int backwards, walk *ways, uint32_t n, size_t *all);

/* The pages to which so many nodes of one branch lead: leaves, or the branches above them. */
typedef struct { const void *branch; uint32_t at, n; } twig;

/* For several threads that go through one range together. [walk_leap] goes on over so many leaves, or fewer, without a look at any of them, and says from
   which key on the others are; backwards they are before it. No key.mv_data: these were the last ones, and the way is over. So who has begun a way where the
   last leap has begun, and up to there, has all of it between them. A way that has leapt reads nothing any more. The first twig has the leaves, and the
   second one some branches that come later, each of them once. */
int walk_leap(walk *w, uint32_t leaves, MDB_val *key, twig over[2]);

/* Whether leaves had to come from the disk the last time. Then those that are needed soon are to be asked for, and nobody waits here. */
int leaves_are_far(const MDB_txn *txn);
void expect_twigs(const MDB_txn *txn, const twig *twigs, uint32_t n);

/* Several threads can read this table with this transaction from now on: what it writes down when it comes to a table for the first time is there.
   MDB_INCOMPATIBLE if it writes. [leaves] are as many as have about so many entries together. */
int walk_ready(MDB_txn *txn, MDB_dbi table, size_t entries, uint32_t *leaves);

/* About how many entries there are between two places of one way, with leaps or without. It must have begun somewhere, and not be over. */
size_t walk_between(const walk *start, const walk *w);
static inline int walk_is_over(const walk *w) { return w->at >= w->end && !w->more; }

/* Looks up records of one table. It knows where the last one was, for an index often leads from one record to the one beside it.
   In a new one is nothing but zeros. */
typedef struct {
  uint64_t cursor[52];
  void *leaf;
  uint32_t at, row; /* row: how many were beside one another */
  int step;
  uint32_t trusts, pace; /* so many times before the next look at the clock, and how many it were after the last one; see is_time_to_look */
} finder;

/* One of those two: what holds for the last ones that were looked up. */
uint32_t so_many_together(const MDB_txn *txn);

/* The data for each key, and where the key itself lies; data.mv_data is NULL if there is no such record. */
int find_all(finder *f, MDB_txn *txn, MDB_dbi table, entry *wanted, uint32_t n);

/* The key of some entry, to which [chance] leads. [among] is how many there would be if all pages were as full as those on the way, but for the root: so many
   times less often is this one found than one that is alone in its pages. MDB_NOTFOUND if there is none. */
int entry_by_chance(MDB_txn *txn, MDB_dbi table, uint64_t chance, MDB_val *key, uint64_t *among);

/* Raises in OCaml what the number says, if it is not 0; see lmdb_stubs.c. */
void check(int rc);

#endif
