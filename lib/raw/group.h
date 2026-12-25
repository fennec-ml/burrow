/* Rows whose values in some fields are the same come together, and of others each group has a sum or the like. */

#ifndef BURROW_GROUP_H
#define BURROW_GROUP_H

#include "arena.h"
#include "elements.h"
#include "keys.h"
#include "moments.h"
#include "ranking.h"
#include "shares.h"
#include "total.h"

typedef struct groups groups;

/* A TOTAL has what a sum and an average need. The next ones give a value: the least one that is not null, the greatest, that of the first row, and of the last.
   EACH has all of them that are there, and EACH_ONCE of those that are the same only the first one. MOMENTS have what a standard deviation needs. The four with
   a [rank] are those of ranking.h, in the same order, and ALL_NUMBERS is for shares.h. */
enum kind { TOTAL, LEAST, GREATEST, FIRST, LAST, EACH, EACH_ONCE, MOMENTS, FIRST_ONES, LAST_ONES, LEAST_ONES, GREATEST_ONES, ALL_NUMBERS };
static inline int has_rank(enum kind kind) { return kind >= FIRST_ONES && kind <= GREATEST_ONES; }
static inline enum ranking_kind ranking_of(enum kind kind) { return (enum ranking_kind)(kind - FIRST_ONES); }
enum { WHOLE = -1 /* the field of a fold that is of the documents themselves */ };
typedef struct { enum kind kind; int field; rank rank; } fold;

/* The rows are grouped by so many fields. Both arrays stay where they are. If [others] have groups of the same rows, it is written down where the first row
   of each group was. All that does not grow is in this arena, which stays where it is. NULL without memory. */
groups *groups_of(const int *by, uint32_t n_by, const fold *folds, uint32_t n_folds, int others, arena **kept);
void forget_groups(groups *g);

/* Adds these rows in their order, of which there is one at least and each stands for so many documents. Their keys are made. [letters] are those of the
   collation, or 0. No value is INSIDE, but for that of a TOTAL, where it does not count. That of a FIRST can be ODD and is the document
   then, which waits until the end; no other one is. It ASKS for two values that only OCaml can compare, or for what only that knows a value by, and it is
   TOO_LARGE if all that an EACH or an EACH_ONCE has of one group would be larger than MongoDB has room for. */
enum outcome group_rows(groups *g, const batch *b, const keys *made, const uint64_t *rows, int64_t times, value letters);
unwritten *unwritten_in(groups *g);

/* ---- when all rows are there ----------------------------------------------------------------------------------- */

/* A group: how many documents it has, its keys, and behind them the states of its folds. All of it stays where it is. */
typedef struct { int64_t documents; uint32_t size, unused; slot keys[]; } record;
/* a value whose type is ABSENT is none yet */
typedef union { total total; struct { slot value; uint8_t *own; uint32_t room; }; elements elements; moments moments; ranking ranking; numbers numbers; } fold_state;
static inline fold_state *states_of(const record *r, uint32_t n_by) { return (fold_state *)&r->keys[n_by]; }

/* The value that this key was made of. */
slot value_of_key(const record *r, uint32_t k);

uint32_t so_many_groups(const groups *g);

/* From group to group, in some order. NULL at the end. */
typedef struct sequence { const record *(*next)(struct sequence *); } sequence;

/* In the order of their first rows, wherever they are; or, [for_firsts], through all that can have come since that was done the last time, if some of them
   wait for what they begin with. */
typedef struct { groups *of; uint32_t passed, chunk; size_t at; } stand;
typedef struct { sequence groups; stand *all; uint32_t left; } tour;
int begin_tour(tour *t, groups *const *all, uint32_t n, int for_firsts, arena **to); /* 0 without memory */

/* The documents that the next ones wait for, and of each the fields as these [folds] have them, see list_odd. What is there comes back in the same way. */
value list_waiting(tour *t, groups *first, const fold *folds);
int take_firsts(groups *first, value written);

#endif
