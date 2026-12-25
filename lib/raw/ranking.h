/* The first ones of a group in some order, or the last ones, with what somebody wants of each. As Fold.first_n, last_n, min_n and max_n have them, and a $topN and
   a $bottomN. */

#ifndef BURROW_RANKING_H
#define BURROW_RANKING_H

#include "arena.h"
#include "buffer.h"
#include "elements.h"

/* A Calculation.rank: how many are wanted, and the fields that make the text by which they are ranked, which has all bytes of some turned around. */
typedef struct { int field, is_down; } rank_part;
typedef struct { uint64_t most; const rank_part *parts; uint32_t n_parts; } rank;

/* Of equals the earlier ones are the first; but where the greatest are wanted another equal one never comes in. */
enum ranking_kind { THE_FIRST, THE_LAST, THE_LEAST, THE_GREATEST };

typedef struct {
  uint64_t start, turn;        /* the first bytes of its text, and how many were there before it */
  uint8_t *text, *own;         /* and its value, if that cannot stay where it is, */
  uint32_t size, room, room_of_own;
  slot value;
} ranked;

/* Those that are there are a queue, and the first in it is the next one that has to go. */
typedef struct { ranked *all; uint32_t count, room; uint64_t turns; enum ranking_kind kind; } ranking;

static inline int is_full(const ranking *r, const rank *of) { return r->count == of->most; }

/* Whether it has to do without all whose text begins with this: it is full, and each of these is more. */
int is_hopeless(const ranking *r, bytes text, uint32_t size);

/* One more, in the place of another one if it is full, unless it is not wanted itself: then [*is_in] is 0. False without memory. */
int add_ranked(ranking *r, const rank *of, enum ranking_kind kind, bytes text, uint32_t size, const slot *v, int passing, arena **to, int *is_in);

/* An array of all, or the only one, which is null if there is none. False without memory. */
int write_ranking(const ranking *r, int single, arena **made, slot *to);

/* so many bytes about */
static inline size_t size_of_ranking(const ranking *r) {
  size_t size = NO_FIELDS;
  for (uint32_t i = 0; i < r->count; i++) size += (size_t)r->all[i].value.size + 8;
  return size;
}

#endif
