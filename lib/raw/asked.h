/* What is asked of the values in the keys of an index: Plan.value list, copied, for the collector may move it. */

#ifndef BURROW_ASKED_H
#define BURROW_ASKED_H

#include "cell.h"
#include "filter.h"
#include "leaves.h"

/* No hi.mv_data: to the end. [inside] of all areas, so that nobody asks for the place. The [first] eight bytes of both, as numbers, are nearly always enough to
   tell on which side of them a value is. */
typedef struct { MDB_val lo, hi; int inside; struct { uint64_t lo, hi; } first; } range;

/* The places that an index has, and an Area.t list: a cell has to be in all of them. */
typedef struct { frame frame; value areas; } located;

/* What a value has to be in: one of the ranges at..end, or anything if there are none, and where on earth. In a key that goes down
   all bytes of the value are turned around, and so are the ranges. */
typedef struct { uint32_t at, end; const located *place; uint8_t turn; } asked;

/* All that is asked for, behind what asks it in one piece of memory. */
typedef struct {
  range *ranges;
  asked *values;
  located *places;
  char *text;
  uint32_t n_ranges, n_values, n_places;
  size_t whole; /* longer keys may have lost their end */
} questions;

/* ---- copying: first all of it is counted, for as much room as [size_of] says; that has to begin at a multiple of 8 ---- */

typedef struct { size_t ranges, values, places, text; } counted;

void count_range(counted *n, value range);
void count_values(counted *n, value values);
size_t size_of(const counted *n);
void begin_copy(questions *q, const counted *n, void *at);
range *copy_range(questions *q, value range);
/* answers with where those end of which something is asked */
uint32_t copy_values(questions *q, value values);

/* The areas stay where they are, for they can be large: they are roots until this. */
void let_go(questions *q);

/* ---- asking ----------------------------------------------------------------------------------------------- */

/* Where the next key can be of which the answer is another one: behind the first so many bytes of this one, at a bound of a range or
   behind all. Nobody knows it of cells, and of a key that may have lost its end. */
typedef struct { size_t shared; const MDB_val *bound; uint64_t first; int unknown; } border;

/* Whether the values of a key are what first..last say, and its id, which has so many bytes at the end, if one more is asked than there are values. Where they may
   have lost their end the selector has to tell, unless what is left of the value there is enough. */
enum answer fits(const questions *q, uint32_t first, uint32_t last, MDB_val key, size_t id, int backwards, border *to);

/* whether a value is at a bound or behind it, both with their first eight bytes */
static inline int is_reached(const MDB_val *bound, uint64_t first, bytes value, size_t n, uint64_t eight) {
  return first != eight ? first < eight : compare_text(bound->mv_data, bound->mv_size, value, n) <= 0;
}

/* whether two keys have the same n bytes first; if not, it is nearly always the last of them that differ */
static inline int begin_alike(bytes p, bytes q, size_t n) {
  if (n < 8) return first_eight(p, n) == first_eight(q, n);
  return load64(p + n - 8) == load64(q + n - 8) && (n == 8 || memcmp(p, q, n - 8) == 0);
}

/* Whether the answer for a key is that for one behind it as well: that has the same values before the border, and is not beyond it. */
static inline int holds(const questions *q, const border *to, const MDB_val *key, const MDB_val *behind, int backwards) {
  const size_t n = to->shared;
  if (to->unknown || behind->mv_size < n || behind->mv_size >= q->whole || !begin_alike(key->mv_data, behind->mv_data, n)) return 0;
  bytes p = (bytes)behind->mv_data + n;
  const size_t left = behind->mv_size - n;
  return !to->bound || is_reached(to->bound, to->first, p, left, first_eight(p, left)) == backwards;
}

#define for_each(x, l) for (value l_##x = (l), x; l_##x != Val_emptylist && (x = Field(l_##x, 0), 1); l_##x = Field(l_##x, 1))

#endif
