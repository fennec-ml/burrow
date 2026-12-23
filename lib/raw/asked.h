/* What is asked of the values in the keys of an index: Plan.value list, copied, for the collector may move it. */

#ifndef BURROW_ASKED_H
#define BURROW_ASKED_H

#include "cell.h"
#include "filter.h"
#include "leaves.h"

typedef struct { MDB_val lo, hi; } range; /* no hi.mv_data: to the end */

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

void count_ranges(counted *n, value ranges);
void count_values(counted *n, value values);
size_t size_of(const counted *n);
void begin_copy(questions *q, const counted *n, void *at);
void copy_ranges(questions *q, value ranges);
void copy_values(questions *q, value values);

/* The areas stay where they are, for they can be large: they are roots until this. */
void let_go(questions *q);

/* ---- asking ----------------------------------------------------------------------------------------------- */

/* Where the next key can be that fits: behind the first so many bytes of this one, at a bound of a range or behind all. Nobody
   knows it of a cell that is elsewhere. */
typedef struct { size_t shared; const MDB_val *bound; int unknown; } miss;

/* Whether the values in the key are what first..last say. One that may have lost its end is left to the selector. */
enum answer fits(const questions *q, uint32_t first, uint32_t last, const entry *e, int backwards, miss *m);

#define for_each(x, l) for (value l_##x = (l), x; l_##x != Val_emptylist && (x = Field(l_##x, 0), 1); l_##x = Field(l_##x, 1))

#endif
