/* What is asked of the values in the keys of an index: Plan.value list, copied, for the collector may move it. */

#ifndef BURROW_ASKED_H
#define BURROW_ASKED_H

#include "cell.h"
#include "filter.h"
#include "leaves.h"

typedef struct { MDB_val lo, hi; int inside; } range; /* no hi.mv_data: to the end; [inside] of all areas, so that nobody asks for the place */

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
typedef struct { size_t shared; const MDB_val *bound; int unknown; } border;

/* Whether the values of a key, without its id, are what first..last say. Where it may have lost its end the selector has to tell, unless what is left of the
   value there is enough. */
enum answer fits(const questions *q, uint32_t first, uint32_t last, MDB_val values, int backwards, border *to);

#define for_each(x, l) for (value l_##x = (l), x; l_##x != Val_emptylist && (x = Field(l_##x, 0), 1); l_##x = Field(l_##x, 1))

#endif
