/* One batch on its way from its source to the groups, with all that is found out about it on the way: which rows count, what only OCaml knows of them, and
   their keys. What is asked is the same for all batches and changed by none, so that several of them can be on their way at once. */

#ifndef BURROW_PORTION_H
#define BURROW_PORTION_H

#include "arena.h"
#include "condition.h"
#include "buckets.h"
#include "unwound.h"
#include "formula.h"
#include "gather.h"
#include "keys.h"
#include "scan.h"

/* What the groups need to know of a column: its values, and also what it is where there is an array on the way. OF_FIRSTS: its values, but only those of a document
   with which a group begins are looked at. So where OCaml would have to say one the row has its document, as an ODD value, and nobody asks before the end. */
enum { VALUES = 1, OF_ARRAYS = 2, OF_FIRSTS = 4 };

/* A Calculation.t, outside of the heap: what is asked of the rows of one level. */
typedef struct inquiry inquiry;
struct inquiry {
  const inquiry *above; /* its rows are the elements of arrays that those of this one have, or NULL: they are documents */
  unwinding unwinding;
  int is_above;         /* and nobody groups rows of whose elements others are made */
  value series; /* a Buckets.t, or 0 */
  value fields; /* an array of Path.t, and the first ones decide which rows count */
  uint32_t n_fields, deciding;
  const formula *formula; /* what is computed of them, or NULL */
  uint32_t n_columns; /* its results have the numbers behind those of the fields: so many are both together, */
  uint32_t n_gates;   /* and so many of the results, the first ones, have to be true for a row that counts. */
  uint32_t n_own;     /* So many of those, the first ones, belong to the condition. */
  uint8_t *needs; /* of each of these */
  const condition *condition; /* or NULL: every row counts */
  int whole;      /* somebody asks for the documents themselves */
  int is_number;  /* nobody asks for more than how many rows count */
  int *by;        /* the rows that are grouped have their keys in these columns */
  uint32_t n_by;
  value elements; /* for a distinct, or 0: each value at this path is a row, with this one field, */
  int element;    /* and here the documents have it */
};

/* Documents that a scan finds, or that OCaml has found. */
typedef struct {
  source source;
  gathering *gathering;
  buckets *buckets; /* they are those of a time series, and the rows are its measurements; or NULL */
  arena **made;     /* for what is made of these and goes with a batch, */
  int makes;        /* and somebody may keep one of their documents for longer */
  scan *scan;
  const items *begun; /* what it has found before, which comes first, or NULL */
  item *given;
  uint32_t at, count, room;
  int passing;
  uint64_t first, sure[WORDS];
} documents;

/* What is to be done next, with all rows of the batch or with those from [done] on. LOOK: for values that only OCaml knows. CHECK: the same of what has been computed.
   UNWIND: the next values of a distinct, of which a row can have many. TAKE: the keys of some rows are made, and these can be grouped. */
enum stage { READ, DECIDE, FILL, LOOK, COMPUTE, CHECK, UNWIND, KEYS, TAKE, OVER };

/* The values at one path, one after the other. */
typedef struct {
  trail *trail; /* through the arrays of row [done] if [is_open] */
  int is_open;
  slot *slots;  /* ROWS of them, once a row has more than one */
  vector values;
  batch rows;
  uint64_t all[WORDS];
} each;

/* The rows of a column of which only OCaml knows what they have there, and where that is put. */
typedef struct { uint32_t column; uint64_t rows[WORDS]; slot *to; } odd_ones;

typedef struct portion portion;
struct portion {
  const inquiry *asked;
  portion *above;     /* the rows that have the elements which are its own, or NULL */
  unwound *unwound;
  int above_asks;     /* what is asked last is about those */
  arena **all;    /* what stays from one batch to the next */
  arena *made;    /* and what does not, */
  arena **kept;   /* unless it is to go there when the next one comes */
  documents own;
  source *from;   /* that, or one that somebody else has */
  uint32_t room_rows; /* there is room for so many rows in what follows, once somebody needs it: */
  item *found;    /* the documents of a batch that has none, if somebody asks for them, */
  item *listed;   /* those that OCaml is asked about, */
  slot **slots;   /* and of each field what is there, if OCaml has said something of it */
  enum stage stage;
  batch now;
  const vector *came; /* its fields as the source has them, once all are there */
  uint32_t done, at_once, together; /* so many rows are decided at once at most, and grouped */
  uint64_t chosen[WORDS], doubted[WORDS];
  int is_wrong;   /* and it is the last one, for OCaml has come to a mistake in it */
  size_t arrived; /* so many have counted, in all batches, as far as the condition knows without the gates, */
  size_t *closed; /* and so many of these have not got through each gate, */
  uint8_t *counting; /* and for a number this says 1 of each that has, by its place among all that have come; or NULL */
  int is_known;   /* OCaml has said all of the batch that only it knows, */
  int is_computed; /* and all of it is computed */
  odd_ones *odd;  /* that of each column that has some, */
  uint32_t n_odd;
  uint64_t asking[WORDS]; /* and the rows of which it is asked */
  vector *vectors; /* Those of the batch, with [slots] where there are some. Behind them are the computed ones. */
  desk *desk;   /* or NULL */
  buffer room;
  each *each;     /* or NULL */
  const batch *ready; /* the documents, or values of them */
  uint32_t until, grouped, some; /* so many of its rows have all that is asked for, so many are grouped, and so many of the next ones have keys, */
  uint64_t rows[WORDS];   /* those that count */
  keys keys;
};

/* All of it is 0 before. False without memory. The arena is that of all portions, or its own. */
int begin_portion(portion *p, const inquiry *asked, arena **all);
void forget_portion(portion *p);

/* the documents that those of the first level are read from, unless somebody else has them */
documents *documents_of(portion *p);

/* so many buckets of a time series have been opened */
size_t so_many_buckets(const portion *p);

/* so many rows of this level have got through the first of its gates, up to this one */
size_t so_many_through(const portion *p, const inquiry *level, uint32_t gates);

/* From now on it has the batches of this source; or documents, all of a scan or those that are given. What is made for them goes to the arena if there is one. */
void read_from(portion *p, source *from, arena **kept);

/* For whoever drives it: all is done, there is more to do, or OCaml is to say which of the doubted documents count, what the odd rows have, what the keys
   of some values are, or what rows go by in an order. The keys of one row can be larger than any document, and so can what one group gathers. A mistake that
   OCaml has come to before counts now, see [end_before]. Or it is to be grouped, and then go on. */
enum next { AT_END, MORE, IN_DOUBT, ODD_VALUES, UNWRITTEN, UNSORTED, TOO_MUCH_FOR_ONE, TOO_MUCH_IN_ONE, WRONG, TO_GROUP };

/* It goes on until somebody has to do something, or [*steps] are STEPS. What went wrong is in [rc]. */
enum next bring_on(portion *p, value letters, size_t *steps, int *rc);
void rows_are_grouped(portion *p);
static inline void leave_others(portion *p) { p->stage = OVER; } /* nobody wants any more */

/* ---- what only OCaml says ------------------------------------------------------------------------------------- */

/* the one whose rows are asked about, which all of the following is for */
static inline portion *who_asks(portion *p) { while (p->above_asks) p = p->above; return p; }

/* whether OCaml has come to a mistake in any of them */
static inline int is_wrong_somewhere(const portion *p) { for (; p; p = p->above) if (p->is_wrong) return 1; return 0; }

/* The documents of these rows, one after the other. Once they are so many that they are not to be read at once the others leave the rows. */
value list_documents(portion *p, uint64_t *rows);

/* the documents that are in doubt, and whether each of them counts */
value list_doubted(portion *p);
void let_in(portion *p, value counts);

/* The documents of which only OCaml knows something, as many as can be read at once, and of each the numbers of the columns where that is: the same list if
   those are the same as in the next one. What they have there comes back one after the other, as the fields of these documents. One that has a name is no value. */
value list_odd(portion *p);
int take_known(portion *p, value written);

/* the numbers of the element that each of these rows is, and of those that it is in: its own first */
value list_places(const portion *p);

/* Of these documents, or of those in doubt, the one with this number has a mistake. All that comes before it is still to be done, for there can be another one in
   that, which counts then. When that is over the answer is WRONG. So it is the mistake of the first document that has one, however many are looked at together. */
void end_before(portion *p, uint32_t number);

#endif
