/* The values of one field in many documents, one after the other. A number, a date or an ObjectId is kept as its difference to the one
   before it, and the same difference again takes nothing. So a measurement takes a byte or two of it, and is added without looking at
   the others.

   A column is a head, the name with a zero behind it, and steps. Each is a number, seven bits to a byte, whose last bits say what it is:

     ....0  NEAR     the next value is so much more than the last one
     ..001  AGAIN    so many more follow with the same difference, or the same value
     ..011  NOTHING  so many documents have no such field
     ..101  WHOLE    a value follows, its type first; a double has so many decimals
     ..111  INTEGER  as NEAR, but this one is an int32 among doubles: so does JavaScript write them */

#ifndef BURROW_COLUMN_H
#define BURROW_COLUMN_H

#include "buffer.h"
#include "raw.h"

typedef struct {
  uint32_t size, rows;     /* of the whole; behind these rows there is nothing */
  uint32_t literal, again; /* where the last WHOLE is, and the last step if that is an AGAIN; 0 for none */
  uint64_t last, step;     /* the last value as a number, and the last difference */
} head;

/* Whether there is a column at p that ends before [end], and its head and name. */
int column_at(bytes p, bytes end, head *h, uint32_t *name_size);
static inline bytes name_of(bytes column) { return column + sizeof(head); }

/* ---- writing; not without memory ------------------------------------------------------------------ */

int column_begin(buffer *column, bytes name, uint32_t name_size);

/* the value of this row, unless it has one */
int column_add(buffer *column, uint32_t row, raw v);

/* ---- reading ------------------------------------------------------------------------------------------ */

typedef struct {
  bytes at, end;       /* the next step, and the end of all */
  uint32_t left;       /* so many more values does this one stand for */
  uint8_t kind, scale;
  uint64_t last, step;
  raw literal;
  uint8_t room[16];
} reader;

void column_open(reader *r, bytes column, const head *h, uint32_t name_size);

/* one that has this value in all rows */
void column_same(reader *r, raw v);

/* The value of the next row. It is ABSENT if there is none, and good until the next one. */
raw column_next(reader *r);

/* The next values at once, [most] at least 1 of them and as many as are alike: there are none; or all are the same one, that in [literal]; or numbers with the
   type of that, or int32 among doubles, for which [number_at] says what each is. */
enum alike { NONE_THERE, THE_SAME, NUMBERS, INTEGERS };
enum alike column_run(reader *r, uint32_t most, uint64_t *numbers, uint32_t *rows);

/* Such numbers as doubles, in their place. */
void as_doubles(const reader *r, uint64_t *numbers, uint32_t rows);

/* One of them, good until the next one. */
raw number_at(reader *r, enum alike kind, uint64_t number);

#endif
