/* An index of columns in its table: some fields of all documents, value beside value, so that who calculates with them need not go to the documents.

   A block has up to about a thousand documents that lie one behind the other in the collection. It is known by a key: those from this one on are its own, up
   to where the next block begins. The first one has the empty key, and is there even if nothing is written of it. What is written of a document is first only
   noted, and goes into its block together with others: see packing.c.

     a                  what there is at all
     b <key>            the documents of a block
     c <field> <key>    a field of them, see packed.h; there is no such record if none of them has anything there
     n <document>       a note: the values of this document, or nothing if it is gone. It counts more than what the block says. */

#ifndef BURROW_BLOCKS_H
#define BURROW_BLOCKS_H

#include "beside.h"
#include "leaves.h"
#include "packed.h"

/* rows in a block: numbers of two bytes fit twice into a page of LMDB then, those of four once, and those of eight into two pages */
enum { FULL = 960 };
_Static_assert((int)FULL <= (int)ROWS, "a block is a batch, if nothing is noted of it");

/* ---- the keys of its records ---------------------------------------------------------------------------------- */

typedef struct { uint8_t at[LONGEST_ID + 4]; } record_key;

/* What is longer than any key gets none, and is found nowhere. */
static inline MDB_val record_of(record_key *room, char kind, MDB_val key) {
  const size_t size = key.mv_size <= LONGEST_ID ? key.mv_size : 0;
  room->at[0] = (uint8_t)kind;
  if (size) memcpy(room->at + 1, key.mv_data, size);
  return (MDB_val){ size + 1, room->at };
}

static inline MDB_val column_record(record_key *room, uint32_t field, MDB_val key) {
  room->at[0] = 'c', room->at[1] = (uint8_t)(field >> 8), room->at[2] = (uint8_t)field;
  if (key.mv_size) memcpy(room->at + 3, key.mv_data, key.mv_size);
  return (MDB_val){ key.mv_size + 3, room->at };
}

/* of a block or a note */
static inline MDB_val key_in(const entry *record) { return (MDB_val){ record->key.mv_size - 1, (uint8_t *)record->key.mv_data + 1 }; }

/* the next one of a way, without a key at its end */
static inline int next_entry(walk *w, entry *e) {
  uint32_t n;
  const int rc = walk_next(w, e, 1, &n);
  if (rc || n == 0) e->key.mv_data = NULL;
  return rc;
}

/* ---- the blocks one after the other, each with its notes --------------------------------------------------------- */

/* What the keys of a block all begin with is there once. The rests are all of one [size], or [ends] says of each where it ends. */
typedef struct { uint16_t rows, shared, size, unused; } keys_head;
typedef struct { uint32_t rows, shared, size; bytes begin, ends, rests; } keys_in;

/* Rows that lie one behind the other in the block, or one that is noted: from this one on, up to where the next run begins. [from] says which one of the block
   the first of them is, or as [noted_as] has it which of the notes. This is how a note is written, and how it is read. */
typedef struct { uint32_t row; int32_t from; } run;
static inline int32_t noted_as(int32_t n) { return -1 - n; }

typedef struct {
  MDB_txn *txn;
  MDB_dbi table;
  walk blocks, notes;
  record_key lo[2], hi[2]; /* where these ways lead */
  entry block, note;     /* the next ones, without a key at the end */
  uint32_t turn;         /* so many blocks were read, */
  uint64_t passed;       /* and so many notes */

  /* The one that is read now. The rows from [row] on are still to come. */
  MDB_val begins;
  int is_written;
  uint32_t rows, row;
  int has_keys;
  MDB_val packed;
  keys_in keys;

  /* Some of its rows as they are now, in runs if they are not simply all of them. These two arrays are whose the struct is. */
  run *runs;
  entry *said;
  uint32_t count, noted, n_runs;
  int whole; /* they are */
  int moved; /* a document has come or gone, and it is not only values that are others */
} blocks;

/* From the block with this key, or the first one, to before that one, or the end. Both are NULL then. */
int start_blocks(blocks *b, MDB_txn *txn, MDB_dbi table, const MDB_val *from, const MDB_val *to);

/* on to the next one, or MDB_NOTFOUND */
int next_block(blocks *b);

/* The next rows of this block, [most] at most. There are none if all that is left is gone. */
int next_rows(blocks *b, uint32_t most);
int is_through(const blocks *b); /* with this one, or not at the first one yet */

/* the key of the document that is this row, once they are read */
int need_keys(blocks *b);
MDB_val key_of_row(const blocks *b, uint32_t row, uint8_t room[LONGEST_ID]);
MDB_val key_in_run(const blocks *b, const run *r, uint32_t row, uint8_t room[LONGEST_ID]);

/* That of a row, if there are any. The one behind it is that of the next row, or has it as well. */
const run *run_of(const blocks *b, uint32_t row);
static inline uint32_t end_of_run(const blocks *b, const run *r) { return r + 1 < b->runs + b->n_runs ? r[1].row : b->count; }

static inline void add_run(blocks *b, int32_t from, uint32_t rows) {
  b->runs[b->n_runs++] = (run){ b->count, from };
  b->count += rows;
}

/* ---- the values ------------------------------------------------------------------------------------------------------ */

/* A field of them. */
typedef struct {
  uint32_t number;   /* that it has in the index */
  finder finder;
  uint32_t turn;     /* that of the block whose column was read last */
  MDB_val packed;    /* that column, or nothing */
  vector lying, now; /* as the block has it, and as it is */
  room at, other;
  slot *said;        /* by the notes, in their order; for as many as there can be of them at once, and nowhere before there are any */
} column;

/* So many of the rows, from this one on, and the notes that are among them. */
typedef struct { uint32_t row, rows, note, notes; } part;
static inline part all_of(const blocks *b) { return (part){ 0, b->count, 0, b->noted }; }

/* The vectors [now] of these fields, in the order of their numbers. They are good as long as the columns are, and no other part is read. */
int read_columns(const blocks *b, part p, column *const *columns, uint32_t n);

/* ---- a note ------------------------------------------------------------------------------------------------------------- */

/* The values of the fields, each so many slots behind the one before. False without memory. */
int put_note(buffer *to, const slot *values, size_t step, uint32_t fields);

/* what is kept of a value that a document has */
static inline slot kept(slot s) { return s.type == INSIDE || s.type == ODD || (!is_here(s.type) && s.size > LONG) ? (slot){ .type = ASK } : s; }

#endif
