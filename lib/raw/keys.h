/* The keys of rows, that is of what each has in the fields by which it is grouped: rows whose keys are the same belong together. And of all that a row has there
   one hash. */

#ifndef BURROW_KEYS_H
#define BURROW_KEYS_H

#include "alike.h"
#include "arena.h"
#include "buffer.h"
#include "unwritten.h"

/* PAUSE: it has taken long enough, and the same call goes on. ASKS: there are values whose keys only OCaml can write, and with these the same call goes on.
   TOO_LARGE: so are the keys of all these rows, and it is to be tried with less, if there is more than one. */
enum outcome { DONE, PAUSE, ASKS, TOO_LARGE, NO_MEMORY };

typedef struct {
  const int *by; /* the fields */
  uint32_t n_by;
  arena **all;   /* has what there is for each row */
  int is_one;    /* all rows have the same, which only the first one has here */
  uint32_t room; /* for so many rows, in the hashes and behind them in the keys, those of one field after the other */
  uint64_t *hashes;
  slot *slots;
  buffer written; /* those that lie nowhere else */
  unwritten unwritten;
} keys;

static inline slot *key_of(const keys *k, uint32_t field, uint32_t row) { return k->slots + (size_t)field * k->room + row; }

/* Makes those of these rows, of which there is one at least, and they are there until the next ones are made. [letters] are those of the collation, or 0. No value
   is INSIDE or ODD. */
enum outcome make_keys(keys *k, const batch *b, const uint64_t *rows, value letters);
void forget_made_keys(keys *k);

/* the first row that has a bit */
static inline uint32_t first_of(const uint64_t *rows, uint32_t n) { for_each_row(row, rows, n) return row; return 0; }

#endif
