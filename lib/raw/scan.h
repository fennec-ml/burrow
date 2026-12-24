/* What a scan has found, for those who take it from there. */

#ifndef BURROW_SCAN_H
#define BURROW_SCAN_H

#include "asked.h"
#include "found.h"

typedef struct scan scan;
scan *scan_of(value scan);
items *items_of(value scan);

/* The next documents to which it leads, [wanted] at most, and only those that are known to fit are [sure]: the others are to be asked. There can be none
   before the end. 0, MDB_NOTFOUND at the end, or what went wrong. */
int next_documents(scan *s, uint32_t wanted, const items **found);

/* What a document is to be sorted by, or only the first fields of that if it [is_whole] not, as the entries have it that lead there: whether the values in their
   keys are turned around, as far as they are needed, and for each field which of them it is, or the id if that is negative, and whether it has to be
   turned around there. The first [leads] fields rise from entry to entry for as long as so many values [before] them stay the same. The first [known] values are
   the same in all of them, and nobody needs them: the next one begins at [from]. */
enum { MOST_VALUES = 32 };
typedef struct {
  uint8_t values, fields, is_whole, leads, before, known;
  uint32_t from;
  uint8_t turned[MOST_VALUES];
  struct { int8_t at; uint8_t turn; } field[MOST_VALUES];
} sort_key;

/* Somebody who takes such an entry instead of its document, unless it says that it needs that. If it is BEHIND all that are wanted by the fields that lead, so are
   the next ones with the same values before them. A key that has [whole] bytes before the id may have lost its end. */
enum taken { NO_ROOM /* without memory */, TAKEN, BEHIND, NEEDED };
typedef struct taker taker;
struct taker {
  enum taken (*take)(taker *by, const entry *e, const sort_key *key, size_t whole);
  int has_enough;        /* for now, and those that are read already come still */
  uint32_t stride, left; /* after so many the scan looks whether it can go on farther away, and those that are left until then */
};

/* On for so many steps at most, or until so many are [wanted]: what it leads to and the taker has not got is among the items then, but for what does not pass the test. */
int next_entries(scan *s, value test, uint32_t wanted, size_t steps, taker *by);
void records_of(const scan *s, MDB_txn **txn, MDB_dbi *records);
const sort_key *sort_key_of(const scan *s); /* that of the entries which come next, or NULL */
int scan_is_over(const scan *s);

/* ---- in pieces, for several threads ----------------------------------------------------------------------

   Each thread has a scan of its own, which reads one piece of the whole after the other. Who puts together what they find in the order of the pieces has
   what one scan would have found alone. */

typedef struct { scan *of; walk way; MDB_val from; uint32_t range, leaves, entries; int is_open; } cuts;

/* One piece: the ranges at..end, or only what is between two keys, and the pages where it lies. */
typedef struct { const range *ranges; uint32_t at, end; range between; twig lies[2]; } slice;

/* All that the scan leads to is cut, from the beginning on. It has gone on once already, and that counts for nothing any more, but a piece is a quarter of it.
   So a piece takes about as long whatever the documents are. MDB_INCOMPATIBLE if there are less than WORTH_IT [pieces], or if it cannot be cut: when it needs
   what came before to say whether an entry counts, or the transaction writes. */
enum { WORTH_IT = 16 };
int begin_cuts(cuts *c, scan *of, size_t *pieces);

/* The next piece; MDB_NOTFOUND if there is none. One thread at a time cuts. */
int next_slice(cuts *c, slice *next);

/* One that has nothing to read yet, or NULL without memory. It gives so many documents at once. */
scan *scan_of_pieces(const scan *of, uint32_t at_once);
void begin_slice(scan *s, const slice *next); /* which stays where it is as long as it is read */
void forget_scan_of_pieces(scan *s, scan *of); /* what it has looked at counts for the whole */

#endif
