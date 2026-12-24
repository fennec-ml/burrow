/* What a scan has found, for those who take it from there. */

#ifndef BURROW_SCAN_H
#define BURROW_SCAN_H

#include "found.h"

typedef struct scan scan;
scan *scan_of(value scan);
items *items_of(value scan);

/* The next documents to which it leads, [wanted] at most, and only those that are known to fit are [sure]: the others are to be asked. There can be none
   before the end. 0, MDB_NOTFOUND at the end, or what went wrong. */
int next_documents(scan *s, uint32_t wanted, const items **found);

/* What a document is to be sorted by, or only the first fields of that if it [is_whole] not, as the entries have it that lead there: whether the values in their
   keys are turned around, as far as they are needed, and for each field which of them it is, or the id if that is negative, and whether it has to be
   turned around there. The first [known] values are the same in all of them, and nobody needs them: the next one begins at [from]. */
enum { MOST_VALUES = 32 };
typedef struct {
  uint8_t values, fields, is_whole, known;
  uint32_t from;
  uint8_t turned[MOST_VALUES];
  struct { int8_t at; uint8_t turn; } field[MOST_VALUES];
} sort_key;

/* Somebody who takes such an entry instead of its document, unless it says that it needs that. A key that has [whole] bytes before the id may have lost its end. */
enum taken { NO_ROOM /* without memory */, TAKEN, NEEDED };
typedef struct taker taker;
struct taker {
  enum taken (*take)(taker *by, const entry *e, const sort_key *key, size_t whole);
  int has_enough; /* for now, and those that are read already come still */
};

/* On for so many steps at most, or until so many are [wanted]: what it leads to and the taker has not got is among the items then, but for what does not pass the test. */
int next_entries(scan *s, value test, uint32_t wanted, size_t steps, taker *by);
void records_of(const scan *s, MDB_txn **txn, MDB_dbi *records);
const sort_key *sort_key_of(const scan *s); /* that of the entries which come next, or NULL */

#endif
