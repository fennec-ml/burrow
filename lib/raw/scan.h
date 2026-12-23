/* The documents that a plan leads to and a selector lets through, in batches. */

#ifndef BURROW_SCAN_H
#define BURROW_SCAN_H

#include "bson.h"
#include "lmdb.h"
#include "raw.h"

typedef struct { MDB_val key, document; int sure; } item;

typedef struct { MDB_val lo, hi; } range; /* no hi.mv_data: to the end */
typedef struct { MDB_cursor *cursor; MDB_val key, data; uint32_t prefix, at, end; } run; /* the ranges at..end one after the other */
typedef struct { MDB_dbi table; int entries, backwards; uint32_t at, end; } part; /* the runs at..end merged */
typedef struct { MDB_val *all; uint32_t room, count; } set;

typedef struct {
  MDB_txn *txn;
  MDB_cursor *documents; /* for the entries of an index */
  part *part, *parts_end;
  run *runs;
  range *ranges;
  uint32_t *next, live; /* a heap of the runs that have an entry */
  int once, ended;
  set seen;
  uint32_t count, room;
  item items[];
} scan;

#define Scan_val(v) ((scan *)Nativeint_val(v))

static inline raw document(const item *i) { return (raw){ i->document.mv_data, (uint32_t)i->document.mv_size, DOCUMENT }; }

#endif
