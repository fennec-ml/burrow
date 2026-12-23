/* What a scan has found, for those who take it from there. */

#ifndef BURROW_SCAN_H
#define BURROW_SCAN_H

#include "leaves.h"
#include "raw.h"

typedef struct { MDB_val key, document; int sure; } item;
typedef struct { uint32_t count, room; item items[]; } batch;

batch *batch_of(value scan);

/* raises what LMDB says, unless it is MDB_SUCCESS */
void check(int rc);

/* a list of Raw.t, and what one of them stands for */
value raw_list(const item *items, uint32_t n);
item item_of(value raw);

static inline raw document(const item *i) { return (raw){ i->document.mv_data, (uint32_t)i->document.mv_size, DOCUMENT }; }

#endif
