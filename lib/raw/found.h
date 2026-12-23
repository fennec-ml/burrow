/* What was found, where it lies in the map: for C an item, and for OCaml a Raw.t. */

#ifndef BURROW_FOUND_H
#define BURROW_FOUND_H

#include "leaves.h"
#include "raw.h"

typedef struct { MDB_val key, document; int sure; } item;
typedef struct { uint32_t count, room; item items[]; } batch;

/* No call takes long, for the other domains wait for this one whenever they collect. It comes back after so many steps, which are looks at
   entries or documents, and gives no more than so many things at once. */
enum { STEPS = 4096, GIVEN = 256 };

static inline raw document(const item *i) { return (raw){ i->document.mv_data, (uint32_t)i->document.mv_size, DOCUMENT }; }

/* what a Raw.t stands for */
static inline item item_of(value v) {
  return (item){ { Long_val(Field(v, 1)), (void *)Long_val(Field(v, 0)) }, { Long_val(Field(v, 3)), (void *)Long_val(Field(v, 2)) }, Bool_val(Field(v, 4)) };
}

/* a list of Raw.t */
value raw_list(const item *items, uint32_t n);

/* raises what LMDB says, unless it is MDB_SUCCESS */
void check(int rc);

#endif
