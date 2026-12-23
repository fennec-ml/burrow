/* What was found, where it lies in the map: for C an item, and for OCaml a Raw.t. */

#ifndef BURROW_FOUND_H
#define BURROW_FOUND_H

#include "filter.h"
#include "leaves.h"
#include "raw.h"

typedef struct { MDB_val key, document; int sure; } item;
typedef struct { uint32_t count, room; item items[]; } items;

/* No call takes long, for the other domains wait for this one whenever they collect. It comes back after so many steps, which are looks at
   entries or documents, and gives no more than so many things at once, or documents that have about so many BYTES. */
enum { STEPS = 4096, GIVEN = 256, A_STEP = 8 /* of the work of a filter */, BYTES = 1 << 20 };

/* So many documents are looked up at once after so many others: one if those were large or much work, for all have to be done in one go. */
static inline uint32_t so_many_after(uint32_t others, size_t work, size_t size) {
  return work > TOO_MUCH / 2 || size > BYTES / 2 ? 1 : 2 * others < TOGETHER ? 2 * others : TOGETHER;
}

static inline raw document(const item *i) { return (raw){ i->document.mv_data, (uint32_t)i->document.mv_size, DOCUMENT }; }

/* C goes through a document from its beginning for each path, and OCaml reads it once: that is better for a large one and many paths. */
static inline int is_too_large(const item *i, uint32_t paths) { return i->document.mv_size * paths > 1 << 25; }

/* what a Raw.t stands for */
static inline item item_of(value v) {
  return (item){ { Long_val(Field(v, 1)), (void *)Long_val(Field(v, 0)) }, { Long_val(Field(v, 3)), (void *)Long_val(Field(v, 2)) }, Bool_val(Field(v, 4)) };
}

/* a list of Raw.t */
value raw_list(const item *items, uint32_t n);

#endif
