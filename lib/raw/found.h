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

/* So many documents are looked up at once at first, and then four times as many each time, up to those that are best looked up [together]. But all of them have to be done in
   one go: that depends on how much work it was to ask as many others, and on the size of those that were found. */
enum { AT_FIRST = 8 };
static inline uint32_t so_many_after(uint32_t before, uint32_t together, size_t work, uint32_t asked, size_t size, uint32_t found) {
  size_t most = 4 * (size_t)before < together ? 4 * before : together;
  if (work * most > TOO_MUCH / 2 * (size_t)asked) most = TOO_MUCH / 2 * (size_t)asked / work;
  if (size * most > BYTES * (size_t)found) most = BYTES * (size_t)found / size;
  return most > 0 ? (uint32_t)most : 1;
}

/* And to find so many more of those that count, as many as it takes if they come as often as they did among those that were asked. But a few of these do not say much:
   so it is no more than they were, unless all that are looked up have to count. */
static inline uint32_t so_many_for(uint32_t missing, size_t asked, size_t counted) {
  const double n = (double)missing * (double)(asked + 1) / (double)(counted + 1);
  const uint32_t most = asked < missing ? missing : asked < MOST_TOGETHER ? (uint32_t)asked : MOST_TOGETHER;
  return n < most ? (uint32_t)n : most;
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
