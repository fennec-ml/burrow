/* What stands beside a key in an index: byte for byte as beside.ml has it, which says what the bytes mean. */

#ifndef BURROW_BESIDE_H
#define BURROW_BESIDE_H

#include "leaves.h"
#include "raw.h"

enum { LONG_ID = 63, MOVED = 64, SEVERAL = 128 };
enum { ONLY_THE_DOCUMENT = 3 };

/* Of an index with more fields nothing is said of their values, and of one with more than twenty not in which order they lie. */
enum { MOST_SAID = 30, MOST_IN_ORDER = 20 };
enum { LONGEST_ID = 500 };

/* ---- reading it ------------------------------------------------------------------------------------- */

/* What the document lies by, at the end of the key. It has no bytes if the file is damaged. */
static inline MDB_val id_of(const entry *e) {
  bytes b = e->data.mv_data;
  size_t size = e->data.mv_size > 0 ? *b & LONG_ID : 0;
  if (size == LONG_ID) size = e->data.mv_size > 2 ? (size_t)b[1] << 8 | b[2] : 0;
  if (size > e->key.mv_size) size = 0;
  return (MDB_val){ size, (uint8_t *)e->key.mv_data + e->key.mv_size - size };
}

/* what comes before that */
static inline MDB_val values_of(const entry *e) { return (MDB_val){ e->key.mv_size - id_of(e).mv_size, e->key.mv_data }; }

/* whether the document has other entries as well */
static inline int is_several(const entry *e) { return e->data.mv_size > 0 && *(bytes)e->data.mv_data & SEVERAL; }

/* ---- writing it -------------------------------------------------------------------------------------- */

typedef struct { uint8_t size, at[23]; } beside;

/* What a document lies by, as in beside.mli: so many bytes. And whether texts are by a collation, those of its values in the index and that of its _id. */
typedef struct { enum { NUMBERS, OWN, COLLATED, OF_ROWS } ids; int is_collated; } saying;

/* for a document with these values, as if it had one entry only */
void put_beside(beside *to, saying how, raw doc, size_t id, const raw *values, uint32_t n);

#endif
