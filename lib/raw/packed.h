/* One field of many documents as it lies in the file: its values side by side, in the form of the vector that they become again, and with as few bytes as
   are still quick to read. */

#ifndef BURROW_PACKED_H
#define BURROW_PACKED_H

#include "batch.h"
#include "buffer.h"

/* One more type of what is no value: only the document can say it, for there is an array on the way, or the value has more than so many bytes. */
enum { ASK = ODD + 1, LONG = 1000 };

/* The room that a vector needs which does not lie in the file as it is. */
typedef struct { slot slots[ROWS]; uint64_t numbers[ROWS], ints[WORDS], others[WORDS]; uint8_t codes[ROWS]; } room;

/* What is needed while some are packed. */
typedef struct {
  const slot *different[256];
  uint32_t count; /* of these, one more if there are too many */
  uint16_t places[1024];
  uint8_t codes[ROWS];
  uint64_t numbers[ROWS], ints[WORDS], others[WORDS];
} bench;

/* So many rows, 1 at least, behind what is in the buffer. False without memory. */
int pack(buffer *to, const slot *slots, uint32_t rows, bench *b);

/* The other way. The vector is good as long as both the column and the room are. False if that is no column of so many rows. */
int unpack(vector *v, MDB_val packed, uint32_t rows, room *r);

/* there are no bytes behind the type of these */
static inline int is_said(int type) { return type == ABSENT || type == ASK; }

/* the same type, and the same bits */
static inline int is_equal(const slot *a, const slot *b) {
  if (a->type != b->type) return 0;
  return is_here(a->type) ? a->whole == b->whole : a->size == b->size && (a->size == 0 || memcmp(a->at, b->at, a->size) == 0);
}

#endif
