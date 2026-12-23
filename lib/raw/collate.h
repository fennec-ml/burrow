/* The sort keys of texts that are plain English to a collation: Plain.key of lib/collation, byte for byte. */

#ifndef BURROW_COLLATE_H
#define BURROW_COLLATE_H

#include "bson.h"
#include "bytes.h"

/* its table, from an option of a Collation.t, or 0 if there is none */
static inline value plain_of(value collation) { return Is_some(collation) ? Field(Some_val(collation), 2) : 0; }

/* the most that a key can take of a text with so many bytes */
static inline size_t key_room(size_t n) { return 4 * n + 8; }

/* its size, or -1 if only OCaml knows it */
ptrdiff_t collate(value plain, bytes p, size_t n, uint8_t *key);

/* Most texts differ from another one in their first letter. How much of the key that makes if it begins otherwise than [other], a key too:
   the two are in the same order then as the whole ones. If not, 0. */
size_t first_letter(value plain, bytes p, size_t n, value other, uint8_t *key);

#endif
