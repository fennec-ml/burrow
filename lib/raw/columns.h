/* The documents that were packed into columns, see columns.mli. */

#ifndef BURROW_COLUMNS_H
#define BURROW_COLUMNS_H

#include "arena.h"
#include "bson.h"
#include "raw.h"

/* What they have in common, by this name: ABSENT if there is nothing. And a list of the names that are wanted, in an option. */
typedef struct { raw common; value name, only; } shape;

/* So many of them from this one on, each as a document. They are made in the arena, and [to] has room for them. False without memory. */
int unpack_documents(arena **all, raw columns, const shape *as, uint32_t from, uint32_t rows, raw *to);

#endif
