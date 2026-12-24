/* All documents of a collection as its index of columns has them: a source of batches that goes to a document only for what the index does not know. */

#ifndef BURROW_STORED_H
#define BURROW_STORED_H

#include "arena.h"
#include "batch.h"

typedef struct { MDB_txn *txn; MDB_dbi table, documents; } index_of_columns;

/* An array of Path.t that nobody moves, of which the first ones decide which documents count, and the [numbers] that they have as fields of the index, or -1.
   All of it is in this arena, which stays where it is, and [looked_up] counts the documents that it goes to. ENOMEM, or what went wrong, if not 0. */
int stored_of(source **to, index_of_columns index, value paths, uint32_t deciding, const int *numbers, uint64_t *looked_up, arena **all);

/* The documents of so many rows, as they were kept, or no more than their keys, which stay where these are. What it answers is the same. */
int stored_documents(source *of, const bytes *kept, uint32_t n, int only_keys, item *to);

#endif
