/* All documents of a collection as its index of columns has them: a source of batches that goes to a document only for what the index does not know. */

#ifndef BURROW_STORED_H
#define BURROW_STORED_H

#include "arena.h"
#include "batch.h"

/* An array of Path.t that nobody moves, of which the first ones decide which documents count, and the [numbers] that they have as fields of the index in
   [table], or -1. All of it is in this arena, which stays where it is. ENOMEM, or what went wrong, if not 0. */
int stored_of(source **to, MDB_txn *txn, MDB_dbi table, MDB_dbi documents, value paths, uint32_t deciding, const int *numbers, arena **all);

#endif
