/* What has changed in a table, as Raw.t: the binding to lib/lmdb/between.c. */

#include "between.h"

#include <caml/alloc.h>

#include "scan.h"

#define Between_val(v) ((between *)Bytes_val(v))

static MDB_txn *txn_of(value side) { return (MDB_txn *)Nativeint_val(Field(side, 0)); }
static MDB_dbi table_of(value side) { return Is_some(Field(side, 1)) ? (MDB_dbi)Int_val(Some_val(Field(side, 1))) : 0; }

value burrow_between_open(value was, value now) {
  MDB_txn *a = txn_of(was), *b = txn_of(now);
  const MDB_dbi its = table_of(was), table = table_of(now);
  const value v = caml_alloc_string(between_size);
  return between_open(a, its, b, table, Between_val(v)) ? caml_alloc_some(v) : Val_none;
}

/* two for each change, where one that is not there has the address 0 */
value burrow_between_next(value v) {
  enum { AT_ONCE = 64 };
  entry found[2 * AT_ONCE];
  item items[2 * AT_ONCE];
  uint32_t n;
  check(between_next(Between_val(v), found, AT_ONCE, &n));
  for (uint32_t i = 0; i < 2 * n; i++) items[i] = (item){ found[i].key, found[i].data, 1 };
  return raw_list(items, 2 * n);
}
