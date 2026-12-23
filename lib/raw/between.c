/* What has changed in a table, as Raw.t: the binding to lib/lmdb/between.c. */

#include "between.h"

#include <caml/alloc.h>

#include "scan.h"

#define Between_val(v) ((between *)Nativeint_val(v))

static MDB_txn *txn_of(value side) { return (MDB_txn *)Nativeint_val(Field(side, 0)); }
static MDB_dbi table_of(value side) { return Is_some(Field(side, 1)) ? (MDB_dbi)Int_val(Some_val(Field(side, 1))) : 0; }

value burrow_between_open(value was, value now) {
  between *b;
  check(between_open(txn_of(was), table_of(was), txn_of(now), table_of(now), &b));
  return b ? caml_alloc_some(caml_copy_nativeint((intnat)b)) : Val_none;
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

value burrow_between_close(value v) { between_close(Between_val(v)); return Val_unit; }
