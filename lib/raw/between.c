/* What has changed in a table, as Raw.t: the binding to lib/lmdb/between.c. */

#include "between.h"

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/fail.h>

#include "scan.h"

#define Between_val(v) ((between *)Nativeint_val(v))

static void check(int rc) {
  if (rc == MDB_SUCCESS) return;
  value args[2] = { Val_int(rc), Val_unit };
  args[1] = caml_copy_string(mdb_strerror(rc));
  caml_raise_with_args(*caml_named_value("burrow_lmdb_error"), 2, args);
}

value burrow_between_open(value was, value now, value table) {
  between *b;
  check(between_open((MDB_txn *)Nativeint_val(was), (MDB_txn *)Nativeint_val(now), (MDB_dbi)Int_val(table), &b));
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
