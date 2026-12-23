#include "found.h"

#include <caml/callback.h>
#include <caml/fail.h>

#include "hash.h"
#include "heap.h"

uint64_t burrow_seed;

value burrow_raw_seed(value seed) {
  burrow_seed = (uint64_t)Long_val(seed) * 0x9e3779b97f4a7c15ull;
  return Val_unit;
}

void check(int rc) {
  if (rc == MDB_SUCCESS) return;
  value args[2] = { Val_int(rc), Val_unit };
  args[1] = caml_copy_string(mdb_strerror(rc));
  caml_raise_with_args(*caml_named_value("burrow_lmdb_error"), 2, args);
}

/* ---- Raw.t: where key and document lie, and whether the selector is sure ------------------------------- */

enum { RAW = 6 };

static value raw_of(heap *h, const item *i) {
  value v = block(h, RAW - 1, 0);
  Field(v, 0) = Val_long((intnat)i->key.mv_data);
  Field(v, 1) = Val_long(i->key.mv_size);
  Field(v, 2) = Val_long((intnat)i->document.mv_data);
  Field(v, 3) = Val_long(i->document.mv_size);
  Field(v, 4) = Val_bool(i->sure);
  return v;
}

value raw_list(const item *items, uint32_t n) {
  CAMLparam0();
  CAMLlocal1(list);
  heap h;
  list = Val_emptylist;
  if (n) begin(&h, n * (RAW + 3));
  while (n-- > 0) {
    room(&h, RAW + 3, (n + 1) * (RAW + 3));
    list = block2(&h, 0, raw_of(&h, &items[n]), list);
  }
  CAMLreturn(list);
}

/* one record by its key */
value burrow_raw_find(value txn, value table, value key) {
  entry e = { .key = { string_size(key), (void *)String_val(key) } };
  finder f = { 0 };
  check(find_all(&f, (MDB_txn *)Nativeint_val(txn), Int_val(table), &e, 1));
  if (!e.data.mv_data) return Val_none;
  item found = { e.key, e.data, 1 };
  heap h;
  begin(&h, RAW + 2);
  return block1(&h, Tag_some, raw_of(&h, &found));
}

value burrow_raw_copy(value at, value size) { return caml_alloc_initialized_string(Long_val(size), (const char *)Long_val(at)); }
