/* The binding to LMDB. Every key and value is copied: nothing on the OCaml side points into the map. */

#include <errno.h>
#include <string.h>

#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

#include "lmdb.h"

#define Env_val(v) ((MDB_env *)Nativeint_val(v))
#define Txn_val(v) ((MDB_txn *)Nativeint_val(v))
#define Cursor_val(v) ((MDB_cursor *)Nativeint_val(v))
#define Dbi_val(v) ((MDB_dbi)Int_val(v))
#define Slice_val(v) { caml_string_length(v), (void *)String_val(v) }

static value handle(void *p) { return caml_copy_nativeint((intnat)p); }

static void check(int rc) {
  if (rc == MDB_SUCCESS) return;
  value args[2];
  args[0] = Val_int(rc);
  args[1] = caml_copy_string(mdb_strerror(rc));
  caml_raise_with_args(*caml_named_value("burrow_lmdb_error"), 2, args);
}

/* ---- the environment ---------------------------------------------------- */

static int open_env(MDB_env **out, value path, value flags, size_t map_size, value max_dbs, value max_readers) {
  MDB_env *env;
  int rc = mdb_env_create(&env);
  if (rc != MDB_SUCCESS) return rc;
  if ((rc = mdb_env_set_mapsize(env, map_size)) == MDB_SUCCESS
      && (rc = mdb_env_set_maxdbs(env, Int_val(max_dbs))) == MDB_SUCCESS
      && (rc = mdb_env_set_maxreaders(env, Int_val(max_readers))) == MDB_SUCCESS
      && (rc = mdb_env_open(env, String_val(path), Int_val(flags), 0600)) == MDB_SUCCESS) {
    /* the places of readers that were killed keep old pages from being used again */
    int dead;
    mdb_reader_check(env, &dead);
    *out = env;
    return MDB_SUCCESS;
  }
  mdb_env_close(env);
  return rc;
}

value burrow_env_open(value path, value flags, value map_size, value max_dbs, value max_readers) {
  CAMLparam5(path, flags, map_size, max_dbs, max_readers);
  MDB_env *env = NULL;
  size_t size = (size_t)Int64_val(map_size);
  int rc;
  while ((rc = open_env(&env, path, flags, size, max_dbs, max_readers)) == ENOMEM && size > ((size_t)1 << 30)) size /= 2;
  check(rc);
  CAMLreturn(handle(env));
}

value burrow_env_close(value env) {
  mdb_env_close(Env_val(env));
  return Val_unit;
}

value burrow_env_sync(value v) {
  MDB_env *env = Env_val(v);
  caml_enter_blocking_section();
  int rc = mdb_env_sync(env, 1);
  caml_leave_blocking_section();
  check(rc);
  return Val_unit;
}

value burrow_env_copy(value v, value path, value compact) {
  CAMLparam3(v, path, compact);
  MDB_env *env = Env_val(v);
  unsigned flags = Bool_val(compact) ? MDB_CP_COMPACT : 0;
  char *to = caml_stat_strdup(String_val(path));
  caml_enter_blocking_section();
  int rc = mdb_env_copy2(env, to, flags);
  caml_leave_blocking_section();
  caml_stat_free(to);
  check(rc);
  CAMLreturn(Val_unit);
}

value burrow_env_usage(value v) {
  CAMLparam1(v);
  CAMLlocal1(pair);
  MDB_envinfo info;
  MDB_stat stat;
  check(mdb_env_info(Env_val(v), &info));
  check(mdb_env_stat(Env_val(v), &stat));
  pair = caml_alloc_tuple(2);
  Store_field(pair, 0, caml_copy_int64((int64_t)(info.me_last_pgno + 1) * stat.ms_psize));
  Store_field(pair, 1, caml_copy_int64((int64_t)info.me_mapsize));
  CAMLreturn(pair);
}

/* ---- transactions --------------------------------------------------------- */

value burrow_txn_begin(value env, value read_only) {
  MDB_txn *txn;
  check(mdb_txn_begin(Env_val(env), NULL, Bool_val(read_only) ? MDB_RDONLY : 0, &txn));
  return handle(txn);
}

value burrow_txn_begin_child(value parent) {
  MDB_txn *p = Txn_val(parent), *txn;
  check(mdb_txn_begin(mdb_txn_env(p), p, 0, &txn));
  return handle(txn);
}

value burrow_txn_commit(value txn) {
  check(mdb_txn_commit(Txn_val(txn)));
  return Val_unit;
}

value burrow_txn_commit_blocking(value v) {
  MDB_txn *txn = Txn_val(v);
  caml_enter_blocking_section();
  int rc = mdb_txn_commit(txn);
  caml_leave_blocking_section();
  check(rc);
  return Val_unit;
}

value burrow_txn_abort(value txn) {
  mdb_txn_abort(Txn_val(txn));
  return Val_unit;
}

value burrow_txn_reset(value txn) {
  mdb_txn_reset(Txn_val(txn));
  return Val_unit;
}

value burrow_txn_renew(value txn) {
  check(mdb_txn_renew(Txn_val(txn)));
  return Val_unit;
}

value burrow_txn_id(value txn) { return Val_long((intnat)mdb_txn_id(Txn_val(txn))); }

/* ---- databases -------------------------------------------------------------- */

value burrow_dbi_open(value txn, value name, value create) {
  MDB_dbi dbi;
  int rc = mdb_dbi_open(Txn_val(txn), String_val(name), Bool_val(create) ? MDB_CREATE : 0, &dbi);
  if (rc == MDB_NOTFOUND) return Val_none;
  check(rc);
  return caml_alloc_some(Val_int(dbi));
}

value burrow_clear(value txn, value dbi) {
  check(mdb_drop(Txn_val(txn), Dbi_val(dbi), 0));
  return Val_unit;
}

value burrow_entries(value txn, value dbi) {
  MDB_stat stat;
  check(mdb_stat(Txn_val(txn), Dbi_val(dbi), &stat));
  return Val_long((intnat)stat.ms_entries);
}

value burrow_bytes(value txn, value dbi) {
  MDB_stat stat;
  check(mdb_stat(Txn_val(txn), Dbi_val(dbi), &stat));
  return Val_long((stat.ms_branch_pages + stat.ms_leaf_pages + stat.ms_overflow_pages) * stat.ms_psize);
}

value burrow_put(value txn, value dbi, value key, value data) {
  MDB_val k = Slice_val(key), d = Slice_val(data);
  check(mdb_put(Txn_val(txn), Dbi_val(dbi), &k, &d, 0));
  return Val_unit;
}

value burrow_add(value txn, value dbi, value key, value data) {
  MDB_val k = Slice_val(key), d = Slice_val(data);
  int rc = mdb_put(Txn_val(txn), Dbi_val(dbi), &k, &d, MDB_NOOVERWRITE);
  if (rc == MDB_KEYEXIST) return Val_false;
  check(rc);
  return Val_true;
}

value burrow_get(value txn, value dbi, value key) {
  MDB_val k = Slice_val(key), d;
  int rc = mdb_get(Txn_val(txn), Dbi_val(dbi), &k, &d);
  if (rc == MDB_NOTFOUND) return Val_none;
  check(rc);
  return caml_alloc_some(caml_alloc_initialized_string(d.mv_size, d.mv_data));
}

value burrow_del(value txn, value dbi, value key) {
  MDB_val k = Slice_val(key);
  int rc = mdb_del(Txn_val(txn), Dbi_val(dbi), &k, NULL);
  if (rc == MDB_NOTFOUND) return Val_false;
  check(rc);
  return Val_true;
}

/* ---- cursors ------------------------------------------------------------------ */

static int before(const MDB_val *a, const char *b, size_t b_size) {
  int c = memcmp(a->mv_data, b, a->mv_size < b_size ? a->mv_size : b_size);
  return c < 0 || (c == 0 && a->mv_size < b_size);
}

value burrow_count(value txn, value dbi, value lo, value hi, value most) {
  MDB_cursor *cursor;
  MDB_val k = Slice_val(lo), d;
  const char *end = Is_some(hi) ? String_val(Some_val(hi)) : NULL;
  size_t end_size = end ? caml_string_length(Some_val(hi)) : 0;
  intnat n = 0, limit = Long_val(most);
  check(mdb_cursor_open(Txn_val(txn), Dbi_val(dbi), &cursor));
  int rc = mdb_cursor_get(cursor, &k, &d, MDB_SET_RANGE);
  while (rc == MDB_SUCCESS && n < limit && (!end || before(&k, end, end_size))) {
    n++;
    rc = mdb_cursor_get(cursor, &k, &d, MDB_NEXT);
  }
  mdb_cursor_close(cursor);
  if (rc != MDB_NOTFOUND) check(rc);
  return Val_long(n);
}

value burrow_cursor_open(value txn, value dbi) {
  MDB_cursor *cursor;
  check(mdb_cursor_open(Txn_val(txn), Dbi_val(dbi), &cursor));
  return handle(cursor);
}

value burrow_cursor_close(value cursor) {
  mdb_cursor_close(Cursor_val(cursor));
  return Val_unit;
}

static value entry(int rc, const MDB_val *key, const MDB_val *data) {
  CAMLparam0();
  CAMLlocal3(k, d, pair);
  if (rc == MDB_NOTFOUND) CAMLreturn(Val_none);
  check(rc);
  k = caml_alloc_initialized_string(key->mv_size, key->mv_data);
  d = caml_alloc_initialized_string(data->mv_size, data->mv_data);
  pair = caml_alloc_small(2, 0);
  Field(pair, 0) = k;
  Field(pair, 1) = d;
  CAMLreturn(caml_alloc_some(pair));
}

value burrow_cursor_from(value cursor, value key) {
  MDB_val k = Slice_val(key), d;
  int rc = mdb_cursor_get(Cursor_val(cursor), &k, &d, MDB_SET_RANGE);
  return entry(rc, &k, &d);
}

value burrow_cursor_before(value cursor, value key) {
  MDB_cursor *c = Cursor_val(cursor);
  MDB_val k = { 0, NULL }, d;
  int rc = MDB_NOTFOUND;
  if (Is_some(key)) {
    k.mv_size = caml_string_length(Some_val(key));
    k.mv_data = (void *)String_val(Some_val(key));
    rc = mdb_cursor_get(c, &k, &d, MDB_SET_RANGE);
  }
  rc = mdb_cursor_get(c, &k, &d, rc == MDB_SUCCESS ? MDB_PREV : MDB_LAST);
  return entry(rc, &k, &d);
}

value burrow_cursor_next(value cursor) {
  MDB_val k, d;
  int rc = mdb_cursor_get(Cursor_val(cursor), &k, &d, MDB_NEXT);
  return entry(rc, &k, &d);
}

value burrow_cursor_prev(value cursor) {
  MDB_val k, d;
  int rc = mdb_cursor_get(Cursor_val(cursor), &k, &d, MDB_PREV);
  return entry(rc, &k, &d);
}
