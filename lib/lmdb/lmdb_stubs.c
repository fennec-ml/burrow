/* The binding to LMDB. Every key and value is copied; lib/raw is what reads them where they lie. */

#include <errno.h>
#include <string.h>

#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

#include "env.h"
#include "leaves.h"

#define Env_val(v) ((burrow_env *)Nativeint_val(v))
#define Txn_val(v) ((MDB_txn *)Nativeint_val(v))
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

value burrow_env_open(value path, value most, value max_dbs, value max_readers, value syncs) {
  CAMLparam5(path, most, max_dbs, max_readers, syncs);
  burrow_env *env;
  char *dir = caml_stat_strdup(String_val(path));
  const size_t size = (size_t)Long_val(most);
  caml_enter_blocking_section();
  int rc = burrow_open(dir, size, (unsigned)Int_val(max_dbs), (unsigned)Int_val(max_readers), Bool_val(syncs), &env);
  caml_leave_blocking_section();
  caml_stat_free(dir);
  check(rc);
  CAMLreturn(handle(env));
}

value burrow_env_close(value v) {
  burrow_env *env = Env_val(v);
  caml_enter_blocking_section();
  int rc = burrow_close(env);
  caml_leave_blocking_section();
  check(rc);
  return Val_unit;
}

value burrow_env_destroy(value v, value next) {
  burrow_env *env = Env_val(v);
  const uint64_t number = (uint64_t)Long_val(next);
  caml_enter_blocking_section();
  int rc = burrow_destroy(env, number);
  caml_leave_blocking_section();
  if (rc == EBUSY) return Val_false;
  check(rc);
  return Val_true;
}

value burrow_env_newest(value env) { return Val_long((intnat)burrow_newest(Env_val(env))); }

value burrow_env_wait(value v, value id) {
  burrow_env *env = Env_val(v);
  caml_enter_blocking_section();
  int rc = burrow_syncer_wait(env, (uint64_t)Long_val(id));
  caml_leave_blocking_section();
  check(rc);
  return Val_unit;
}

value burrow_env_copy(value v, value path, value compact) {
  CAMLparam3(v, path, compact);
  burrow_env *env = Env_val(v);
  char *to = caml_stat_strdup(String_val(path));
  caml_enter_blocking_section();
  int rc = burrow_copy(env, to, Bool_val(compact));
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
  check(mdb_env_info(Env_val(v)->lmdb, &info));
  check(mdb_env_stat(Env_val(v)->lmdb, &stat));
  pair = caml_alloc_tuple(2);
  Store_field(pair, 0, caml_copy_int64((int64_t)(info.me_last_pgno + 1) * stat.ms_psize));
  Store_field(pair, 1, caml_copy_int64((int64_t)Env_val(v)->most));
  CAMLreturn(pair);
}

value burrow_sync_names(value path) {
  CAMLparam1(path);
  char *dir = caml_stat_strdup(String_val(path));
  caml_enter_blocking_section();
  int rc = burrow_disk_sync_names(dir);
  caml_leave_blocking_section();
  caml_stat_free(dir);
  check(rc);
  CAMLreturn(Val_unit);
}

/* ---- between processes ------------------------------------------------------ */

value burrow_bell_queue(value env) {
  int queue;
  check(burrow_bell_open(Env_val(env), &queue));
  return Val_int(queue);
}

value burrow_bell_empty(value queue) { burrow_bell_heard(Int_val(queue)); return Val_unit; }
value burrow_bell_await(value env) { burrow_bell_wait(Env_val(env)); return Val_unit; }
value burrow_bell_sound(value env) { burrow_bell_ring(Env_val(env)); return Val_unit; }
value burrow_time_begin(value env) { return Val_long((intnat)burrow_time_give(Env_val(env))); }
value burrow_time_seen(value env, value time) { return Val_bool(burrow_time_settle(Env_val(env), (uint64_t)Long_val(time))); }

/* ---- transactions --------------------------------------------------------- */

value burrow_txn_read(value env) {
  MDB_txn *txn = NULL;
  check(burrow_begin_read(Env_val(env), &txn));
  return handle(txn);
}

value burrow_txn_renew(value env, value v) {
  MDB_txn *txn = Txn_val(v);
  check(burrow_begin_read(Env_val(env), &txn));
  return Val_unit;
}

value burrow_txn_reset(value txn) {
  mdb_txn_reset(Txn_val(txn));
  return Val_unit;
}

value burrow_txn_write(value env) {
  MDB_txn *txn;
  int rc = burrow_begin_write(Env_val(env), 0, &txn);
  if (rc == EBUSY) return Val_none;
  check(rc);
  return caml_alloc_some(handle(txn));
}

value burrow_txn_write_waiting(value v) {
  burrow_env *env = Env_val(v);
  MDB_txn *txn;
  caml_enter_blocking_section();
  int rc = burrow_begin_write(env, 1, &txn);
  caml_leave_blocking_section();
  check(rc);
  return handle(txn);
}

value burrow_txn_child(value parent) {
  MDB_txn *p = Txn_val(parent), *txn;
  check(mdb_txn_begin(mdb_txn_env(p), p, 0, &txn));
  return handle(txn);
}

value burrow_txn_commit(value v) {
  MDB_txn *txn = Txn_val(v);
  uint64_t id;
  caml_enter_blocking_section();
  int rc = burrow_commit(txn, &id);
  caml_leave_blocking_section();
  check(rc);
  return Val_long((intnat)id);
}

value burrow_txn_commit_child(value txn) {
  check(mdb_txn_commit(Txn_val(txn)));
  return Val_unit;
}

value burrow_txn_abort(value txn) {
  burrow_abort(Txn_val(txn));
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
  burrow_make_room(Txn_val(txn), k.mv_size + d.mv_size);
  check(mdb_put(Txn_val(txn), Dbi_val(dbi), &k, &d, 0));
  return Val_unit;
}

value burrow_add(value txn, value dbi, value key, value data) {
  MDB_val k = Slice_val(key), d = Slice_val(data);
  burrow_make_room(Txn_val(txn), k.mv_size + d.mv_size);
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

