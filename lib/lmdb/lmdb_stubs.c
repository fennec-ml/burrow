/* The binding to LMDB. Every key and value is copied; lib/raw is what reads them where they lie. */

#include <errno.h>
#include <string.h>
#include <sys/statvfs.h>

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

/* The file is not as LMDB leaves it. */
static int is_damage(int rc) {
  static const int all[] = { MDB_CORRUPTED, MDB_PAGE_NOTFOUND, MDB_CURSOR_FULL, MDB_PAGE_FULL, MDB_INCOMPATIBLE, MDB_PROBLEM, BURROW_GIVEN_UP };
  for (size_t k = 0; k < sizeof all / sizeof *all; k++) if (rc == all[k]) return 1;
  return 0;
}

void check(int rc) {
  if (rc == MDB_SUCCESS) return;
  if (rc == ENOMEM) caml_raise_out_of_memory();
  if (is_damage(rc)) caml_raise_constant(*caml_named_value("burrow_lmdb_damaged"));
  value args[2] = { Val_int(rc), Val_unit };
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

value burrow_env_newest(value env) {
  burrow_look(Env_val(env));
  return Val_long((intnat)burrow_newest(Env_val(env)));
}

value burrow_env_coming(value env) { return Val_bool(burrow_is_coming(Env_val(env))); }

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
  CAMLlocal1(usage);
  MDB_env *env = Env_val(v)->lmdb;
  MDB_envinfo info;
  MDB_stat stat;
  mdb_filehandle_t file;
  struct statvfs disk;
  check(mdb_env_info(env, &info));
  check(mdb_env_stat(env, &stat));
  check(mdb_env_get_fd(env, &file));
  if (fstatvfs(file, &disk) != 0) check(errno);
  usage = caml_alloc_tuple(4);
  Store_field(usage, 0, caml_copy_int64((int64_t)(info.me_last_pgno + 1) * stat.ms_psize));
  Store_field(usage, 1, caml_copy_int64((int64_t)Env_val(v)->most));
  Store_field(usage, 2, caml_copy_int64((int64_t)disk.f_blocks * disk.f_frsize));
  Store_field(usage, 3, caml_copy_int64((int64_t)disk.f_bavail * disk.f_frsize));
  CAMLreturn(usage);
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
  burrow_look(Env_val(env));
  check(burrow_begin_read(Env_val(env), &txn));
  return handle(txn);
}

value burrow_txn_renew(value env, value v) {
  MDB_txn *txn = Txn_val(v);
  burrow_look(Env_val(env));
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

value burrow_txn_draft(value env, value reader) {
  MDB_txn *txn;
  check(burrow_begin_draft(Env_val(env), Txn_val(reader), &txn));
  return handle(txn);
}

value burrow_txn_drafted(value txn) { return Val_long((intnat)burrow_drafted(Txn_val(txn))); }

value burrow_txn_prepare(value v, value of) {
  const int n = (int)Wosize_val(v);
  MDB_txn **txns = caml_stat_alloc((size_t)n * sizeof *txns);
  char *name = caml_stat_strdup(String_val(of));
  int apart;
  for (int k = 0; k < n; k++) txns[k] = Txn_val(Field(v, k));
  caml_enter_blocking_section();
  int rc = burrow_prepare(txns, n, name, &apart);
  caml_leave_blocking_section();
  caml_stat_free(name);
  caml_stat_free(txns);
  check(rc);
  return Val_bool(apart);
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
  check(burrow_commit_child(Txn_val(txn)));
  return Val_unit;
}

value burrow_txn_abort(value txn) {
  burrow_abort(Txn_val(txn));
  return Val_unit;
}

value burrow_txn_id(value txn) { return Val_long((intnat)mdb_txn_id(Txn_val(txn))); }

/* ---- databases -------------------------------------------------------------- */

value burrow_dbi_open(value v, value name, value create) {
  MDB_dbi dbi;
  const int rc = burrow_open_table(Txn_val(v), String_val(name), Bool_val(create), &dbi);
  if (rc == MDB_NOTFOUND) return Val_none;
  check(rc);
  return caml_alloc_some(Val_int(dbi));
}

value burrow_share(value txn) {
  burrow_share_tables(Txn_val(txn));
  return Val_unit;
}

value burrow_knows_all(value txn) { return Val_bool(burrow_knows_tables(Txn_val(txn))); }

value burrow_clear(value v, value dbi) {
  MDB_txn *txn = Txn_val(v);
  const MDB_dbi table = Dbi_val(dbi);
  caml_enter_blocking_section();
  const int rc = burrow_empty(txn, table);
  caml_leave_blocking_section();
  check(rc);
  return Val_unit;
}

value burrow_entries(value txn, value dbi) {
  MDB_stat stat;
  check(mdb_stat(Txn_val(txn), Dbi_val(dbi), &stat));
  return Val_long((intnat)stat.ms_entries);
}

value burrow_by_chance(value txn, value dbi, value chance) {
  CAMLparam0();
  CAMLlocal2(found, pair);
  MDB_val key;
  uint64_t among;
  const int rc = entry_by_chance(Txn_val(txn), Dbi_val(dbi), (uint64_t)Long_val(chance), &key, &among);
  if (rc == MDB_NOTFOUND) CAMLreturn(Val_none);
  check(rc);
  found = caml_alloc_initialized_string(key.mv_size, key.mv_data);
  pair = caml_alloc_small(2, 0);
  Field(pair, 0) = found;
  Field(pair, 1) = Val_long((intnat)among);
  CAMLreturn(caml_alloc_some(pair));
}

value burrow_bytes(value txn, value dbi) {
  MDB_stat stat;
  check(mdb_stat(Txn_val(txn), Dbi_val(dbi), &stat));
  return Val_long((stat.ms_branch_pages + stat.ms_leaf_pages + stat.ms_overflow_pages) * stat.ms_psize);
}

/* What was freed, and can be written to again once nobody reads it any more: LMDB keeps it in a table of its own, in lists
   that begin with their length. */
static int free_pages(MDB_txn *txn, size_t *pages) {
  MDB_cursor *cursor;
  MDB_val key, list;
  size_t length;
  int rc = mdb_cursor_open(txn, 0, &cursor);
  if (rc) return rc;
  while ((rc = mdb_cursor_get(cursor, &key, &list, MDB_NEXT)) == 0) {
    memcpy(&length, list.mv_data, sizeof length);
    if (length >= list.mv_size / sizeof length) { rc = MDB_CORRUPTED; break; }
    *pages += length;
  }
  mdb_cursor_close(cursor);
  return rc == MDB_NOTFOUND ? 0 : rc;
}

value burrow_free_bytes(value v) {
  MDB_txn *txn = Txn_val(v);
  MDB_stat stat;
  size_t pages = 0;
  caml_enter_blocking_section();
  int rc = free_pages(txn, &pages);
  caml_leave_blocking_section();
  check(rc);
  check(mdb_env_stat(mdb_txn_env(txn), &stat));
  return Val_long(pages * stat.ms_psize);
}

static int put(MDB_txn *txn, value dbi, value key, value data, unsigned flags) {
  MDB_val k = Slice_val(key), d = Slice_val(data);
  burrow_make_room(txn, k.mv_size + d.mv_size);
  return BURROW_WATCHED(txn, mdb_put(txn, Dbi_val(dbi), &k, &d, flags));
}

value burrow_put(value txn, value dbi, value key, value data) {
  check(put(Txn_val(txn), dbi, key, data, 0));
  return Val_unit;
}

value burrow_add(value txn, value dbi, value key, value data) {
  int rc = put(Txn_val(txn), dbi, key, data, MDB_NOOVERWRITE);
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

value burrow_del(value v, value dbi, value key) {
  MDB_txn *txn = Txn_val(v);
  MDB_val k = Slice_val(key);
  int rc = BURROW_WATCHED(txn, mdb_del(txn, Dbi_val(dbi), &k, NULL));
  if (rc == MDB_NOTFOUND) return Val_false;
  check(rc);
  return Val_true;
}

