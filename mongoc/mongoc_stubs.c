/* A pool of connections, and commands on them: BSON in, BSON out. All that commands can do is written in OCaml.

   What waits for the network lets the other OCaml threads run meanwhile, and touches no OCaml value then: what it needs is
   copied before. */

#include <mongoc/mongoc.h>
#include <string.h>

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/threads.h>

#define Pool_val(v) (*(mongoc_client_pool_t **)Data_custom_val(v))

/* One client with a session of its own, for a transaction or a cursor. */
typedef struct { mongoc_client_t *client; mongoc_client_session_t *session; } line;
#define Line_val(v) (*(line **)Data_custom_val(v))

/* Both are ended by hand. A pool that was forgotten stays, for its end can wait for the network, and the collector cannot. */
static struct custom_operations pool_ops = {"burrow.mongoc.pool", custom_finalize_default, custom_compare_default, custom_hash_default,
  custom_serialize_default, custom_deserialize_default, custom_compare_ext_default, custom_fixed_length_default};
static struct custom_operations line_ops = {"burrow.mongoc.line", custom_finalize_default, custom_compare_default, custom_hash_default,
  custom_serialize_default, custom_deserialize_default, custom_compare_ext_default, custom_fixed_length_default};

value burrow_mongoc_init(value unit) {
  /* what goes wrong is in the exception, and a library does not write to stderr */
  mongoc_log_set_handler(NULL, NULL);
  mongoc_init();
  return unit;
}

value burrow_mongoc_open(value address) {
  bson_error_t error;
  mongoc_uri_t *uri = mongoc_uri_new_with_error(String_val(address), &error);
  if (!uri) caml_invalid_argument(error.message);
  mongoc_client_pool_t *pool = mongoc_client_pool_new_with_error(uri, &error);
  mongoc_uri_destroy(uri);
  if (!pool) caml_invalid_argument(error.message);
  mongoc_client_pool_set_error_api(pool, MONGOC_ERROR_API_VERSION_2);
  value v = caml_alloc_custom(&pool_ops, sizeof pool, 0, 1);
  Pool_val(v) = pool;
  return v;
}

value burrow_mongoc_close(value pool) {
  mongoc_client_pool_t *p = Pool_val(pool);
  caml_enter_blocking_section();
  mongoc_client_pool_destroy(p);
  caml_leave_blocking_section();
  return Val_unit;
}

/* whose error it is, its number, its text, and the answer */
static value outcome(bool ok, const bson_error_t *error, const bson_t *reply) {
  CAMLparam0();
  CAMLlocal3(result, why, answer);
  why = caml_copy_string(ok ? "" : error->message);
  answer = caml_alloc_initialized_string(reply->len, (const char *)bson_get_data(reply));
  int whose = ok ? 0 : error->domain == MONGOC_ERROR_SERVER || error->domain == MONGOC_ERROR_WRITE_CONCERN ? 1 : 2;
  result = caml_alloc_small(4, 0);
  Field(result, 0) = Val_int(whose);
  Field(result, 1) = Val_int(ok ? 0 : error->code);
  Field(result, 2) = why;
  Field(result, 3) = answer;
  CAMLreturn(result);
}

enum { PLAIN, READ, WRITE };

static value command(mongoc_client_pool_t *pool, line *l, value kind, value db, value bson) {
  CAMLparam3(kind, db, bson);
  CAMLlocal1(result);
  char *name = caml_stat_strdup(String_val(db));
  mlsize_t length = caml_string_length(bson);
  uint8_t *data = caml_stat_alloc(length);
  memcpy(data, String_val(bson), length);
  int how = Int_val(kind);
  bson_error_t error = {0};
  bson_t reply, cmd, opts = BSON_INITIALIZER;
  bool ok = false;
  caml_enter_blocking_section();
  mongoc_client_t *client = l ? l->client : mongoc_client_pool_pop(pool);
  if (!bson_init_static(&cmd, data, length)) {
    bson_init(&reply);
    bson_set_error(&error, MONGOC_ERROR_BSON, 0, "malformed BSON");
  } else if (l && !mongoc_client_session_append(l->session, &opts, &error)) {
    bson_init(&reply);
  } else if (how == READ) {
    ok = mongoc_client_read_command_with_opts(client, name, &cmd, NULL, &opts, &reply, &error);
  } else if (how == WRITE) {
    ok = mongoc_client_write_command_with_opts(client, name, &cmd, &opts, &reply, &error);
  } else {
    ok = mongoc_client_command_with_opts(client, name, &cmd, NULL, &opts, &reply, &error);
  }
  if (!l) mongoc_client_pool_push(pool, client);
  caml_leave_blocking_section();
  bson_destroy(&opts);
  caml_stat_free(name);
  caml_stat_free(data);
  result = outcome(ok, &error, &reply);
  bson_destroy(&reply);
  CAMLreturn(result);
}

value burrow_mongoc_command(value pool, value kind, value db, value bson) { return command(Pool_val(pool), NULL, kind, db, bson); }
value burrow_mongoc_line_command(value l, value kind, value db, value bson) { return command(NULL, Line_val(l), kind, db, bson); }

value burrow_mongoc_line(value pool) {
  mongoc_client_pool_t *p = Pool_val(pool);
  bson_error_t error;
  caml_enter_blocking_section();
  mongoc_client_t *client = mongoc_client_pool_pop(p);
  mongoc_client_session_t *session = mongoc_client_start_session(client, NULL, &error);
  if (!session) mongoc_client_pool_push(p, client);
  caml_leave_blocking_section();
  if (!session) caml_failwith(error.message);
  value v = caml_alloc_custom(&line_ops, sizeof(line *), 0, 1);
  line *l = caml_stat_alloc(sizeof *l);
  l->client = client;
  l->session = session;
  Line_val(v) = l;
  return v;
}

value burrow_mongoc_hang_up(value pool, value v) {
  mongoc_client_pool_t *p = Pool_val(pool);
  line *l = Line_val(v);
  /* ends a transaction that is still open */
  caml_enter_blocking_section();
  mongoc_client_session_destroy(l->session);
  mongoc_client_pool_push(p, l->client);
  caml_leave_blocking_section();
  caml_stat_free(l);
  return Val_unit;
}

value burrow_mongoc_begin(value v) {
  bson_error_t error;
  if (!mongoc_client_session_start_transaction(Line_val(v)->session, NULL, &error)) caml_failwith(error.message);
  return Val_unit;
}

value burrow_mongoc_commit(value v) {
  line *l = Line_val(v);
  bson_error_t error = {0};
  bson_t reply;
  caml_enter_blocking_section();
  bool ok = mongoc_client_session_commit_transaction(l->session, &reply, &error);
  caml_leave_blocking_section();
  value result = outcome(ok, &error, &reply);
  bson_destroy(&reply);
  return result;
}

value burrow_mongoc_abort(value v) {
  line *l = Line_val(v);
  caml_enter_blocking_section();
  mongoc_client_session_abort_transaction(l->session, NULL);
  caml_leave_blocking_section();
  return Val_unit;
}
