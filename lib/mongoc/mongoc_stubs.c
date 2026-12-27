/* Connections to a MongoDB server, and commands on them: BSON in, BSON out. What commands there are is written in OCaml.

   libmongoc waits for the network in the thread that calls it. So every connection is a thread of its own that OCaml does not
   know: it never takes OCaml's lock, and OCaml never waits for it. A command becomes a job, the thread of a connection does it,
   and it comes back into the inbox of the domain that asked, whose descriptor is readable then. */

#include <mongoc/mongoc.h>
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <signal.h>
#include <stdatomic.h>
#include <string.h>
#include <unistd.h>
#ifdef MONGOC_ENABLE_SSL_OPENSSL
#include <openssl/crypto.h>
#include <openssl/x509.h>
#endif

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/threads.h>

/* What is ended by hand is an address with its lowest bit set, which the collector takes for a number. */
#define Address_val(kind, v) ((kind *)((v) & ~(value)1))
#define Val_address(p) ((value)(p) | 1)

typedef struct pool pool;
typedef struct connection connection;

static void leave(pool *);

/* ---- jobs --------------------------------------------------------------------------------------------------------- */

/* Of those that are done the newest is first in [done], and the oldest in [taken], which only OCaml looks at. */
typedef struct { _Atomic(struct job *) done; struct job *taken; int readable, bell; } inbox;

/* A transaction has a session of its own, and all that belongs to it goes through one connection. */
typedef struct { connection *on; mongoc_client_session_t *session; } transaction;

/* It is read where it was opened: through that connection, from that server, in that session. It belongs to OCaml, or to the job
   that reads from it. */
typedef struct { connection *on; transaction *within; uint32_t server; int64_t id; char ns[]; } cursor;

typedef enum { PLAIN, READ, PRIMARY, WRITE, ONCE, NEWS, COMMIT, ABORT, FORGET } task;

/* [unsure]: it was sent and no answer came that says so, so the server may have done it. */
typedef struct { bool ok, unsure; bson_error_t error; bson_t reply; cursor *open; } outcome;

typedef struct job {
  struct job *next;
  struct queue *in; /* where it waits for its turn */
  uint64_t turn;
  atomic_int users; /* OCaml, if it has not dropped it, and whoever has it here */
  pool *pool;       /* whose lock is needed for the next two, and for the outcome until it is done */
  bool done;
  inbox *home;      /* or NULL if nobody waits for the answer */
  intnat ticket;
  task task;
  connection *on;   /* that it needs */
  transaction *within;
  cursor *reads;
  uint32_t server;  /* that it needs, or 0 */
  outcome came;
  char *db;
  size_t length;
  uint8_t command[];
} job;

typedef struct queue { job *first, *last; } queue;

static bool is_end(const job *j) { return j->task == COMMIT || j->task == ABORT; }
static bool only_reads(const job *j) { return j->task == READ || j->task == PRIMARY || j->task == NEWS; }

static void put(queue *q, job *j) {
  j->next = NULL;
  j->in = q;
  if (q->last) q->last->next = j; else q->first = j;
  q->last = j;
}

static job *take(queue *q) {
  job *j = q->first;
  if (!j) return NULL;
  if (!(q->first = j->next)) q->last = NULL;
  j->in = NULL;
  return j;
}

/* From the one whose first came first. */
static job *take_either(queue *q, queue *r) { return take(!r->first || (q->first && q->first->turn < r->first->turn) ? q : r); }

static void withdraw(job *gone) {
  queue *q = gone->in, all = *q;
  *q = (queue){0};
  for (job *j; (j = take(&all));) if (j != gone) put(q, j);
}

static void release(job *j) {
  if (atomic_fetch_sub(&j->users, 1) > 1) return;
  leave(j->pool);
  bson_destroy(&j->came.reply);
  bson_free(j);
}

/* To who asked. */
static void hand_in(job *j) {
  if (!j->home) return release(j);
  job *newest = atomic_load(&j->home->done);
  int bell = j->home->bell;
  do j->next = newest; while (!atomic_compare_exchange_weak(&j->home->done, &newest, j));
  if (!newest) (void)!write(bell, "", 1);
}

/* ---- connections --------------------------------------------------------------------------------------------------- */

struct connection {
  pool *pool;
  pthread_cond_t wake;
  queue mail;   /* what has to go through this one */
  job *does;    /* at the moment */
  bool rests, lost;
  bool listens; /* to a change stream, and does nothing else */
  connection *next; /* of those that rest and are not needed by anybody */
  int transactions, cursors; /* that are open. For their sake others stay away while there is room */
  char host[BSON_HOST_NAME_MAX + 8]; /* of the server that it asked last */
  atomic_bool asks; /* and waits for */
  /* only its thread looks at the rest */
  mongoc_client_t *client;
  mongoc_client_session_t *session, *ended; /* the one of the transaction that just did */
  int64_t written, used, asked;
  int64_t due;  /* ms that an answer may take */
  uint32_t server;
  bool sure;    /* it asks again by itself */
  bool sent;    /* what it was to ask */
};

struct pool {
  atomic_int users; /* OCaml, each thread and each job */
  pthread_mutex_t lock;
  queue reads, others; /* that wait for any connection */
  uint64_t turns;
  connection *woken; /* is told so when the lock is free */
  connection **all, *resting, *reserve; /* which was lost once and is not in use */
  int count, size, most, threads;       /* size is without the lost ones */
  int listening; /* these are not among the most that there may be */
  bool closed;
  job *last_word; /* for who waits until all is done */
  /* the rest is the address */
  mongoc_client_pool_t *clients;
  mongoc_session_opt_t *session;
  mongoc_transaction_opt_t *transaction;
  mongoc_read_prefs_t *primary;
  bson_t concern;       /* of writes */
  bson_t reading;       /* that of reads which do not say another */
  bool acknowledged;
  atomic_bool numbered; /* the server knows a write by its number */
  bool repeats;         /* reads that a broken connection was in the way of */
  int64_t patience;     /* ms to look for a server */
  int32_t queue_time;   /* ms to wait for a connection, or 0. OCaml looks after that */
  int32_t answer;       /* ms to wait for an answer */
  int32_t connect, heartbeat;
};

static void leave(pool *p) {
  if (atomic_fetch_sub(&p->users, 1) > 1) return;
  for (int i = 0; i < p->count; i++) {
    pthread_cond_destroy(&p->all[i]->wake);
    bson_free(p->all[i]);
  }
  bson_free(p->all);
  pthread_mutex_destroy(&p->lock);
  bson_free(p);
}

static void lock(pool *p) { pthread_mutex_lock(&p->lock); }

/* The pool is there until the other one has been told. */
static void unlock(pool *p) {
  connection *c = p->woken;
  p->woken = NULL;
  if (c) atomic_fetch_add(&p->users, 1);
  pthread_mutex_unlock(&p->lock);
  if (!c) return;
  pthread_cond_signal(&c->wake);
  leave(p);
}

static void forget_address(pool *p) {
  mongoc_session_opts_destroy(p->session);
  mongoc_transaction_opts_destroy(p->transaction);
  mongoc_read_prefs_destroy(p->primary);
  bson_destroy(&p->concern);
  bson_destroy(&p->reading);
}

/* When the last thread is gone. This can wait for the network, but nobody waits for this. Not earlier does a session go back to
   libmongoc, which would give it to a transaction and does not know that our writes have used up its numbers. */
static void *end(void *own) {
  pool *p = own;
  for (int i = 0; i < p->count; i++) {
    mongoc_client_session_destroy(p->all[i]->session);
    mongoc_client_pool_push(p->clients, p->all[i]->client);
  }
  mongoc_client_pool_destroy(p->clients);
  forget_address(p);
  leave(p);
  return NULL;
}

/* A thread that is one more user of the pool. */
static bool start(pool *p, void *(*body)(void *), void *own) {
  pthread_t thread;
  pthread_attr_t attributes;
  pthread_attr_init(&attributes);
  pthread_attr_setdetachstate(&attributes, PTHREAD_CREATE_DETACHED);
  pthread_attr_setstacksize(&attributes, 512 * 1024);
  sigset_t all, before; /* signals are for OCaml */
  sigfillset(&all);
  pthread_sigmask(SIG_SETMASK, &all, &before);
  atomic_fetch_add(&p->users, 1);
  bool started = !pthread_create(&thread, &attributes, body, own);
  if (!started) atomic_fetch_sub(&p->users, 1);
  pthread_sigmask(SIG_SETMASK, &before, NULL);
  pthread_attr_destroy(&attributes);
  return started;
}

/* Everything from here on to [serve] needs the lock. */

static void *serve(void *);

static connection *new_connection(pool *p) {
  connection *c = bson_malloc0(sizeof *c);
  c->pool = p;
  pthread_cond_init(&c->wake, NULL);
  if (!start(p, serve, c)) {
    pthread_cond_destroy(&c->wake);
    bson_free(c);
    if (p->size) p->most = p->size;
    return NULL;
  }
  p->all = bson_realloc(p->all, (p->count + 1) * sizeof c);
  p->all[p->count++] = c;
  p->threads++;
  return c;
}

static connection *from(connection **list) {
  connection *c = *list;
  if (c) *list = c->next;
  return c;
}

/* If it heard of that at once it would have to wait for the lock. */
static void wake(connection *c) {
  pool *p = c->pool;
  if (!c->rests) return;
  c->rests = false;
  if (p->woken) pthread_cond_signal(&p->woken->wake);
  p->woken = c;
}

static bool is_full(const pool *p) { return p->size - p->listening >= p->most; }

/* One more, or NULL if there are as many as there may be, or as the system lets us have. */
static connection *grow(pool *p) {
  if (is_full(p)) return NULL;
  connection *c = from(&p->reserve);
  if (c) wake(c); else c = new_connection(p);
  if (!c) return NULL;
  c->lost = false;
  p->size++;
  return c;
}

/* One that has nothing else to do, for what waits for its answer most of the time. */
static connection *listener(pool *p) {
  connection *c = from(&p->resting);
  p->listening++;
  if (!c) c = grow(p);
  if (c) c->listens = true; else p->listening--;
  return c;
}

static void stop_listening(connection *c) {
  c->pool->listening -= c->listens;
  c->listens = false;
}

static job *new_job(pool *p, task task, inbox *home, intnat ticket, const char *db, const void *command, size_t length) {
  size_t name = strlen(db) + 1;
  job *j = bson_malloc(sizeof *j + length + name);
  *j = (job){ .pool = p, .task = task, .home = home, .ticket = ticket, .db = (char *)j->command + length, .length = length };
  atomic_init(&j->users, home ? 2 : 1);
  atomic_fetch_add(&p->users, 1);
  bson_init(&j->came.reply);
  memcpy(j->command, command, length);
  memcpy(j->db, db, name);
  return j;
}

static job *new_end(task task, transaction *t, inbox *home, intnat ticket) {
  job *j = new_job(t->on->pool, task, home, ticket, "", "", 0);
  j->on = t->on;
  j->within = t;
  return j;
}

/* An answer that is not the server's. A transaction can be begun again. */
static void refuse(job *j, const char *why, bool unsure) {
  j->came.unsure = unsure;
  bson_set_error(&j->came.error, MONGOC_ERROR_STREAM, MONGOC_ERROR_STREAM_SOCKET, "%s", why);
  if (j->within) BCON_APPEND(&j->came.reply, "errorLabels", "[", BCON_UTF8("TransientTransactionError"), "]");
  j->done = true;
  hand_in(j);
}

static const char silent[] = "the server does not answer any more";

/* What only reads never waits for the end of a transaction, as a write can that meets one. The connection of a transaction must not
   do that, for then its commit waits for the write, and so for itself. */
static bool suits(const connection *c, const job *j) { return !c->listens && (only_reads(j) || !c->transactions); }

/* Whether it is done again, if need be through another connection, instead of failing. */
static bool may_repeat(const job *j) { return only_reads(j) && !j->on && j->pool->repeats; }

/* To the connection that it needs, or to one that rests. Otherwise it waits for the first that is free, which may be a new one. */
static void post(pool *p, job *j) {
  connection *c = j->on;
  if (c && c->lost && j->home) { /* what nobody waits for is done when it comes back */
    if (j->task == COMMIT) put(&c->mail, new_end(ABORT, j->within, NULL, 0)), wake(c);
    j->came.open = j->reads;
    return refuse(j, silent, false);
  }
  if (!c && j->task == NEWS) c = listener(p);
  if (!c && !(c = from(&p->resting)) && !grow(p))
    /* there is no room to stay away from any */
    for (int i = 0; i < p->count && !c; i++) if (p->all[i]->rests && !p->all[i]->lost && suits(p->all[i], j)) c = p->all[i];
  if (!c && !p->size) return refuse(j, "the system has no thread for a connection", false);
  j->turn = p->turns++;
  put(c ? &c->mail : only_reads(j) ? &p->reads : &p->others, j);
  if (c) wake(c);
}

static job *new_kill(const cursor *k) {
  const char *collection = k->ns + strlen(k->ns) + 1;
  bson_t *kill = BCON_NEW("killCursors", BCON_UTF8(collection), "cursors", "[", BCON_INT64(k->id), "]");
  job *j = new_job(k->on->pool, FORGET, NULL, 0, k->ns, bson_get_data(kill), kill->len);
  bson_destroy(kill);
  j->server = k->server;
  return j;
}

/* Nobody reads on. With a transaction the server closes all its cursors, and it is not long till then. */
static void forget(cursor *k) {
  if (k->within) return bson_free(k);
  job *j = new_kill(k);
  j->on = k->on;
  j->reads = k;
  post(j->pool, j);
}

/* The server is at work on more of it, for nobody. It hears of that through another connection. */
static void interrupt(const cursor *k) {
  if (!k->within) post(k->on->pool, new_kill(k));
}

/* ---- commands: what the thread of a connection does ---------------------------------------------------------------- */

static _Thread_local connection *self;

static void note_question(const mongoc_apm_command_started_t *event) {
  connection *c = self;
  const char *host = mongoc_apm_command_started_get_host(event)->host_and_port;
  c->sent = true;
  c->asked = bson_get_monotonic_time();
  c->server = mongoc_apm_command_started_get_server_id(event);
  if (strcmp(c->host, host)) {
    lock(c->pool);
    bson_strncpy(c->host, host, sizeof c->host);
    unlock(c->pool);
  }
  atomic_store(&c->asks, !c->sure);
}

static void note_failure(const mongoc_apm_command_failed_t *event) {
  (void)event;
  atomic_store(&self->asks, false);
}

/* The server does not find in its log whether it has done this write already. It looks anew when it is asked again. */
static bool forgot(const bson_error_t *error) { return error->domain == MONGOC_ERROR_SERVER && error->code == 217; }

static bool passes(const bson_error_t *error) {
  static const uint32_t codes[] = { 6, 7, 89, 91, 134, 189, 262, 9001, 10107, 11600, 11602, 13435, 13436 };
  if (error->domain == MONGOC_ERROR_STREAM) return true;
  if (error->domain != MONGOC_ERROR_SERVER) return false;
  if (forgot(error)) return true;
  for (size_t i = 0; i < sizeof codes / sizeof *codes; i++) if (error->code == codes[i]) return true;
  return false;
}

/* libmongoc says that the login failed, and only its words say whether the server refused it or the connection broke. */
static void sort_out_login(bson_error_t *error) {
  if (error->domain != MONGOC_ERROR_CLIENT || error->code != MONGOC_ERROR_CLIENT_AUTHENTICATE) return;
  bool broke = !strncmp(error->message, "Failed to send", 14);
  error->domain = broke ? MONGOC_ERROR_STREAM : MONGOC_ERROR_SERVER;
  error->code = broke ? MONGOC_ERROR_STREAM_SOCKET : 18;
}

static bool ask(connection *c, const job *j, const bson_t *command, const bson_t *options, outcome *o) {
  bson_destroy(&o->reply);
  c->sent = false;
  o->ok = only_reads(j) && !j->on
    ? mongoc_client_read_command_with_opts(c->client, j->db, command, j->task == PRIMARY ? c->pool->primary : NULL, options, &o->reply, &o->error)
    : mongoc_client_command_with_opts(c->client, j->db, command, NULL, options, &o->reply, &o->error);
  if (o->ok) return true;
  if (o->error.domain == MONGOC_ERROR_STREAM) o->unsure |= c->sent;
  o->unsure |= forgot(&o->error);
  sort_out_login(&o->error);
  return false;
}

/* An answer that is due in so many ms does not come any more when they and the time for a new connection are over. For any other
   one waits as long as the server answers its monitor, unless that is [sure] to be asked for again. */
static void expect(connection *c, int64_t due, bool sure) {
  int64_t most = due + c->pool->connect;
  c->sure = sure;
  c->due = most < c->pool->answer ? most : c->pool->answer;
  mongoc_client_set_sockettimeoutms(c->client, (int32_t)c->due);
}

static void expect_nothing(connection *c) { expect(c, INT32_MAX, false); }

/* The answer took too long, but the monitor hears from the server: it is at work on it. */
static bool is_slow(const connection *c) {
  if (c->due == c->pool->answer || bson_get_monotonic_time() < c->asked + c->due * 900) return false;
  mongoc_server_description_t *server = mongoc_client_get_server_description(c->client, c->server);
  bool slow = server && mongoc_server_description_last_update_time(server) > c->asked && strcmp(mongoc_server_description_type(server), "Unknown");
  mongoc_server_description_destroy(server);
  return slow;
}

/* Asks until it has the answer: for reads, and for writes that the server does once however often it hears of them. */
static void insist(connection *c, const job *j, const bson_t *command, const bson_t *options, outcome *o) {
  int64_t since = bson_get_monotonic_time();
  while (!ask(c, j, command, options, o) ? passes(&o->error) : mongoc_error_has_label(&o->reply, "RetryableWriteError")) {
    if (is_slow(c)) since = bson_get_monotonic_time();
    if (bson_get_monotonic_time() > since + c->pool->patience * 1000) return;
    usleep(10000);
  }
}

/* The session of what is in no transaction. */
static bool has_session(connection *c, bson_error_t *error) {
  if (c->session) return true;
  c->session = mongoc_client_start_session(c->client, c->pool->session, error);
  /* it may have had transactions, which libmongoc counts from 1 */
  c->written = (int64_t)1 << 32;
  return c->session || error->code == MONGOC_ERROR_CLIENT_SESSION_FAILURE; /* a server that has none */
}

static bool has_transaction(connection *c, transaction *t, bson_error_t *error) {
  if (t->session) return true;
  t->session = mongoc_client_start_session(c->client, c->pool->session, error);
  return t->session && mongoc_client_session_start_transaction(t->session, c->pool->transaction, error);
}

/* One that met a broken connection is not used again. The server may still be at work for it, and would keep its cursors for half an
   hour and its transaction for a minute, with locks that others wait for: so it is told to end all that. */
static void end_session(connection *c, mongoc_client_session_t **own) {
  if (*own && mongoc_client_session_get_dirty(*own)) {
    bson_t *kill = BCON_NEW("killSessions", "[", BCON_DOCUMENT(mongoc_client_session_get_lsid(*own)), "]");
    expect(c, 0, false);
    mongoc_client_command_with_opts(c->client, "admin", kill, NULL, NULL, NULL, NULL);
    bson_destroy(kill);
  }
  mongoc_client_session_destroy(*own);
  *own = NULL;
}

/* A connection that rested may be dead without knowing it. What can not be asked twice must not be the first to notice. */
static void greet(connection *c) {
  bson_t *ping = BCON_NEW("ping", BCON_INT32(1));
  expect(c, 0, false);
  mongoc_client_command_with_opts(c->client, "admin", ping, NULL, NULL, NULL, NULL);
  bson_destroy(ping);
}

static void run_command(connection *c, const job *j, outcome *o) {
  pool *p = c->pool;
  bson_t command, options = BSON_INITIALIZER;
  bool writes = !j->within && (j->task == WRITE || j->task == ONCE);
  if (!bson_init_static(&command, j->command, j->length)) {
    bson_set_error(&o->error, MONGOC_ERROR_BSON, 0, "malformed BSON");
    return;
  }
  if (!(j->within ? has_transaction(c, j->within, &o->error) : has_session(c, &o->error))) return;
  mongoc_client_session_t *session = j->within ? j->within->session : c->session;
  if (writes && !p->acknowledged) session = NULL;
  if (session) mongoc_client_session_append(session, &options, NULL);
  if (j->server) BSON_APPEND_INT64(&options, "serverId", j->server);
  if (writes) bson_concat(&options, &p->concern);
  if (j->task == READ && !j->within && !bson_has_field(&command, "readConcern")) bson_concat(&options, &p->reading);
  bool numbered = writes && j->task == ONCE && session && atomic_load(&p->numbered);
  bool again = numbered || may_repeat(j);
  bson_iter_t limit;
  if (!again && !j->on && c->used + 1000000 < bson_get_monotonic_time()) greet(c);
  if (numbered) {
    BSON_APPEND_INT64(&options, "txnNumber", ++c->written);
    expect(c, p->heartbeat + j->length / 1024, true);
  } else if (bson_iter_init_find(&limit, &command, "maxTimeMS") && bson_iter_as_int64(&limit) > 0)
    expect(c, bson_iter_as_int64(&limit), false);
  else expect_nothing(c);
  if (again) insist(c, j, &command, &options, o); else ask(c, j, &command, &options, o);
  c->sure = false;
  bson_destroy(&options);
  if (numbered && !o->ok && o->error.code == 20 && !strncmp(o->error.message, "Transaction numbers", 19)) {
    atomic_store(&p->numbered, false); /* a server alone has none, and has done nothing */
    run_command(c, j, o);
  }
}

static void commit(connection *c, transaction *t, outcome *o) {
  int64_t since = bson_get_monotonic_time();
  o->ok = !t->session;
  expect(c, c->pool->heartbeat, true);
  while (!o->ok) {
    bson_destroy(&o->reply);
    o->ok = mongoc_client_session_commit_transaction(t->session, &o->reply, &o->error);
    /* it is done once, however often it comes */
    o->unsure = mongoc_error_has_label(&o->reply, "UnknownTransactionCommitResult");
    if (is_slow(c)) since = bson_get_monotonic_time();
    if (!o->unsure || bson_get_monotonic_time() > since + 60 * 1000000) break;
  }
  c->sure = false;
}

static void work(connection *c, const job *j, outcome *o) {
  transaction *t = j->within;
  if (j->task == COMMIT) commit(c, t, o);
  if (!is_end(j)) return run_command(c, j, o);
  expect(c, 0, false);
  if (t->session && mongoc_client_session_in_transaction(t->session)) mongoc_client_session_abort_transaction(t->session, NULL);
  c->ended = t->session;
  bson_free(t);
}

/* With the lock: the cursor that is open after a job. It may be, if the answer to a question for more did not arrive. */
static cursor *open_after(connection *c, const job *j, const outcome *o) {
  int64_t id = 0;
  const char *ns = NULL;
  bson_iter_t all, i;
  if (o->ok && bson_iter_init_find(&all, &o->reply, "cursor") && BSON_ITER_HOLDS_DOCUMENT(&all) && bson_iter_recurse(&all, &i))
    while (bson_iter_next(&i)) {
      if (!strcmp(bson_iter_key(&i), "id")) id = bson_iter_as_int64(&i);
      if (!strcmp(bson_iter_key(&i), "ns")) ns = bson_iter_utf8(&i, NULL);
    }
  cursor *k = j->reads;
  if (k && j->task != FORGET && (id || (!o->ok && o->error.domain != MONGOC_ERROR_SERVER))) return k;
  bson_free(k);
  const char *dot = id && ns && !k ? strchr(ns, '.') : NULL;
  if (!dot) return NULL;
  k = bson_malloc(sizeof *k + strlen(ns) + 1);
  *k = (cursor){ .on = c, .within = j->within, .server = c->server, .id = id };
  strcpy(k->ns, ns);
  k->ns[dot - ns] = 0; /* and the collection comes after it */
  return k;
}

/* ---- threads: with the lock, except while they work ---------------------------------------------------------------- */

static job *next_job(connection *c) {
  pool *p = c->pool;
  for (;;) {
    bool pledged = c->transactions || c->cursors;
    job *j = take(&c->mail);
    if (!j && !pledged) stop_listening(c);
    if (!j && !c->lost && !c->listens && (!pledged || is_full(p))) j = c->transactions ? take(&p->reads) : take_either(&p->reads, &p->others);
    if (j || (p->closed && !c->transactions)) return j;
    if (!pledged) {
      connection **list = c->lost ? &p->reserve : &p->resting;
      c->next = *list;
      *list = c;
    }
    c->rests = true;
    while (c->rests) pthread_cond_wait(&c->wake, &p->lock);
  }
}

static void *serve(void *own) {
  connection *c = self = own;
  pool *p = c->pool;
  c->client = mongoc_client_pool_pop(p->clients);
  lock(p);
  for (job *j; (j = next_job(c));) {
    outcome o = {0};
    bson_init(&o.reply);
    c->does = j;
    atomic_store(&c->asks, false);
    unlock(p);
    work(c, j, &o);
    c->used = bson_get_monotonic_time();
    lock(p);
    c->transactions -= is_end(j);
    o.open = open_after(c, j, &o);
    if (!j->within) c->cursors += !!o.open - !!j->reads;
    bool given_up = c->does != j, awaited = !given_up && j->home;
    c->does = NULL;
    if (o.open && !awaited) forget(o.open);
    if (given_up) bson_destroy(&o.reply);
    else {
      j->came.ok = o.ok;
      j->came.unsure = o.unsure;
      j->came.error = o.error;
      j->came.open = o.open;
      bson_steal(&j->came.reply, &o.reply);
      j->done = true;
    }
    unlock(p);
    if (awaited) hand_in(j); else release(j);
    end_session(c, &c->ended);
    /* cursors that are still open are read on in it */
    if (c->session && mongoc_client_session_get_dirty(c->session) && !c->cursors && o.error.domain != MONGOC_ERROR_SERVER_SELECTION)
      end_session(c, &c->session);
    lock(p);
  }
  if (!c->lost) p->size--;
  job *word = p->closed && !p->size ? p->last_word : NULL;
  if (word) word->done = true, p->last_word = NULL;
  bool last = !--p->threads;
  unlock(p);
  if (word) hand_in(word);
  if (last) end(p); else leave(p);
  return NULL;
}

/* A server that does not even answer its monitor: nobody has to wait any more for what this connection asked it, except its
   thread, which can not be called back. What is only read is read through another one. */
static void give_up(connection *c) {
  pool *p = c->pool;
  job *j = c->does;
  queue mail = c->mail;
  c->lost = true;
  c->does = NULL;
  c->mail = (queue){0};
  p->size--;
  stop_listening(c);
  if (j->home) {
    atomic_fetch_add(&j->users, 1);
    if (may_repeat(j)) post(p, j); else refuse(j, silent, true);
  }
  while ((j = take(&mail))) post(p, j);
  if (p->reads.first || p->others.first) grow(p);
}

static void note_silence(const mongoc_apm_server_heartbeat_failed_t *event) {
  pool *p = mongoc_apm_server_heartbeat_failed_get_context(event);
  int64_t least = p->connect + (mongoc_apm_server_heartbeat_failed_get_awaited(event) ? p->heartbeat : 0);
  if (mongoc_apm_server_heartbeat_failed_get_duration(event) < least * 900) return; /* it did answer: that it is not there */
  const char *host = mongoc_apm_server_heartbeat_failed_get_host(event)->host_and_port;
  lock(p);
  for (int i = p->count; i-- > 0;) {
    connection *c = p->all[i];
    if (c->does && atomic_load(&c->asks) && !strcmp(c->host, host)) give_up(c);
  }
  unlock(p);
}

/* ---- for OCaml ---------------------------------------------------------------------------------------------------- */

#define Pool_val(v) (*(pool **)Data_custom_val(v))

static void forget_pool(value v) { leave(Pool_val(v)); }

static struct custom_operations pool_ops = {"burrow.mongoc.pool", forget_pool, custom_compare_default, custom_hash_default,
  custom_serialize_default, custom_deserialize_default, custom_compare_ext_default, custom_fixed_length_default};

value burrow_mongoc_init(value unit) {
#ifdef OPENSSL_INIT_NO_ATEXIT
  /* When a program ends it does not wait for our threads, and OpenSSL would take away what they are using. */
  OPENSSL_init_crypto(OPENSSL_INIT_NO_ATEXIT, NULL);
#endif
  /* what goes wrong is in the exception, and a library does not write to stderr */
  mongoc_log_set_handler(NULL, NULL);
  mongoc_init();
  mongoc_handshake_data_append("burrow", NULL, NULL);
  return unit;
}

/* What libmongoc would tell of only after it has looked for a server for 30 seconds, and hardly then. */
static bool mistaken(const mongoc_uri_t *address, bson_error_t *error) {
  static const char *const files[] = { MONGOC_URI_TLSCAFILE, MONGOC_URI_TLSCERTIFICATEKEYFILE };
  const char *login = mongoc_uri_get_auth_mechanism(address);
  bool wrong = login && !strcmp(login, "GSSAPI");
  if (wrong) bson_set_error(error, 0, 0, "GSSAPI: this driver cannot log in with Kerberos");
  for (int i = 0; i < 2 && !wrong; i++) {
    const char *file = mongoc_uri_get_option_as_utf8(address, files[i], NULL);
    wrong = file && access(file, R_OK);
    if (wrong) bson_set_error(error, 0, 0, "%s: %s: %s", files[i], file, strerror(errno));
  }
  return wrong;
}

static void read_address(pool *p, const mongoc_uri_t *address) {
  int32_t most = mongoc_uri_get_option_as_int32(address, MONGOC_URI_MAXPOOLSIZE, 100);
  int32_t answer = mongoc_uri_get_option_as_int32(address, MONGOC_URI_SOCKETTIMEOUTMS, 0);
  const mongoc_write_concern_t *concern = mongoc_uri_get_write_concern(address);
  p->most = most > 0 ? most : INT_MAX;
  p->answer = answer > 0 ? answer : INT32_MAX;
  p->patience = mongoc_uri_get_option_as_int32(address, MONGOC_URI_SERVERSELECTIONTIMEOUTMS, 30000);
  p->connect = mongoc_uri_get_option_as_int32(address, MONGOC_URI_CONNECTTIMEOUTMS, 10000);
  p->heartbeat = mongoc_uri_get_option_as_int32(address, MONGOC_URI_HEARTBEATFREQUENCYMS, 10000);
  p->queue_time = mongoc_uri_get_option_as_int32(address, MONGOC_URI_WAITQUEUETIMEOUTMS, 0);
  p->acknowledged = mongoc_write_concern_is_acknowledged(concern);
  atomic_init(&p->numbered, mongoc_uri_get_option_as_bool(address, MONGOC_URI_RETRYWRITES, true));
  p->repeats = mongoc_uri_get_option_as_bool(address, MONGOC_URI_RETRYREADS, true);
  mongoc_write_concern_append((mongoc_write_concern_t *)concern, &p->concern);
  mongoc_read_concern_append((mongoc_read_concern_t *)mongoc_uri_get_read_concern(address), &p->reading);
  p->primary = mongoc_read_prefs_new(MONGOC_READ_PRIMARY);
  /* a transaction reads where it writes, wherever the address sends other reads */
  p->transaction = mongoc_transaction_opts_new();
  mongoc_transaction_opts_set_read_prefs(p->transaction, p->primary);
  mongoc_transaction_opts_set_read_concern(p->transaction, mongoc_uri_get_read_concern(address));
  p->session = mongoc_session_opts_new();
  mongoc_session_opts_set_causal_consistency(p->session, false);
}

/* OpenSSL looks for the authorities where it was built to look. A program that has OpenSSL inside may run on another system, which has them elsewhere. */
static const char *authorities(void) {
#ifdef MONGOC_ENABLE_SSL_OPENSSL
  static const char *const files[] = { "/etc/ssl/certs/ca-certificates.crt", "/etc/pki/tls/certs/ca-bundle.crt", "/etc/ssl/ca-bundle.pem", "/etc/ssl/cert.pem" };
  bool said = getenv(X509_get_default_cert_file_env()) || getenv(X509_get_default_cert_dir_env());
  if (said || !access(X509_get_default_cert_file(), R_OK) || !access(X509_get_default_cert_dir(), R_OK)) return NULL;
  for (size_t i = 0; i < sizeof files / sizeof *files; i++) if (!access(files[i], R_OK)) return files[i];
#endif
  return NULL;
}

/* What libmongoc has to do differently, because it is done here. */
static void change_address(const pool *p, mongoc_uri_t *address) {
  mongoc_read_concern_t *none = mongoc_read_concern_new();
  mongoc_uri_set_read_concern(address, none);
  mongoc_read_concern_destroy(none);
  mongoc_uri_set_option_as_int32(address, MONGOC_URI_SOCKETTIMEOUTMS, p->answer);
  /* A connection that broke says nothing of the server. libmongoc looks after it at once, unless the monitor waits for news from it:
     then that takes a second. News would tell of another primary half a second earlier, which is rarer. */
  if (!strcmp(mongoc_uri_get_server_monitoring_mode(address), "auto")) mongoc_uri_set_server_monitoring_mode(address, "poll");
  bool names_them = mongoc_uri_get_option_as_utf8(address, MONGOC_URI_TLSCAFILE, NULL);
  const char *known = mongoc_uri_get_tls(address) && !names_them ? authorities() : NULL;
  if (known) mongoc_uri_set_option_as_utf8(address, MONGOC_URI_TLSCAFILE, known);
}

/* An address with +srv is looked up, which waits for the network. */
value burrow_mongoc_open(value address) {
  bson_error_t error;
  mongoc_uri_t *uri = mongoc_uri_new_with_error(String_val(address), &error);
  if (uri && mistaken(uri, &error)) mongoc_uri_destroy(uri), uri = NULL;
  if (!uri) caml_invalid_argument(error.message);
  pool *p = bson_malloc0(sizeof *p);
  atomic_init(&p->users, 1);
  pthread_mutex_init(&p->lock, NULL);
  bson_init(&p->concern);
  bson_init(&p->reading);
  read_address(p, uri);
  change_address(p, uri);
  caml_enter_blocking_section();
  p->clients = mongoc_client_pool_new_with_error(uri, &error);
  caml_leave_blocking_section();
  mongoc_uri_destroy(uri);
  if (!p->clients) {
    forget_address(p);
    leave(p);
    if (error.domain == MONGOC_ERROR_STREAM) caml_failwith(error.message);
    caml_invalid_argument(error.message);
  }
  mongoc_client_pool_set_error_api(p->clients, MONGOC_ERROR_API_VERSION_2);
  mongoc_client_pool_max_size(p->clients, INT_MAX); /* they are counted here */
  mongoc_apm_callbacks_t *notes = mongoc_apm_callbacks_new();
  mongoc_apm_set_command_started_cb(notes, note_question);
  mongoc_apm_set_command_failed_cb(notes, note_failure);
  mongoc_apm_set_server_heartbeat_failed_cb(notes, note_silence);
  mongoc_client_pool_set_apm_callbacks(p->clients, notes, p);
  mongoc_apm_callbacks_destroy(notes);
  value v = caml_alloc_custom(&pool_ops, sizeof p, 0, 1);
  Pool_val(v) = p;
  return v;
}

/* Done when all jobs are, but the sockets may not be closed yet. To be called once. */
value burrow_mongoc_close(value v, value home, value ticket) {
  pool *p = Pool_val(v);
  job *word = new_job(p, PLAIN, Address_val(inbox, home), Long_val(ticket), "", "", 0);
  lock(p);
  p->closed = true;
  p->resting = p->reserve = NULL;
  for (int i = 0; i < p->count; i++) {
    connection *c = p->all[i];
    if (c->does && !c->does->home && (c->does->reads || only_reads(c->does))) give_up(c); /* and do not wait for it */
    wake(c);
  }
  bool done = !p->size, gone = !p->threads;
  if (!done) p->last_word = word;
  unlock(p);
  if (done) hand_in(word);
  if (gone) start(p, end, p);
  return Val_address(word);
}

/* When the pool is closed only transactions can go on. */
static value submit(job *j) {
  pool *p = j->pool;
  lock(p);
  bool closed = p->closed && !j->within;
  if (!closed) post(p, j);
  unlock(p);
  if (!closed) return Val_address(j);
  bson_free(j->reads);
  release(j);
  release(j);
  caml_failwith("the connection is closed");
}

/* [place] is Anywhere, or More cursor, or Within transaction. */
value burrow_mongoc_command(value v, value place, value kind, value db, value bson, value home, value ticket) {
  job *j = new_job(Pool_val(v), Int_val(kind), Address_val(inbox, home), Long_val(ticket), String_val(db), String_val(bson), caml_string_length(bson));
  if (Is_block(place) && Tag_val(place) == 0) {
    j->reads = Address_val(cursor, Field(place, 0));
    j->within = j->reads->within;
    j->on = j->reads->on;
    j->server = j->reads->server;
  } else if (Is_block(place)) {
    j->within = Address_val(transaction, Field(place, 0));
    j->on = j->within->on;
  }
  return submit(j);
}

value burrow_mongoc_command_bytecode(value *a, int n) {
  (void)n;
  return burrow_mongoc_command(a[0], a[1], a[2], a[3], a[4], a[5], a[6]);
}

value burrow_mongoc_forget(value v, value k) {
  pool *p = Pool_val(v);
  lock(p);
  if (p->closed) bson_free(Address_val(cursor, k)); else forget(Address_val(cursor, k));
  unlock(p);
  return Val_unit;
}

/* A transaction gets its connection here, but the server hears of it with the first command. */
value burrow_mongoc_begin(value v) {
  pool *p = Pool_val(v);
  lock(p);
  connection *c = NULL;
  if (!p->closed && !(c = from(&p->resting)) && !(c = grow(p)))
    /* the one that has least to do for others */
    for (int i = 0; i < p->count; i++) {
      connection *d = p->all[i];
      if (!d->lost && !d->listens && (!c || d->transactions + d->cursors < c->transactions + c->cursors)) c = d;
    }
  if (c) c->transactions++;
  unlock(p);
  if (!c) caml_failwith("there is no connection");
  transaction *t = bson_malloc0(sizeof *t);
  t->on = c;
  return Val_address(t);
}

value burrow_mongoc_commit(value t, value home, value ticket) {
  return submit(new_end(COMMIT, Address_val(transaction, t), Address_val(inbox, home), Long_val(ticket)));
}

value burrow_mongoc_abort(value t) {
  submit(new_end(ABORT, Address_val(transaction, t), NULL, 0));
  return Val_unit;
}

/* Whose error it is, its number, its text, where the answer is and its size, and the cursor that it has left open. */
value burrow_mongoc_reply(value v) {
  CAMLparam0();
  CAMLlocal3(result, why, open);
  const outcome *o = &Address_val(job, v)->came;
  why = caml_copy_string(o->ok ? "" : o->error.message);
  open = Val_none;
  if (o->open) open = caml_alloc_some(Val_address(o->open));
  result = caml_alloc_small(6, 0);
  bool of_server = o->error.domain == MONGOC_ERROR_SERVER || o->error.domain == MONGOC_ERROR_WRITE_CONCERN;
  Field(result, 0) = Val_int(o->ok ? 0 : of_server && !(o->unsure && passes(&o->error)) ? 1 : o->unsure ? 3 : 2);
  Field(result, 1) = Val_int(o->ok ? 0 : o->error.code);
  Field(result, 2) = why;
  Field(result, 3) = Val_long(bson_get_data(&o->reply));
  Field(result, 4) = Val_int(o->reply.len);
  Field(result, 5) = open;
  CAMLreturn(result);
}

value burrow_mongoc_release(value v) {
  release(Address_val(job, v));
  return Val_unit;
}

value burrow_mongoc_queue_time(value v) { return Val_int(Pool_val(v)->queue_time); }

/* It was still waiting for a connection, and will not be done. */
value burrow_mongoc_take_back(value v) {
  job *j = Address_val(job, v);
  lock(j->pool);
  bool waits = j->in && !j->on;
  if (waits) withdraw(j);
  unlock(j->pool);
  if (waits) release(j);
  return Val_bool(waits);
}

/* Nobody waits any more for what comes of it. If it has not begun it is not done at all, except for the end of a transaction. */
value burrow_mongoc_drop(value v) {
  job *j = Address_val(job, v);
  pool *p = j->pool;
  lock(p);
  if (j->done) {
    if (j->came.open) forget(j->came.open);
  } else if (j->in && !is_end(j)) {
    if (j->reads) forget(j->reads);
    withdraw(j);
    release(j);
  } else {
    if (j->in) j->task = ABORT;
    if (j->reads) interrupt(j->reads);
    j->home = NULL;
  }
  unlock(p);
  release(j);
  return Val_unit;
}

value burrow_mongoc_inbox(value unit) {
  (void)unit;
  int ends[2];
  if (pipe(ends)) caml_failwith(strerror(errno));
  for (int i = 0; i < 2; i++) {
    fcntl(ends[i], F_SETFL, O_NONBLOCK);
    fcntl(ends[i], F_SETFD, FD_CLOEXEC);
  }
  inbox *in = bson_malloc0(sizeof *in);
  in->readable = ends[0];
  in->bell = ends[1];
  return Val_address(in);
}

value burrow_mongoc_descriptor(value v) { return Val_int(Address_val(inbox, v)->readable); }

/* Makes the descriptor quiet. What is in the inbox has to be taken after this. */
value burrow_mongoc_heard(value v) {
  char bells[64];
  while (read(Address_val(inbox, v)->readable, bells, sizeof bells) == sizeof bells);
  return Val_unit;
}

/* The ticket of the next answer, or -1. */
value burrow_mongoc_next(value v) {
  inbox *in = Address_val(inbox, v);
  if (!in->taken)
    for (job *j = atomic_exchange(&in->done, NULL), *before; j; j = before) {
      before = j->next;
      j->next = in->taken;
      in->taken = j;
    }
  job *j = in->taken;
  if (!j) return Val_long(-1);
  in->taken = j->next;
  intnat ticket = j->ticket;
  release(j);
  return Val_long(ticket);
}
