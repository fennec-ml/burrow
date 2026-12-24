/* A part of lmdb.c: a transaction that writes on from a state that somebody reads, and never comes to the file.

   LMDB has one writer, which changes the newest state, and what it leaves is the next one. A draft is for who wants to see first what some changes
   lead to. It begins at a state that can be an older one, beside as many others as there are, and waits for none of them. The pages that it writes
   stay in memory, with numbers behind those of all pages that its state has.

   All that LMDB knows of a writer is in its environment. So each draft has one of its own, which has the file and its map in common with the other
   one, but no locks, and nobody sees it there. The reader whose state it is has to stay, for that keeps the pages. */

typedef struct {
  MDB_env env;       /* the first, for this is where it is found from its transaction */
  burrow_env around; /* what the others here ask for */
  MDB_meta state;    /* where it begins */
} draft;

/* so much of it can be in memory */
static const size_t most_of_a_draft = (size_t)1 << 30;

static void free_draft(draft *d) {
  MDB_env *env = &d->env;
  for (MDB_page *page = env->me_dpages, *next; page; page = next) {
    next = page->mp_next;
    free(page);
  }
  if (env->me_txn0) pthread_mutex_destroy(&env->me_txn0->mt_child_mutex);
  free(env->me_txn0);
  mdb_midl_free(env->me_free_pgs);
  free(env->me_dirty_list);
  free(env->me_dirty_nump);
  free(env->me_dbxs);
  free(env->me_dbflags);
  free(env->me_dbiseqs);
  free(d);
}

/* as LMDB makes it when it opens a file */
static MDB_txn *room_for_a_writer(MDB_env *env) {
  const size_t tables = env->me_maxdbs;
  MDB_txn *txn = calloc(1, sizeof *txn + tables * (sizeof *txn->mt_dbs + sizeof *txn->mt_cursors + sizeof *txn->mt_dbiseqs + 1));
  if (!txn) return NULL;
  txn->mt_dbs = (MDB_db *)(txn + 1);
  txn->mt_cursors = (MDB_cursor **)(txn->mt_dbs + tables);
  txn->mt_dbiseqs = (unsigned *)(txn->mt_cursors + tables);
  txn->mt_dbflags = (unsigned char *)(txn->mt_dbiseqs + tables);
  txn->mt_env = env;
  txn->mt_dbxs = env->me_dbxs;
  txn->mt_flags = MDB_TXN_FINISHED;
  pthread_mutex_init(&txn->mt_child_mutex, NULL);
  return txn;
}

/* The two that LMDB has for itself. All others get their numbers here when they are opened. */
static int begin_tables(MDB_env *env, const MDB_env *from) {
  const size_t most = env->me_maxdbs;
  env->me_dbxs = calloc(most, sizeof *env->me_dbxs);
  env->me_dbflags = calloc(most, sizeof *env->me_dbflags);
  env->me_dbiseqs = calloc(most, sizeof *env->me_dbiseqs);
  if (!env->me_dbxs || !env->me_dbflags || !env->me_dbiseqs) return ENOMEM;
  memcpy(env->me_dbxs, from->me_dbxs, CORE_DBS * sizeof *env->me_dbxs);
  env->me_numdbs = CORE_DBS;
  return 0;
}

static int make_draft(burrow_env *b, const MDB_txn *reader, draft **out) {
  draft *d = calloc(1, sizeof *d);
  if (!(*out = d)) return ENOMEM;
  MDB_env *env = &d->env;
  /* the map and what is known of its pages change together */
  pthread_mutex_lock(&b->enlarging);
  *env = *b->lmdb;
  d->around.sound = b->sound;
  d->around.sound_size = b->sound_size;
  pthread_mutex_unlock(&b->enlarging);
  d->around.lmdb = env;
  d->around.is_draft = 1;
  d->around.pages = atomic_load_explicit(&b->pages, memory_order_relaxed);
  d->around.far = atomic_load_explicit(&b->far, memory_order_relaxed);
  d->state.mm_txnid = reader->mt_txnid;
  d->state.mm_last_pg = reader->mt_next_pgno - 1;
  memcpy(d->state.mm_dbs, reader->mt_dbs, sizeof d->state.mm_dbs);
  for (int k = 0; k < NUM_METAS; k++) env->me_metas[k] = &d->state;
  env->me_userctx = &d->around;
  env->me_maxpg = reader->mt_next_pgno + most_of_a_draft / env->me_psize;
  env->me_txns = NULL;
  env->me_txn = env->me_txn0 = NULL;
  env->me_dpages = NULL;
  env->me_pgstate = (MDB_pgstate){ 0 };
  env->me_pgoldest = 0;
  env->me_dbxs = NULL;
  env->me_dbflags = NULL;
  env->me_dbiseqs = NULL;
  env->me_free_pgs = mdb_midl_alloc(256); /* it grows */
  env->me_dirty_list = malloc(MDB_IDL_UM_SIZE * sizeof *env->me_dirty_list);
  env->me_dirty_nump = malloc(MDB_IDL_UM_SIZE * sizeof *env->me_dirty_nump);
  if (!env->me_free_pgs || !env->me_dirty_list || !env->me_dirty_nump || begin_tables(env, b->lmdb)) return ENOMEM;
  return (env->me_txn0 = room_for_a_writer(env)) ? 0 : ENOMEM;
}

static void end_draft(MDB_txn *txn) {
  draft *d = (draft *)txn->mt_env;
  mdb_txn_abort(txn);
  free_draft(d);
}

int burrow_begin_draft(burrow_env *b, MDB_txn *reader, MDB_txn **txn) {
  draft *d;
  int rc = make_draft(b, reader, &d);
  if (!rc) rc = mdb_txn_begin(&d->env, NULL, 0, txn);
  if (rc) { if (d) free_draft(d); return rc; }
  /* What is free in the file does not matter: LMDB looks for pages behind this record, and there is none. In this list it finds those that a
     large document had here before it was changed once more. */
  d->env.me_pglast = behind_all - 1;
  if ((d->env.me_pghead = mdb_midl_alloc(16))) return 0;
  end_draft(*txn);
  return ENOMEM;
}

uint64_t burrow_drafted(MDB_txn *txn) {
  const draft *d = (const draft *)txn->mt_env;
  return (uint64_t)(txn->mt_next_pgno - d->state.mm_last_pg - 1) * d->env.me_psize;
}
