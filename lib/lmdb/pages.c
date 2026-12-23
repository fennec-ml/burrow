/* A part of lmdb.c: the pages of the file, as Burrow writes them, uses them again, and names a state of them all. */

/* ---- writing ------------------------------------------------------------------------------------------------------- */

/* Which transaction wrote a page is known for as many of those written last as there is room for. */
enum { SETS_LOG2 = 13, WAYS = 8 };

static burrow_birth *births_like(burrow_env *b, uint64_t page) {
  return b->births + (page * 0x9e3779b97f4a7c15u >> (64 - SETS_LOG2)) * WAYS;
}

static void note_birth(burrow_env *b, uint64_t page, uint64_t by) {
  burrow_birth *set = births_like(b, page), *place = set;
  for (int k = 0; k < WAYS; k++) {
    if (set[k].page == page) { place = set + k; break; }
    if (set[k].by < place->by) place = set + k;
  }
  *place = (burrow_birth){ page, by };
}

/* 0 if that is not known */
static uint64_t written_by(burrow_env *b, uint64_t page) {
  const burrow_birth *set = births_like(b, page);
  for (int k = 0; k < WAYS; k++) if (set[k].page == page) return set[k].by;
  return 0;
}

static ssize_t write_pages(MDB_env *env, const struct iovec *parts, int n, off_t at) {
  burrow_env *b = env->me_userctx;
  size_t size = 0;
  for (int k = 0; k < n; k++) size += parts[k].iov_len;
  int rc;
  if (!b->disk) rc = burrow_disk_put(env->me_fd, parts->iov_base, size, at); /* the first two pages of a new file */
  else if (size < env->me_psize) rc = burrow_disk_publish(b->disk, parts->iov_base, size, at);
  else {
    if (b->births)
      for (uint64_t page = at / env->me_psize, end = page + size / env->me_psize; page < end; page++) note_birth(b, page, env->me_txn->mt_txnid);
    rc = burrow_disk_write(b->disk, parts, n, size, at);
  }
  errno = rc;
  return rc ? -1 : (ssize_t)size;
}

/* ---- using pages again --------------------------------------------------------------------------------------------- */

/* LMDB uses a page again once every reader came after the transaction that freed it. A reader that stays, as one does for
   the state that is on the disk, holds back all that is freed from then on: a dozen pages with each small commit. But most
   of these were written after that reader came, too, and it cannot see them. A page is there from the transaction that
   wrote it to the one that freed it, and if no reader is at one of the states between, nobody can see it. */

typedef struct { int n; uint64_t *at; /* ascending */ } readers;

static int ascending(const void *x, const void *y) {
  const uint64_t a = *(const uint64_t *)x, b = *(const uint64_t *)y;
  return (a > b) - (a < b);
}

/* Everybody who reads, and the states that a power failure may lead back to. There can be new readers any time, but only of
   the newest state. */
static int who_reads(burrow_env *b, uint64_t newest, readers *r) {
  const MDB_txninfo *info = b->lmdb->me_txns;
  const unsigned slots = info->mti_numreaders;
  r->n = 0;
  if (!(r->at = malloc((slots + 2) * sizeof *r->at))) return ENOMEM;
  for (int k = 0; k < 2; k++) r->at[r->n++] = atomic_load(&b->shared->recorded[k]);
  for (unsigned k = 0; k < slots; k++) if (info->mti_readers[k].mr_pid) r->at[r->n++] = info->mti_readers[k].mr_txnid;
  int n = 0;
  for (int k = 0; k < r->n; k++) if (r->at[k] < newest) r->at[n++] = r->at[k];
  if ((r->n = n) > 1) qsort(r->at, (size_t)n, sizeof *r->at, ascending);
  return 0;
}

static int unseen(burrow_env *b, const readers *r, uint64_t page, uint64_t freed_by) {
  const uint64_t by = written_by(b, page);
  if (!by || by > freed_by) return 0;
  for (int k = 0; k < r->n; k++) if (r->at[k] >= by) return r->at[k] >= freed_by;
  return 1;
}

static int add_free(MDB_env *env, MDB_IDL pages) {
  int rc = 0;
  if (!env->me_pghead) rc = (env->me_pghead = mdb_midl_alloc((int)pages[0])) ? 0 : ENOMEM;
  if (!rc) rc = mdb_midl_need(&env->me_pghead, (unsigned)pages[0]);
  if (!rc) mdb_midl_xmerge(env->me_pghead, pages);
  return rc;
}

/* What is left of the free pages when a transaction ends is saved in the place of the records that they were taken from.
   If none was taken it is the first one, or a new and empty one. */
static int take_a_record(MDB_cursor *mc, uint64_t oldest) {
  MDB_env *env = mc->mc_txn->mt_env;
  MDB_val key, data;
  txnid_t first = 1;
  if (env->me_pglast) return 0;
  int rc = mdb_cursor_get(mc, &key, &data, MDB_FIRST);
  if (rc == MDB_SUCCESS && *(txnid_t *)key.mv_data < oldest) {
    first = *(txnid_t *)key.mv_data;
    rc = add_free(env, data.mv_data);
  } else if (rc == MDB_SUCCESS || rc == MDB_NOTFOUND) {
    pgno_t none = 0;
    key = (MDB_val){ sizeof first, &first };
    data = (MDB_val){ sizeof none, &none };
    rc = _mdb_cursor_put(mc, &key, &data, 0);
  }
  if (rc == MDB_SUCCESS) env->me_pglast = first;
  return rc;
}

/* Of what one transaction freed, its record keeps what somebody can see. */
static int look_through(burrow_env *b, MDB_cursor *mc, const readers *r, uint64_t oldest, uint64_t freed_by, MDB_IDL pages) {
  MDB_IDL seen = mdb_midl_alloc((int)pages[0]), free = mdb_midl_alloc((int)pages[0]);
  int rc = seen && free ? 0 : ENOMEM;
  for (MDB_ID k = 1; !rc && k <= pages[0]; k++) {
    MDB_IDL to = unseen(b, r, pages[k], freed_by) ? free : seen;
    to[++to[0]] = pages[k];
  }
  if (!rc && free[0]) {
    MDB_val key = { sizeof freed_by, &freed_by }, data = { MDB_IDL_SIZEOF(seen), seen };
    rc = add_free(b->lmdb, free);
    if (!rc) rc = take_a_record(mc, oldest);
    if (!rc && seen[0]) rc = _mdb_cursor_put(mc, &key, &data, 0);
    else if (!rc && !(rc = mdb_cursor_get(mc, &key, NULL, MDB_SET))) rc = _mdb_cursor_del(mc, 0);
  }
  mdb_midl_free(seen);
  mdb_midl_free(free);
  return rc;
}

/* At the end of a transaction, for the next ones. */
static int reuse(burrow_env *b, MDB_txn *txn) {
  const uint64_t newest = txn->mt_txnid - 1, oldest = mdb_find_oldest(txn);
  uint64_t from = b->looked_at < oldest ? oldest : b->looked_at + 1;
  MDB_cursor mc;
  readers r;
  int rc;
  if (oldest >= newest || oldest < 2) return 0; /* LMDB does it */
  if (++b->held_back % 1024 == 0 && (rc = mdb_reader_check(b->lmdb, NULL))) return rc; /* perhaps by one that was killed */
  if (!b->births && !(b->births = calloc((size_t)WAYS << SETS_LOG2, sizeof *b->births))) return ENOMEM;
  if (from >= newest) return 0;
  if ((rc = who_reads(b, newest, &r))) return rc;
  mdb_cursor_init(&mc, txn, FREE_DBI, NULL);
  while (!rc) {
    MDB_val key = { sizeof from, &from }, data;
    if ((rc = mdb_cursor_get(&mc, &key, &data, MDB_SET_RANGE))) break;
    const uint64_t freed_by = *(txnid_t *)key.mv_data;
    if (freed_by >= newest) break;
    rc = look_through(b, &mc, &r, oldest, freed_by, data.mv_data);
    from = freed_by + 1;
  }
  free(r.at);
  if (rc && rc != MDB_NOTFOUND) return rc;
  b->looked_at = newest - 1;
  return 0;
}

/* ---- transactions -------------------------------------------------------------------------------------------------- */

int burrow_begin_write(burrow_env *b, int wait, MDB_txn **txn) {
  int rc;
  in_a_hurry = !wait;
  do rc = mdb_txn_begin(b->lmdb, NULL, 0, txn); while (rc == MDB_MAP_RESIZED && !(rc = follow(b)));
  in_a_hurry = 0;
  if (rc) return rc;
  if ((rc = burrow_syncer_begin(b, (*txn)->mt_txnid - 1, wait))) mdb_txn_abort(*txn);
  else burrow_make_room(*txn);
  return rc;
}

/* One that wrote nothing leaves its number to the next one. */
static int wrote(const MDB_txn *txn) {
  return txn->mt_u.dirty_list[0].mid || (txn->mt_flags & (MDB_TXN_DIRTY | MDB_TXN_SPILLS));
}

int burrow_commit(MDB_txn *txn, uint64_t *id) {
  burrow_env *b = txn->mt_env->me_userctx;
  *id = wrote(txn) ? txn->mt_txnid : 0;
  int rc = *id && !(txn->mt_flags & MDB_TXN_ERROR) ? reuse(b, txn) : 0;
  if (rc) mdb_txn_abort(txn);
  else rc = mdb_txn_commit(txn);
  if (rc) *id = 0;
  burrow_syncer_end(b, *id);
  return rc;
}

void burrow_abort(MDB_txn *txn) {
  burrow_env *b = txn->mt_env->me_userctx;
  const int writer = !txn->mt_parent && !(txn->mt_flags & MDB_TXN_RDONLY);
  mdb_txn_abort(txn);
  if (writer) burrow_syncer_end(b, 0);
}

/* A reader says which state it is at, and then copies the meta page of that. If it is held up between the two for as long
   as two commits take, the page is another one by then. */
static int late(const MDB_txn *reader) {
  atomic_thread_fence(memory_order_seq_cst);
  return reader->mt_env->me_metas[reader->mt_txnid & 1]->mm_txnid != reader->mt_txnid;
}

int burrow_begin_read(burrow_env *b, MDB_txn **txn) {
  for (;;) {
    int rc = *txn ? mdb_txn_renew(*txn) : mdb_txn_begin(b->lmdb, NULL, MDB_RDONLY, txn);
    if (rc == MDB_MAP_RESIZED && !(rc = follow(b))) continue;
    if (rc || !late(*txn)) return rc;
    mdb_txn_reset(*txn);
  }
}

uint64_t burrow_newest(burrow_env *b) { return b->lmdb->me_txns->mti_txnid; }

void burrow_pin(MDB_txn *txn, uint64_t id) { txn->mt_u.reader->mr_txnid = id ? id : (txnid_t)-1; }

/* ---- states -------------------------------------------------------------------------------------------------------- */

_Static_assert(sizeof(MDB_meta) == BURROW_META, "a state has room for a meta page");

uint64_t burrow_sum(uint64_t sum, const void *data, size_t size) {
  const unsigned char *c = data;
  for (size_t k = 0; k < size; k++) sum = (sum ^ c[k]) * 0x100000001b3u;
  return sum;
}

/* A new file gets a number of its own, behind the first meta page. Others have 0 there, which is as good. */
enum { MARK = sizeof(MDB_page_header) + sizeof(MDB_meta) };

void burrow_state_of(MDB_txn *reader, burrow_state *s) {
  MDB_env *env = reader->mt_env;
  MDB_meta m;
  memset(&m, 0, sizeof m);
  m.mm_magic = MDB_MAGIC;
  m.mm_version = MDB_DATA_VERSION;
  m.mm_mapsize = env->me_mapsize;
  m.mm_last_pg = reader->mt_next_pgno - 1;
  m.mm_txnid = s->id = reader->mt_txnid;
  memcpy(&s->file, env->me_map + MARK, sizeof s->file);
  s->roots = BURROW_SUM;
  for (int k = 0; k < CORE_DBS; k++) {
    m.mm_dbs[k] = reader->mt_dbs[k];
    if (m.mm_dbs[k].md_root != P_INVALID) s->roots = burrow_sum(s->roots, env->me_map + m.mm_dbs[k].md_root * env->me_psize, env->me_psize);
  }
  memcpy(s->meta, &m, sizeof m);
}

static int read_all(int file, void *into, size_t size, off_t at) { return pread(file, into, size, at) == (ssize_t)size; }

int burrow_state_fits(int data, const burrow_state *s) {
  MDB_meta m;
  uint64_t roots = BURROW_SUM, file;
  memcpy(&m, s->meta, sizeof m);
  char *page = malloc(m.mm_psize);
  int fits = page && read_all(data, &file, sizeof file, MARK) && file == s->file;
  for (int k = 0; fits && k < CORE_DBS; k++) {
    if (m.mm_dbs[k].md_root == P_INVALID) continue;
    fits = read_all(data, page, m.mm_psize, (off_t)(m.mm_dbs[k].md_root * m.mm_psize));
    if (fits) roots = burrow_sum(roots, page, m.mm_psize);
  }
  free(page);
  return fits && roots == s->roots;
}

/* Whether nothing was ever written to the file, but perhaps the two pages that LMDB itself begins one with. A power failure
   may leave the number 0 in both, too, but then they lead to others. */
int burrow_state_none(int data) {
  MDB_metabuf page[NUM_METAS];
  if (lseek(data, 0, SEEK_END) == 0) return 1;
  if (!read_all(data, &page[0], sizeof page[0], 0) || page[0].mb_metabuf.mm_meta.mm_magic != MDB_MAGIC) return 0;
  const off_t second = page[0].mb_metabuf.mm_meta.mm_psize;
  for (int k = 0; k < NUM_METAS; k++) {
    const MDB_meta *m = &page[k].mb_metabuf.mm_meta;
    if (k && !read_all(data, &page[k], sizeof page[k], second)) return 1;
    if (m->mm_txnid || m->mm_last_pg >= NUM_METAS) return 0;
  }
  return 1;
}

/* It goes where LMDB would have it, and the same with an older number into the other place. */
static int write_metas(int data, const MDB_meta *m) {
  int rc = 0;
  for (int k = 0; k < NUM_METAS && !rc; k++) {
    MDB_metabuf page;
    memset(&page, 0, sizeof page);
    page.mb_page.mp_pgno = (pgno_t)k;
    page.mb_page.mp_flags = P_META;
    page.mb_metabuf.mm_meta = *m;
    if ((m->mm_txnid & 1) != (txnid_t)k) page.mb_metabuf.mm_meta.mm_txnid--;
    rc = burrow_disk_put(data, &page, PAGEHDRSZ + sizeof *m, (off_t)k * m->mm_psize);
  }
  return rc;
}

int burrow_state_restore(int data, const burrow_state *s) {
  MDB_metabuf page[NUM_METAS];
  MDB_meta m;
  memcpy(&m, s->meta, sizeof m);
  const int place = (int)(s->id & 1);
  if (read_all(data, &page[0], sizeof page[0], 0) && read_all(data, &page[1], sizeof page[1], m.mm_psize)
      && memcmp(&page[place].mb_metabuf.mm_meta, &m, sizeof m) == 0 && page[!place].mb_metabuf.mm_meta.mm_txnid < s->id)
    return 0; /* it is the last one there */
  const int rc = write_metas(data, &m);
  return rc ? rc : burrow_disk_sync(data);
}

/* A commit copies and writes every page that it touches, and smaller ones cost it less, also where those of the system have
   16 KB. */
enum { PAGE = 4096 };

/* The states are counted from 2: 0 is none, and there is always one before the oldest, under which free pages can be
   recorded. */
int burrow_state_begin(int data) {
  struct { struct timespec now; pid_t me; } mark;
  MDB_meta m;
  memset(&m, 0, sizeof m);
  m.mm_magic = MDB_MAGIC;
  m.mm_version = MDB_DATA_VERSION;
  m.mm_mapsize = DEFAULT_MAPSIZE;
  m.mm_psize = PAGE;
  m.mm_flags = MDB_INTEGERKEY;
  m.mm_last_pg = NUM_METAS - 1;
  m.mm_txnid = 2;
  for (int k = 0; k < CORE_DBS; k++) m.mm_dbs[k].md_root = P_INVALID;
  memset(&mark, 0, sizeof mark);
  clock_gettime(CLOCK_REALTIME, &mark.now);
  mark.me = getpid();
  const uint64_t file = burrow_sum(BURROW_SUM, &mark, sizeof mark);
  int rc = write_metas(data, &m);
  if (!rc) rc = burrow_disk_put(data, &file, sizeof file, MARK);
  return rc ? rc : burrow_disk_put(data, "", 1, NUM_METAS * PAGE - 1); /* the second page has to be there as a whole */
}

/* ---- opening and closing ------------------------------------------------------------------------------------------- */

/* The byte of its number is locked by a process as long as it lives. In another container one may have the same. */
static int take_a_number(MDB_env *env) {
  enum { MORE_THAN_THERE_ARE = 1 << 22 };
  int rc;
  while ((rc = mdb_reader_pid(env, Pidset, env->me_pid)) == EAGAIN || rc == EACCES) env->me_pid += MORE_THAN_THERE_ARE;
  if (!rc) env->me_live_reader = 1;
  return rc;
}

/* LMDB knows by now whether it is the first one to open the file, and has not read it yet. So this is when to look whether
   the file is as it was left. */
static burrow_lock *lock_named(MDB_env *env, const char *name, int first) {
  burrow_env *b = env->me_userctx;
  if (name[sizeof MUTEXNAME_PREFIX - 1] == 'w') return &b->writer;
  int rc = take_a_number(env);
  if (!rc) rc = burrow_syncer_open(b, env->me_lfd, (uint32_t)env->me_pid, first);
  errno = rc;
  return rc ? (void *)SEM_FAILED : &b->readers;
}

static int open_with(burrow_env *b, size_t map, unsigned max_dbs, unsigned max_readers) {
  int rc = mdb_env_create(&b->lmdb);
  if (rc) return rc;
  MDB_env *env = b->lmdb;
  if ((rc = mdb_env_set_userctx(env, b)) || (rc = mdb_env_set_mapsize(env, map)) || (rc = mdb_env_set_maxdbs(env, max_dbs))
      || (rc = mdb_env_set_maxreaders(env, max_readers)) || (rc = mdb_env_open(env, b->dir, MDB_NOSYNC | MDB_NOTLS | MDB_NOMEMINIT, 0600)))
    return rc;
  burrow_lock_disown(&b->readers);
  burrow_lock_disown(&b->writer);
  burrow_lock_disown(&b->recorder);
  /* the places of readers that were killed keep old pages from being used again */
  if ((rc = mdb_reader_check(env, NULL))) return rc;
  return (b->disk = burrow_disk_open(env->me_fd)) ? 0 : ENOMEM;
}

static void undo_open(burrow_env *b) {
  if (b->disk) burrow_disk_close(b->disk);
  if (b->lmdb) mdb_env_close(b->lmdb);
  unmap_outgrown(b);
  burrow_syncer_close(b);
  b->disk = NULL;
  b->lmdb = NULL;
}

int burrow_open(const char *dir, size_t most, unsigned max_dbs, unsigned max_readers, int syncs, burrow_env **out) {
  burrow_env *b = calloc(1, sizeof *b);
  if (!b || !(b->dir = strdup(dir))) { free(b); return ENOMEM; }
  b->syncs = syncs;
  b->most = most;
  pthread_mutex_init(&b->enlarging, NULL);
  int rc = burrow_syncer_enter(b);
  size_t map = first_map(dir, most);
  if (!rc) rc = open_with(b, map, max_dbs, max_readers);
  /* not every system gives so many addresses */
  for (; rc == ENOMEM && map > SMALLEST; map /= 2, rc = open_with(b, map, max_dbs, max_readers)) undo_open(b);
  burrow_syncer_leave(b);
  *out = b;
  if (rc) burrow_close(b);
  return rc;
}

static void close_all(burrow_env *b) {
  undo_open(b);
  if (b->file) close(b->file); /* others can enter then */
  pthread_mutex_destroy(&b->enlarging);
  free(b->births);
  free(b->dir);
  free(b);
}

int burrow_close(burrow_env *b) {
  const int rc = burrow_syncer_stop(b, 1);
  burrow_syncer_enter(b);
  close_all(b);
  return rc;
}

/* Without the first one there is no database any more, whatever happens next. The directory stays if there is anything else. */
static int delete_files(const char *dir) {
  static const char *const files[] = { "data.mdb", "lock.mdb", "sync.mdb" };
  for (int k = 0; k < 3; k++) {
    char path[PATH_MAX];
    snprintf(path, sizeof path, "%s/%s", dir, files[k]);
    if (unlink(path) && errno != ENOENT) return errno;
  }
  rmdir(dir);
  return 0;
}

int burrow_destroy(burrow_env *b, uint64_t next) {
  burrow_syncer_enter(b);
  /* every process that has the file open shares this lock of LMDB, and who gets it alone is the only one */
  struct flock l;
  memset(&l, 0, sizeof l);
  l.l_type = F_WRLCK;
  l.l_whence = SEEK_SET;
  l.l_len = 1;
  const int stays = burrow_newest(b) >= next || fcntl(b->lmdb->me_lfd, F_SETLK, &l);
  int rc = burrow_syncer_stop(b, stays);
  if (!rc) rc = stays ? EBUSY : delete_files(b->dir);
  close_all(b);
  return rc;
}

int burrow_copy(burrow_env *b, const char *dir, int compact) {
  char path[PATH_MAX];
  MDB_txn *reader = NULL;
  int rc = burrow_begin_read(b, &reader); /* then there is room for the one that LMDB begins now */
  if (rc) return rc;
  rc = mdb_env_copy2(b->lmdb, dir, compact ? MDB_CP_COMPACT : 0);
  mdb_txn_abort(reader);
  if (rc) return rc;
  snprintf(path, sizeof path, "%s/data.mdb", dir);
  const int copy = open(path, O_RDWR | O_CLOEXEC);
  if (copy < 0) return errno;
  rc = burrow_disk_sync_names(dir);
  if (!rc) rc = burrow_disk_sync(copy);
  close(copy);
  return rc;
}
