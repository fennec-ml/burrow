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

/* What is between the two ends of a page that is not full means nothing, there and here. */
static void copy_pages(const struct iovec *parts, int n, char *to, unsigned size) {
  for (int k = 0; k < n; to += parts[k++].iov_len) {
    MDB_page *page = parts[k].iov_base;
    if (IS_OVERFLOW(page)) memcpy(to, page, parts[k].iov_len);
    else mdb_page_copy((MDB_page *)to, page, size);
  }
}

/* There may be room again for the next one. */
static int is_full(int error) { return error == ENOSPC || error == EDQUOT; }

static ssize_t write_pages(MDB_env *env, const struct iovec *parts, int n, off_t at) {
  burrow_env *b = env->me_userctx;
  size_t size = 0;
  if (b->is_draft) { errno = MDB_TXN_FULL; return -1; } /* LMDB wants to make room for more of its pages */
  for (int k = 0; k < n; k++) size += parts[k].iov_len;
  int rc;
  if (!b->disk) rc = burrow_disk_put(env->me_fd, parts->iov_base, size, at); /* the first two pages of a new file */
  else if (size < env->me_psize) {
    b->freed.by = env->me_txn->mt_txnid;
    b->freed.n = env->me_txn->mt_free_pgs[0];
    rc = burrow_disk_publish(b->disk, parts->iov_base, size, at);
  }
  else {
    pgno_t page = at / env->me_psize;
    for (int k = 0; k < n; page += parts[k++].iov_len / env->me_psize)
      know_anew(b, page, parts[k].iov_len / env->me_psize, parts[k].iov_base);
    if (b->births) for (page = at / env->me_psize; page < (at + size) / env->me_psize; page++) note_birth(b, page, env->me_txn->mt_txnid);
    char *place = burrow_disk_place(b->disk, size, at);
    if (place) copy_pages(parts, n, place, env->me_psize);
    rc = place ? 0 : burrow_disk_write(b->disk, parts, n, size, at);
  }
  if (rc && b->disk && !is_full(rc)) burrow_syncer_fail(b, rc);
  errno = rc;
  return rc ? -1 : (ssize_t)size;
}

/* ---- using pages again --------------------------------------------------------------------------------------------- */

/* LMDB uses a page again once every reader came after the transaction that freed it, and those first that were freed first.
   Here two things are otherwise. A transaction begins with the pages that the last one freed: they are still close to the
   processor, and a small one needs as many as it frees. And a reader that stays, as one does for the state that is on the
   disk, would hold back all that is freed from then on, but most of these pages were written after it came, too, and it
   cannot see them. A page is there from the transaction that wrote it to the one that freed it, and if no reader is at one
   of the states between, nobody can see it.

   The free pages are in a tree of LMDB, with a record of those that each transaction freed, under its number. */

enum { A_FEW = 100, A_LOT = 10000 /* pages, that one transaction freed */ };

/* Notes who reads, and the states that a power failure may lead back to. There can be new readers any time, but only of the
   newest state. A state that is being saved has a reader until it is recorded, so the readers come first here: this process may be held up
   between the two, and would find it in neither.

   Readers write their places without a lock, and LMDB has them as volatile. If ThreadSanitizer warns of [mr_pid], here or where LMDB
   itself looks for the oldest one, that is no mistake: OCaml's runtime tells it of a volatile write only if that is as large as a register. */
static void who_reads(burrow_env *b, uint64_t newest) {
  const MDB_txninfo *info = b->lmdb->me_txns;
  const uint64_t synced = atomic_load(&b->shared->synced);
  b->older.n = 0;
  atomic_thread_fence(memory_order_seq_cst); /* as in [late] */
  for (unsigned k = 0, slots = info->mti_numreaders; k < slots; k++) {
    const uint64_t at = info->mti_readers[k].mr_txnid;
    if (info->mti_readers[k].mr_pid && at < newest) b->older.at[b->older.n++] = at;
  }
  atomic_thread_fence(memory_order_seq_cst);
  for (int k = 0; k < 2 + BURROW_NOTES; k++) {
    const uint64_t at = atomic_load(k < 2 ? &b->shared->recorded[k] : &b->shared->prepared[k - 2]);
    if (at && at >= synced && at < newest) b->older.at[b->older.n++] = at;
  }
}

static int seen(burrow_env *b, uint64_t page, uint64_t freed_by) {
  if (b->older.n == 0) return 0;
  const uint64_t by = written_by(b, page);
  if (!by) return 1;
  for (unsigned k = 0; k < b->older.n; k++) if (b->older.at[k] >= by && b->older.at[k] < freed_by) return 1;
  return 0;
}

static size_t length(MDB_IDL pages) { return pages ? pages[0] : 0; }

static int add_free(MDB_env *env, MDB_IDL pages) {
  int rc = env->me_pghead || (env->me_pghead = mdb_midl_alloc((int)pages[0])) ? 0 : ENOMEM;
  if (!rc) rc = mdb_midl_need(&env->me_pghead, (unsigned)pages[0]);
  if (!rc) mdb_midl_xmerge(env->me_pghead, pages);
  return rc;
}

/* Of the pages that a transaction freed, takes those that nobody sees. The others are [kept]. */
static int look_through(burrow_env *b, uint64_t freed_by, MDB_IDL pages) {
  MDB_IDL found = mdb_midl_alloc((int)pages[0]);
  b->kept[0] = 0;
  int rc = found ? mdb_midl_need(&b->kept, (unsigned)pages[0]) : ENOMEM;
  for (MDB_ID k = 1; !rc && k <= pages[0]; k++) {
    MDB_IDL to = seen(b, pages[k], freed_by) ? b->kept : found;
    to[++to[0]] = pages[k];
  }
  if (!rc) rc = add_free(b->lmdb, found);
  mdb_midl_free(found);
  return rc;
}

/* The pages that a transaction freed, or a later one, which [by] becomes then. */
static int freed(MDB_cursor *mc, uint64_t *by, MDB_cursor_op op, MDB_IDL *pages) {
  MDB_val key = { sizeof *by, by }, data;
  const int rc = mdb_cursor_get(mc, &key, &data, op);
  if (rc) return rc;
  if (*(uint64_t *)key.mv_data < *by || !is_list(mc->mc_txn, data.mv_data, data.mv_size)) return MDB_CORRUPTED;
  *by = *(uint64_t *)key.mv_data;
  *pages = data.mv_data;
  return 0;
}

static int record_freed(MDB_cursor *mc, uint64_t by, MDB_IDL pages) {
  MDB_val key = { sizeof by, &by }, data = { MDB_IDL_SIZEOF(pages), pages };
  return _mdb_cursor_put(mc, &key, &data, 0);
}

static int leave_kept(burrow_env *b, MDB_cursor *mc, uint64_t freed_by) {
  if (b->kept[0]) return record_freed(mc, freed_by, b->kept);
  MDB_val key = { sizeof freed_by, &freed_by };
  const int rc = mdb_cursor_get(mc, &key, NULL, MDB_SET);
  return rc ? rc : _mdb_cursor_del(mc, 0);
}

/* When LMDB needs a page it looks at the first record, also while it writes the only one there is: then it would take for
   the numbers of free pages whatever was in this memory before. So there is always one behind the others. */
static const txnid_t behind_all = (txnid_t)-1;

static int fence(burrow_env *b, MDB_cursor *mc) {
  MDB_val key = { sizeof behind_all, (void *)&behind_all };
  pgno_t none = 0;
  const int rc = b->fenced ? 0 : mdb_cursor_get(mc, &key, NULL, MDB_SET);
  b->fenced = !rc;
  return rc == MDB_NOTFOUND ? record_freed(mc, behind_all, &none) : rc;
}

/* What the last transaction has freed. If that was one of this process, the list is still where this one is going to note what it frees itself. */
static int just_freed(burrow_env *b, MDB_txn *txn, MDB_IDL *pages) {
  uint64_t last = txn->mt_txnid - 1;
  MDB_cursor mc;
  if (b->freed.by == last) {
    *pages = txn->mt_free_pgs;
    (*pages)[0] = b->freed.n;
    return 0;
  }
  mdb_cursor_init(&mc, txn, FREE_DBI, NULL);
  return freed(&mc, &last, MDB_SET, pages);
}

/* At the beginning, from the record of the last transaction. What is taken is struck out at the end, if anything is written:
   LMDB itself does not look at that record yet. */
static int take_freed(burrow_env *b, MDB_txn *txn) {
  const uint64_t last = txn->mt_txnid - 1;
  MDB_IDL pages;
  b->taken = 0;
  int rc = just_freed(b, txn, &pages);
  if (rc) return rc == MDB_NOTFOUND ? 0 : rc;
  who_reads(b, last);
  if (b->older.n) {
    if (!b->births && !(b->births = calloc((size_t)WAYS << SETS_LOG2, sizeof *b->births))) return ENOMEM;
    if (++b->held_back % 1024 == 0 && (rc = mdb_reader_check(b->lmdb, NULL))) return rc; /* perhaps by one that was killed */
  }
  const MDB_ID n = pages[0];
  b->kept[0] = n;
  if (n < A_LOT) rc = look_through(b, last, pages);
  b->taken = b->kept[0] < n;
  if (b->kept[0] && !b->again) b->again = last;
  txn->mt_free_pgs[0] = 0;
  return rc;
}

/* Records from before every reader. LMDB removes those that it has taken pages from when it commits. */
static int take_oldest(MDB_cursor *mc, uint64_t oldest, size_t enough) {
  MDB_env *env = mc->mc_txn->mt_env;
  int rc = 0;
  while (!rc && length(env->me_pghead) < enough) {
    uint64_t next = env->me_pglast + 1;
    MDB_IDL pages;
    rc = freed(mc, &next, MDB_SET_RANGE, &pages);
    if (rc || next >= oldest) break;
    rc = add_free(env, pages);
    env->me_pglast = next;
  }
  return rc == MDB_NOTFOUND ? 0 : rc;
}

/* What was kept for the state that is on the disk, or for a reader who is not there any more, while another one stays. */
static int look_again(burrow_env *b, MDB_cursor *mc, uint64_t oldest, uint64_t last, size_t enough) {
  enum { A_WHILE = 64 }; /* readers come and go */
  const uint64_t synced = atomic_load(&b->shared->synced);
  uint64_t until = last > A_WHILE ? last - A_WHILE : 0;
  int rc = 0;
  if (synced && synced < until) until = synced;
  if (b->again && b->again < oldest) b->again = oldest;
  while (!rc && b->again && b->again <= until && length(b->lmdb->me_pghead) < enough) {
    MDB_IDL pages;
    rc = freed(mc, &b->again, MDB_SET_RANGE, &pages);
    if (rc || b->again > until) break;
    const MDB_ID n = pages[0];
    rc = look_through(b, b->again, pages);
    if (!rc && b->kept[0] < n) rc = leave_kept(b, mc, b->again);
    b->again++;
  }
  if (b->again == behind_all) b->again = 0;
  return rc;
}

/* LMDB fills the record of this transaction when it commits. It gets its place while there are pages at hand for it. */
static int make_room(MDB_cursor *mc, size_t pages) {
  enum { SOME_MORE = 32 }; /* that are freed meanwhile */
  MDB_val key = { sizeof mc->mc_txn->mt_txnid, &mc->mc_txn->mt_txnid }, data = { (pages + SOME_MORE) * sizeof(MDB_ID), NULL };
  const int rc = _mdb_cursor_put(mc, &key, &data, MDB_RESERVE);
  if (!rc) *(MDB_ID *)data.mv_data = 0;
  return rc;
}

/* What is left goes to the record of this transaction, as if it had written these pages and freed them again. If that would
   be too many, LMDB saves them in the place of the records that it took some from; there has to be one then. */
static int leave_rest(burrow_env *b, MDB_cursor *mc, uint64_t oldest) {
  MDB_env *env = b->lmdb;
  MDB_txn *txn = mc->mc_txn;
  size_t left = length(env->me_pghead), freed = txn->mt_free_pgs[0];
  int rc;
  if (left > A_FEW && left > 2 * freed) {
    pgno_t none = 0;
    rc = env->me_pglast ? 0 : take_oldest(mc, oldest, left + 1);
    if (rc || env->me_pglast) return rc;
    env->me_pglast = oldest - 1;
    return record_freed(mc, oldest - 1, &none);
  }
  if ((rc = make_room(mc, freed + left)) || !env->me_pghead) return rc;
  left = env->me_pghead[0];
  rc = mdb_midl_append_list(&txn->mt_free_pgs, env->me_pghead);
  if (b->births) for (size_t k = 1; k <= left; k++) note_birth(b, env->me_pghead[k], txn->mt_txnid);
  mdb_midl_free(env->me_pghead);
  env->me_pghead = NULL;
  return rc;
}

/* At the end, if something was written. LMDB may find that a reader has gone, but it must not take pages from a record that
   is changed here. So there is one for as long. */
static int leave_freed(burrow_env *b, MDB_txn *txn) {
  MDB_env *env = b->lmdb;
  MDB_cursor mc;
  const uint64_t last = txn->mt_txnid - 1, oldest = mdb_find_oldest(txn);
  const size_t enough = txn->mt_free_pgs[0];
  mdb_cursor_init(&mc, txn, FREE_DBI, NULL);
  burrow_pin(b->hold, oldest);
  env->me_pgoldest = 0;
  int rc = fence(b, &mc);
  if (!rc && b->taken) rc = leave_kept(b, &mc, last);
  if (!rc && length(env->me_pghead) < enough / 2) {
    rc = take_oldest(&mc, oldest, enough);
    if (!rc && b->again) {
      who_reads(b, last);
      rc = look_again(b, &mc, oldest, last, enough);
    }
  }
  if (!rc && env->me_pglast) rc = mdb_page_search(&mc, NULL, MDB_PS_FIRST | MDB_PS_MODIFY); /* LMDB is going to change it */
  if (!rc) rc = leave_rest(b, &mc, oldest);
  burrow_pin(b->hold, 0);
  return rc;
}

/* ---- transactions -------------------------------------------------------------------------------------------------- */

int burrow_begin_write(burrow_env *b, int wait, MDB_txn **txn) {
  int rc;
  do {
    in_a_hurry = !wait;
    do rc = mdb_txn_begin(b->lmdb, NULL, 0, txn); while (rc == MDB_MAP_RESIZED && !(rc = follow(b)));
    in_a_hurry = 0;
    if (rc) return rc;
    /* before a page is taken that may belong to a state that is not there yet */
  } while (atomic_load(&b->shared->ready) >= (*txn)->mt_txnid && !(rc = finish(b, *txn)));
  if (rc) return rc;
  if ((rc = burrow_syncer_begin(b, (*txn)->mt_txnid - 1, wait))) mdb_txn_abort(*txn);
  else if ((rc = take_freed(b, *txn))) burrow_abort(*txn);
  b->freed.by = 0;
  if (!rc) burrow_make_room(*txn, 0);
  return rc;
}

/* One that wrote nothing leaves its number to the next one. */
static int wrote(const MDB_txn *txn) {
  return txn->mt_u.dirty_list[0].mid || (txn->mt_flags & (MDB_TXN_DIRTY | MDB_TXN_SPILLS));
}

/* LMDB aborts one that it cannot commit, but not if it gives up. */
int burrow_commit_child(MDB_txn *txn) {
  const int rc = BURROW_WATCHED(txn, mdb_txn_commit(txn));
  if (rc == BURROW_GIVEN_UP) mdb_txn_abort(txn);
  return rc;
}

int burrow_knows_tables(const MDB_txn *txn) { return txn->mt_numdbs >= __atomic_load_n(&txn->mt_env->me_numdbs, __ATOMIC_RELAXED); }

int burrow_open_table(MDB_txn *txn, const char *name, int create, MDB_dbi *table) {
  return burrow_knows_tables(txn) ? BURROW_WATCHED(txn, mdb_dbi_open(txn, name, create ? MDB_CREATE : 0, table)) : MDB_BAD_TXN;
}

void burrow_share_tables(MDB_txn *txn) { mdb_dbis_update(txn, 1); }

int burrow_commit(MDB_txn *txn, uint64_t *id) {
  burrow_env *b = txn->mt_env->me_userctx;
  if (b->is_draft) { *id = 0; end_draft(txn); return EINVAL; }
  const int is_ready = txn->mt_flags & MDB_TXN_PREPARE; /* see together.c */
  *id = is_ready || wrote(txn) ? txn->mt_txnid : 0;
  const uint64_t state = *id ? *id : txn->mt_txnid - 1;
  if (is_ready) atomic_store(&b->is_deciding, 0);
  int rc = *id && !is_ready && !(txn->mt_flags & MDB_TXN_ERROR) ? BURROW_WATCHED(txn, leave_freed(b, txn)) : 0;
  if (rc) mdb_txn_abort(txn);
  else rc = burrow_commit_child(txn);
  if (rc) *id = b->freed.by = 0;
  else txn->mt_records = state; /* LMDB keeps the transaction for the next one */
  burrow_time_given(b);
  burrow_syncer_end(b, *id);
  if (is_ready && !rc && !atomic_load(&b->shared->syncs)) burrow_settle(b, b->lmdb->me_fd, *id, 0);
  return rc;
}

void burrow_abort(MDB_txn *txn) {
  burrow_env *b = txn->mt_env->me_userctx;
  const int writer = !txn->mt_parent && !(txn->mt_flags & MDB_TXN_RDONLY);
  if (writer && b->is_draft) { end_draft(txn); return; }
  if (writer) burrow_time_given(b);
  if (writer && txn->mt_flags & MDB_TXN_PREPARE) not_ready(b, txn->mt_txnid);
  mdb_txn_abort(txn);
  if (writer) burrow_syncer_end(b, 0);
}

/* A reader says which state it is at, and it has to be still the newest one after that was heard: the next transaction but
   one uses pages of it again if it sees nobody there. */
static int late(const MDB_txn *reader) {
  atomic_thread_fence(memory_order_seq_cst);
  return reader->mt_env->me_txns->mti_txnid != reader->mt_txnid;
}

int burrow_begin_read(burrow_env *b, MDB_txn **txn) {
  for (int dead = 0;;) {
    int rc = *txn ? mdb_txn_renew(*txn) : mdb_txn_begin(b->lmdb, NULL, MDB_RDONLY, txn);
    if (rc == MDB_MAP_RESIZED && !(rc = follow(b))) continue;
    if (rc == MDB_READERS_FULL && !dead && !mdb_reader_check(b->lmdb, &dead) && dead) continue; /* those of processes that were killed */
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

/* The one that LMDB takes. The pages have always had the same size. */
static int last_meta(int data, MDB_meta *last) {
  MDB_metabuf page[NUM_METAS];
  const MDB_meta *a = &page[0].mb_metabuf.mm_meta, *b = &page[1].mb_metabuf.mm_meta;
  if (!read_all(data, &page[0], sizeof page[0], 0) || !read_all(data, &page[1], sizeof page[1], a->mm_psize)) return 0;
  *last = b->mm_txnid > a->mm_txnid ? *b : *a;
  return a->mm_psize == b->mm_psize;
}

uint64_t burrow_state_newest(int data) {
  MDB_meta m;
  return last_meta(data, &m) ? m.mm_txnid : UINT64_MAX;
}

/* LMDB finds itself whether the file is one of its own, and of which version. */
int burrow_state_look(int data, size_t most) {
  MDB_metabuf first;
  MDB_meta m = { 0 };
  if (!read_all(data, &first, sizeof first, 0) || first.mb_metabuf.mm_meta.mm_magic != MDB_MAGIC
      || first.mb_metabuf.mm_meta.mm_version != MDB_DATA_VERSION) return 0;
  if (!last_meta(data, &m)) return MDB_CORRUPTED;
  const size_t size = m.mm_psize;
  if (size < 256 || size > MAX_PAGESIZE || size & (size - 1) || m.mm_txnid > INT64_MAX) return MDB_CORRUPTED;
  if (m.mm_last_pg < NUM_METAS - 1 || m.mm_last_pg >= most / size) return MDB_CORRUPTED;
  return is_tree(&m.mm_dbs[FREE_DBI], MDB_INTEGERKEY, m.mm_last_pg + 1) && is_tree(&m.mm_dbs[MAIN_DBI], 0, m.mm_last_pg + 1) ? 0 : MDB_CORRUPTED;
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

int burrow_state_restore(int data, const burrow_state *s, int again) {
  MDB_metabuf page[NUM_METAS];
  MDB_meta m;
  memcpy(&m, s->meta, sizeof m);
  const int place = (int)(s->id & 1);
  if (!again && read_all(data, &page[0], sizeof page[0], 0) && read_all(data, &page[1], sizeof page[1], m.mm_psize)
      && memcmp(&page[place].mb_metabuf.mm_meta, &m, sizeof m) == 0 && page[!place].mb_metabuf.mm_meta.mm_txnid < s->id)
    return 0; /* it is the last one there */
  const int rc = write_metas(data, &m);
  return rc ? rc : burrow_disk_sync(data);
}

/* A commit copies and writes every page that it touches, and smaller ones cost it less, also where those of the system have
   16 KB. */
enum { PAGE = 4096 };

/* The states are not counted from 1: under the numbers before the oldest one LMDB records free pages, and in as many small
   parts as there are numbers. */
enum { FIRST_STATE = 1 << 20 };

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
  m.mm_txnid = FIRST_STATE;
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

/* Whoever had this number before is dead, for its byte was free. In a container that is started again and again each process has the number of the one
   before it, and LMDB takes the places of that one for its own. */
static void free_places(burrow_env *b) {
  const MDB_env *env = b->lmdb;
  burrow_lock_take(&b->readers, 1);
  for (unsigned k = 0; k < env->me_txns->mti_numreaders; k++)
    if (env->me_txns->mti_readers[k].mr_pid == env->me_pid) env->me_txns->mti_readers[k].mr_pid = 0;
  burrow_lock_give(&b->readers);
}

static int open_with(burrow_env *b, size_t map, unsigned max_dbs, unsigned max_readers) {
  int rc = mdb_env_create(&b->lmdb);
  if (rc) return rc;
  MDB_env *env = b->lmdb;
  if ((rc = mdb_env_set_userctx(env, b)) || (rc = mdb_env_set_assert(env, give_up)) || (rc = mdb_env_set_mapsize(env, map))
      || (rc = mdb_env_set_maxdbs(env, max_dbs)) || (rc = mdb_env_set_maxreaders(env, max_readers))
      || (rc = mdb_env_open(env, b->dir, MDB_NOSYNC | MDB_NOTLS | MDB_NOMEMINIT, 0600)) || (rc = make_sound(b, env->me_maxpg)))
    return rc;
  burrow_lock_disown(&b->readers);
  burrow_lock_disown(&b->writer);
  burrow_lock_disown(&b->recorder);
  burrow_lock_disown(&b->trips);
  burrow_time_given(b);
  /* LMDB has the file open a second time for the last page of a commit, which is written otherwise here. A process can have thousands of databases. */
  close(env->me_mfd);
  env->me_mfd = INVALID_HANDLE_VALUE;
  /* the places of readers that were killed keep old pages from being used again */
  free_places(b);
  if ((rc = mdb_reader_check(env, NULL)) || (rc = burrow_begin_read(b, &b->hold))) return rc;
  mdb_txn_reset(b->hold);
  env->me_maxfree_1pg = A_FEW / 2; /* the small parts */
  b->older.at = malloc((max_readers + 2 + BURROW_NOTES) * sizeof *b->older.at);
  b->kept = mdb_midl_alloc(256);
  b->disk = burrow_disk_open(env->me_fd);
  return b->older.at && b->kept && b->disk ? 0 : ENOMEM;
}

static void undo_open(burrow_env *b) {
  free(b->older.at);
  mdb_midl_free(b->kept);
  if (b->disk) burrow_disk_close(b->disk);
  if (b->hold) mdb_txn_abort(b->hold);
  if (b->lmdb) mdb_env_close(b->lmdb);
  if (b->sound) outgrow(b, (void *)b->sound, b->sound_size);
  unmap_outgrown(b);
  burrow_syncer_close(b);
  b->older.at = NULL;
  b->kept = NULL;
  b->disk = NULL;
  b->hold = NULL;
  b->lmdb = NULL;
  b->sound = NULL;
}

/* What is there can be from somebody who does not care for the disk, and may just be writing more. An empty transaction comes
   after that one, and it cannot begin before all is saved. */
static int make_safe(burrow_env *b) {
  MDB_txn *txn;
  if (atomic_load(&b->shared->syncs) == BURROW_SAFE) return 0;
  const int rc = burrow_begin_write(b, 1, &txn);
  if (rc) return rc;
  burrow_abort(txn);
  atomic_store(&b->shared->syncs, BURROW_SAFE);
  return 0;
}

int burrow_open(const char *dir, size_t most, unsigned max_dbs, unsigned max_readers, int syncs, burrow_env **out) {
  burrow_env *b = calloc(1, sizeof *b);
  if (!b || !(b->dir = strdup(dir))) { free(b); return ENOMEM; }
  b->syncs = syncs;
  b->most = most;
  b->far = ~0u; /* nobody knows yet */
  pthread_mutex_init(&b->enlarging, NULL);
  int rc = burrow_syncer_enter(b);
  size_t map = first_map(dir, most);
  if (!rc) rc = open_with(b, map, max_dbs, max_readers);
  /* not every system gives so many addresses */
  for (; rc == ENOMEM && map > SMALLEST; map /= 2, rc = open_with(b, map, max_dbs, max_readers)) undo_open(b);
  burrow_syncer_leave(b);
  if (!rc && syncs) rc = make_safe(b);
  if (!rc) burrow_syncer_adopt(b, burrow_newest(b));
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
    const int rc = burrow_disk_remove(path);
    if (rc && rc != ENOENT) return rc;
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
  int rc = stays ? 0 : settled(b); /* other databases may need the decision that lies here */
  const int over = burrow_syncer_stop(b, stays);
  if (!rc) rc = over;
  if (!rc) rc = stays ? EBUSY : delete_files(b->dir);
  close_all(b);
  return rc;
}

/* LMDB counts the states of a compact copy from 1. And it says beforehand how many pages there will be, which are fewer if a damaged table was
   left behind. The one that all others are reached from is the last one. */
static int complete(int copy) {
  MDB_meta m;
  const off_t size = lseek(copy, 0, SEEK_END);
  if (size < 0) return errno;
  if (!last_meta(copy, &m)) return EIO;
  m.mm_txnid = FIRST_STATE;
  m.mm_last_pg = (pgno_t)size / m.mm_psize - 1;
  if (m.mm_dbs[MAIN_DBI].md_root != P_INVALID) m.mm_dbs[MAIN_DBI].md_root = m.mm_last_pg;
  return write_metas(copy, &m);
}

int burrow_copy(burrow_env *b, const char *dir, int compact) {
  char path[PATH_MAX];
  MDB_txn *reader = NULL;
  burrow_look(b);
  int rc = burrow_begin_read(b, &reader); /* then there is room for the one that LMDB begins now */
  if (rc) return rc;
  rc = mdb_env_copy2(b->lmdb, dir, compact ? MDB_CP_COMPACT : 0);
  mdb_txn_abort(reader);
  if (rc) return rc;
  snprintf(path, sizeof path, "%s/data.mdb", dir);
  const int copy = open(path, O_RDWR | O_CLOEXEC);
  if (copy < 0) return errno;
  rc = compact ? complete(copy) : without_notes(b, copy);
  if (!rc) rc = burrow_disk_sync_names(dir);
  if (!rc) rc = burrow_disk_sync(copy);
  close(copy);
  return rc;
}
