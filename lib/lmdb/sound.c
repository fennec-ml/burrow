/* A part of lmdb.c: whether the file is as LMDB leaves it.

   LMDB takes that for granted, and so do the others here. But a disk, or another program, may have changed it, and who follows a number that is
   wrong reads where there is nothing, writes over what is behind a page, or goes round in a circle. So each page is looked at by the first one
   who comes to it after the file was opened, and [b->sound] says that it was. From then on it is only seen whether it is still a page of a tree
   with this number, for its place may have been used for something else.

   What a page cannot show by itself is found on the way. All leaves are as deep as their tree is said to be, so there is no circle on the way
   down, and who goes from one page to the one beside it is at greater keys then. That a page is in two places is not found; if LMDB notices when
   it writes, the call is given up. A byte of a key or a document that is another one is not noticed here at all. */

/* As a page of a table and as one of the free pages, where all keys are numbers of transactions. The lists there are looked at when they are
   taken. */
enum { OF_TABLES = 1, OF_FREE = 2, PER_BYTE = 4 };

/* Room for so many. Who comes to a page while there is another place for it may look at the page in vain, and that is all. */
static int make_sound(burrow_env *b, pgno_t pages) {
  const size_t size = pages / PER_BYTE + 1;
  _Atomic unsigned char *before = b->sound;
  unsigned char *more = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
  if (more == MAP_FAILED) return errno;
  if (before) {
    for (size_t k = 0; k < b->sound_size; k++) more[k] = atomic_load_explicit(&before[k], memory_order_relaxed);
    outgrow(b, (void *)before, b->sound_size);
  }
  atomic_store_explicit(&b->sound, (_Atomic unsigned char *)more, memory_order_release);
  b->sound_size = size;
  return 0;
}

/* mdb_env_cwalk copies the tables only, and does not say so */
static int kind_of(const MDB_cursor *mc) { return mc->mc_dbi == FREE_DBI && mc->mc_db ? OF_FREE : OF_TABLES; }

static inline _Atomic unsigned char *note_of(burrow_env *b, pgno_t pgno) {
  return atomic_load_explicit(&b->sound, memory_order_acquire) + pgno / PER_BYTE;
}

static inline int is_known(burrow_env *b, pgno_t pgno, int kind) {
  return atomic_load_explicit(note_of(b, pgno), memory_order_relaxed) >> pgno % PER_BYTE * 2 & kind;
}

/* It is the same whether another one does that, too. */
static void know(burrow_env *b, pgno_t pgno, int kind) {
  atomic_fetch_or_explicit(note_of(b, pgno), (unsigned char)(kind << pgno % PER_BYTE * 2), memory_order_relaxed);
}

/* These are written now. What LMDB writes is sound, and each page of a tree is one that a table can have. Only of the root of the free pages it is
   known that it is one of those: every transaction writes that. */
static void know_anew(burrow_env *b, pgno_t pgno, size_t n, const MDB_page *p) {
  const pgno_t free_ones = b->lmdb->me_txn->mt_dbs[FREE_DBI].md_root;
  const int kind = IS_OVERFLOW(p) ? 0 : pgno == free_ones ? OF_TABLES | OF_FREE : OF_TABLES;
  for (const pgno_t end = pgno + n; pgno < end; pgno++) {
    if (is_known(b, pgno, OF_TABLES | OF_FREE) == kind) continue;
    atomic_fetch_and_explicit(note_of(b, pgno), (unsigned char)~((OF_TABLES | OF_FREE) << pgno % PER_BYTE * 2), memory_order_relaxed);
    if (kind) know(b, pgno, kind);
  }
}

/* Who writes and has more pages than there is room for puts some into the file already. */
static int is_spilled(const MDB_txn *txn, pgno_t pgno) {
  for (; txn; txn = txn->mt_parent) {
    const MDB_IDL list = txn->mt_flags & MDB_TXN_RDONLY ? NULL : txn->mt_spill_pgs;
    const unsigned at = list ? mdb_midl_search(list, pgno << 1) : 0;
    if (at && at <= list[0] && list[at] == pgno << 1) return 1;
  }
  return 0;
}

/* The file can be shorter than LMDB says: what was free again at once is not written. */
static int is_there(burrow_env *b, pgno_t end) {
  struct stat s;
  if (end > atomic_load_explicit(&b->pages, memory_order_relaxed) && fstat(b->lmdb->me_fd, &s) == 0)
    atomic_store_explicit(&b->pages, (pgno_t)s.st_size / b->lmdb->me_psize, memory_order_relaxed);
  return end <= atomic_load_explicit(&b->pages, memory_order_relaxed);
}

static int damaged(MDB_txn *txn) {
  if (!(txn->mt_flags & MDB_TXN_RDONLY)) txn->mt_flags |= MDB_TXN_ERROR;
  return MDB_CORRUPTED;
}

/* ---- the entries of a page --------------------------------------------------------------------------------------------------------------- */

/* where the pages of a table are, of [end] that there are */
static int is_tree(const MDB_db *t, unsigned flags, pgno_t end) {
  if (t->md_flags != flags) return 0;
  if (t->md_root == P_INVALID) return t->md_depth == 0 && t->md_entries == 0;
  return t->md_root >= NUM_METAS && t->md_root < end && t->md_depth > 0 && t->md_depth <= CURSOR_STACK;
}

/* Pages by their numbers, the last one first, behind their count. */
static int is_list(const MDB_txn *txn, const pgno_t *list, size_t size) {
  pgno_t end = txn->mt_next_pgno;
  if (size < sizeof *list || *list >= size / sizeof *list) return 0;
  for (pgno_t k = 1; k <= *list; end = list[k++]) if (list[k] < NUM_METAS || list[k] >= end) return 0;
  return 1;
}

/* One that is changed can keep more pages than it needs. */
static int is_large_value(burrow_env *b, const MDB_node *node, pgno_t end) {
  MDB_ovpage at;
  memcpy(&at, NODEDATA(node), sizeof at);
  if (at.op_pages < OVPAGES(b->lmdb, (size_t)NODEDSZ(node)) || at.op_pages > OVPAGES(b->lmdb, (size_t)UINT32_MAX)) return 0;
  return at.op_pgno >= NUM_METAS && at.op_pgno < end && at.op_pages <= end - at.op_pgno && is_there(b, at.op_pgno + at.op_pages);
}

static int is_value(burrow_env *b, const MDB_node *node, int kind, pgno_t end) {
  MDB_db table;
  switch (node->mn_flags) {
    case 0: return kind == OF_TABLES || NODEDSZ(node) >= sizeof(pgno_t);
    case F_BIGDATA: return is_large_value(b, node, end);
    case F_SUBDATA: return NODEDSZ(node) == sizeof table && is_tree(memcpy(&table, NODEDATA(node), sizeof table), 0, end);
    default: return 0;
  }
}

static txnid_t number_in(const MDB_node *node) { txnid_t n; memcpy(&n, NODEKEY(node), sizeof n); return n; }

/* Neighbours have much in common, but seldom more than a few times eight bytes. */
static inline int in_order(const MDB_node *a, const MDB_node *b, int kind) {
  const size_t n = NODEKSZ(a), m = NODEKSZ(b), common = n < m ? n : m;
  bytes x = NODEKEY(a), y = NODEKEY(b);
  size_t k = 0;
  if (kind == OF_FREE) return number_in(a) < number_in(b);
  for (; k + 8 <= common; k += 8) {
    const uint64_t p = load_big(x + k), q = load_big(y + k);
    if (p != q) return p < q;
  }
  for (; k < common; k++) if (x[k] != y[k]) return x[k] < y[k];
  return n < m;
}

/* the first entry of a branch leads to what is before the key of the second one, and has none itself */
static int first_key(const MDB_page *p) { return IS_BRANCH(p) ? 1 : 0; }

static int is_key(MDB_env *env, const MDB_node *node, int kind) {
  return kind == OF_TABLES ? NODEKSZ(node) > 0 && NODEKSZ(node) <= env->me_maxkey : NODEKSZ(node) == sizeof(txnid_t);
}

/* The entries lie one behind the other up to the end of the page, and the pointers in its front lead to each of them once. */
static int has_entries(burrow_env *b, const MDB_page *p, int kind, pgno_t end) {
  uint64_t begins[MAX_PAGESIZE / 128];
  const size_t size = b->lmdb->me_psize - PAGEBASE, last = b->lmdb->me_nodemax;
  const unsigned n = NUMKEYS(p), first = first_key(p);
  size_t at = p->mp_upper, length;
  unsigned found = 0;
  if ((p->mp_lower | at) & 1 || p->mp_lower > at || at > size || n < first + 1) return 0;
  memset(begins, 0, size / 16 + sizeof *begins);
  for (; at + NODESIZE <= size; at += length, found++) {
    const MDB_node *node = (const MDB_node *)((const char *)p + PAGEBASE + at);
    length = NODESIZE + EVEN((size_t)NODEKSZ(node));
    if (!first) length += node->mn_flags & F_BIGDATA ? sizeof(MDB_ovpage) : EVEN((size_t)NODEDSZ(node));
    if (length > last || at + length > size) return 0;
    if (first ? NODEPGNO(node) < NUM_METAS || NODEPGNO(node) >= end : !is_value(b, node, kind, end)) return 0;
    begins[at / 128] |= 1ull << at / 2 % 64;
  }
  if (at != size || found != n) return 0;
  for (unsigned k = 0; k < n; k++) {
    at = p->mp_ptrs[k];
    if (at >= size || at & 1 || !(begins[at / 128] >> at / 2 % 64 & 1)) return 0;
    begins[at / 128] &= ~(1ull << at / 2 % 64);
    if (k < first) continue;
    if (!is_key(b->lmdb, NODEPTR(p, k), kind) || (k > first && !in_order(NODEPTR(p, k - 1), NODEPTR(p, k), kind))) return 0;
  }
  return 1;
}

/* ---- pages ------------------------------------------------------------------------------------------------------------------------------- */

/* Those that a transaction has written are in memory of its own. Who only reads has none, and must not ask: the map may be growing meanwhile. */
static inline int is_in_file(const MDB_env *env, const MDB_page *p) { return (uintptr_t)p - (uintptr_t)env->me_map < env->me_mapsize; }
static inline int is_its_own(const MDB_txn *txn, const MDB_page *p) { return !(txn->mt_flags & MDB_TXN_RDONLY) && !is_in_file(txn->mt_env, p); }

/* A transaction that writes takes a page with its own number for one that it can write to. */
static int is_older(const MDB_txn *txn, const MDB_page *p) { return p->mp_txnid < txn->mt_txnid + !!(txn->mt_flags & MDB_TXN_RDONLY); }

static inline int is_page(const MDB_page *p, pgno_t pgno) { return p->mp_pgno == pgno && (p->mp_flags == P_BRANCH || p->mp_flags == P_LEAF); }

static __attribute__((noinline)) int look_at(MDB_cursor *mc, pgno_t pgno, const MDB_page *p) {
  MDB_txn *txn = mc->mc_txn;
  burrow_env *b = txn->mt_env->me_userctx;
  const int kind = kind_of(mc);
  if (is_spilled(txn, pgno)) return MDB_SUCCESS;
  if (!is_there(b, pgno + 1) || !is_page(p, pgno) || !is_older(txn, p) || !has_entries(b, p, kind, txn->mt_next_pgno)) return damaged(txn);
  know(b, pgno, kind);
  return MDB_SUCCESS;
}

/* This transaction has written it. If a page is in two places of a damaged file, it may have been used for something else after it was given up
   in the one: then who comes from the other must not find his way going through one page twice, nor write to it if it is given up again. */
static int is_mine_to_use(const MDB_cursor *mc, const MDB_page *p, int is_root) {
  const unsigned kind = p->mp_flags & (P_BRANCH | P_LEAF | P_OVERFLOW | P_LOOSE);
  for (int level = is_root ? 0 : mc->mc_snum; level > 0; level--) if (mc->mc_pg[level - 1] == p) return 0;
  return kind == P_BRANCH || kind == P_LEAF;
}

/* Where the page is, which nobody has to wait for if it was looked at. It is this one if [is_still] says so. */
static inline int place_of_page(MDB_cursor *mc, pgno_t pgno, MDB_page **mp) {
  MDB_txn *txn = mc->mc_txn;
  MDB_env *env = txn->mt_env;
  if (txn->mt_flags & MDB_TXN_RDONLY) {
    if (pgno >= txn->mt_next_pgno) return MDB_CORRUPTED;
    *mp = (MDB_page *)(env->me_map + pgno * env->me_psize);
  } else {
    const int rc = mdb_page_get(mc, pgno, 1, mp);
    if (rc) return rc;
    if (!is_in_file(env, *mp)) return is_mine_to_use(mc, *mp, mp == mc->mc_pg) ? MDB_SUCCESS : damaged(txn);
  }
  return is_known(env->me_userctx, pgno, kind_of(mc)) ? MDB_SUCCESS : look_at(mc, pgno, *mp);
}

static inline int is_still(const MDB_cursor *mc, const MDB_page *p, pgno_t pgno) { return is_page(p, pgno) || is_its_own(mc->mc_txn, p); }

static inline int page_of_tree(MDB_cursor *mc, pgno_t pgno, MDB_page **mp) {
  const int rc = place_of_page(mc, pgno, mp);
  return rc || is_still(mc, *mp, pgno) ? rc : damaged(mc->mc_txn);
}

/* all of the first page is before all of the second */
static int are_in_order(const MDB_page *a, const MDB_page *b, int kind) {
  return in_order(NODEPTR(a, NUMKEYS(a) - 1), NODEPTR(b, first_key(b)), kind);
}

/* While LMDB changes a tree, what is beside one another need not be in order yet. It does not go far then. */
static int page_beside(MDB_cursor *mc, pgno_t pgno, int right, MDB_page **mp) {
  MDB_txn *txn = mc->mc_txn;
  const MDB_page *other = mc->mc_pg[mc->mc_snum];
  const int rc = page_of_tree(mc, pgno, mp), kind = kind_of(mc);
  if (rc) return rc;
  if (IS_LEAF(*mp) != IS_LEAF(other)) return damaged(txn);
  if (!(txn->mt_flags & MDB_TXN_RDONLY)) return MDB_SUCCESS;
  return (right ? are_in_order(other, *mp, kind) : are_in_order(*mp, other, kind)) ? MDB_SUCCESS : damaged(txn);
}

static int page_behind(MDB_cursor *mc) {
  const MDB_page *last = mc->mc_pg[mc->mc_top];
  const int rc = mdb_cursor_sibling(mc, 1);
  return rc || are_in_order(last, mc->mc_pg[mc->mc_top], OF_TABLES) ? rc : damaged(mc->mc_txn);
}

static int page_alike(MDB_cursor *mc, pgno_t pgno, MDB_page **mp) {
  const int rc = page_of_tree(mc, pgno, mp);
  return rc || IS_LEAF(*mp) == IS_LEAF(mc->mc_pg[mc->mc_top]) ? rc : damaged(mc->mc_txn);
}

static int is_leaf_reached(const MDB_cursor *mc) {
  return IS_LEAF(mc->mc_pg[mc->mc_top]) && (!mc->mc_db || mc->mc_db->md_depth == mc->mc_snum);
}

/* The entry of the value was looked at with its page, so its pages are there. This is what is in front of the value. */
static int page_of_value(MDB_cursor *mc, const MDB_ovpage *at, MDB_page **mp) {
  MDB_txn *txn = mc->mc_txn;
  const pgno_t pgno = at->op_pgno;
  const int rc = mdb_page_get(mc, pgno, (int)at->op_pages, mp);
  if (rc) return rc;
  const MDB_page *p = *mp;
  if (!IS_OVERFLOW(p) || p->mp_pgno != pgno || p->mp_pages != at->op_pages) return damaged(txn);
  return is_its_own(txn, p) || is_older(txn, p) || is_spilled(txn, pgno) ? MDB_SUCCESS : damaged(txn);
}

/* ---- what only LMDB can notice ----------------------------------------------------------------------------------------------------------- */

/* It ends the program if something is not as it has to be, as when a page is free and in use. Here one call ends, see env.h. */
static void give_up(MDB_env *env, const char *why) {
  burrow_env *b = env->me_userctx;
  if (b->watched) _longjmp(b->way_out, 1);
}

/* The cursors of LMDB were on a part of the stack that is gone. */
int burrow_given_up(MDB_txn *txn) {
  burrow_env *b = txn->mt_env->me_userctx;
  if (b->hold) burrow_pin(b->hold, 0);
  for (; txn; txn = txn->mt_parent) {
    if (txn->mt_cursors) memset(txn->mt_cursors, 0, txn->mt_numdbs * sizeof *txn->mt_cursors); /* one that reads has none */
    txn->mt_flags |= MDB_TXN_ERROR;
  }
  return BURROW_GIVEN_UP;
}

/* ---- to be rid of what is damaged -------------------------------------------------------------------------------------------------------- */

/* Which pages a damaged tree has is not known. They stay behind, and nobody uses them; a compact copy does not have them. A child is the first to
   try, for nothing may remain of what LMDB has done by then. */
int burrow_empty(MDB_txn *txn, MDB_dbi table) {
  MDB_txn *child;
  int rc = mdb_txn_begin(txn->mt_env, txn, 0, &child);
  if (rc) return rc;
  rc = BURROW_WATCHED(child, mdb_drop(child, table, 0));
  if (!rc) return burrow_commit_child(child);
  mdb_txn_abort(child);
  if (rc != MDB_CORRUPTED) return rc;
  use_table(txn, table);
  txn->mt_dbs[table] = (MDB_db){ .md_root = P_INVALID };
  txn->mt_dbflags[table] = (txn->mt_dbflags[table] & ~DB_STALE) | DB_DIRTY;
  txn->mt_flags |= MDB_TXN_DIRTY;
  return 0;
}
