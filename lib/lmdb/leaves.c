/* a part of lmdb.c */

#include "leaves.h"

_Static_assert(sizeof(MDB_cursor) <= sizeof(((walk *)0)->cursor) && sizeof(MDB_cursor) <= sizeof(((finder *)0)->cursor), "there is room for a cursor");

static int usable(MDB_txn *txn, MDB_dbi table) {
  if (!TXN_DBI_EXIST(txn, table, DB_USRVALID)) return EINVAL;
  return txn->mt_flags & MDB_TXN_BLOCKED ? MDB_BAD_TXN : MDB_SUCCESS;
}

static uint64_t first_bytes(const char *p) {
  uint64_t n;
  memcpy(&n, p, 8);
#if __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
  return n;
#else
  return __builtin_bswap64(n);
#endif
}

/* As LMDB compares them. Few keys are longer than 16 bytes, and those are looked at by eight. */
static inline int compare(const MDB_val *key, const MDB_node *node) {
  size_t n = key->mv_size, m = NODEKSZ(node);
  const char *a = key->mv_data, *b = NODEKEY(node);
  if (n >= 8 && m >= 8) {
    uint64_t x = first_bytes(a), y = first_bytes(b);
    if (x == y && n == m && n <= 16) x = first_bytes(a + n - 8), y = first_bytes(b + n - 8);
    if (x != y || (n == m && n <= 16)) return (x > y) - (x < y);
  }
  int c = memcmp(a, b, n < m ? n : m);
  return c ? c : (n > m) - (n < m);
}

static int read_node(MDB_cursor *c, MDB_node *node, entry *e) {
  e->key = (MDB_val){ NODEKSZ(node), NODEKEY(node) };
  if (F_ISSET(node->mn_flags, F_BIGDATA)) return mdb_node_read(c, node, &e->data);
  e->data = (MDB_val){ NODEDSZ(node), NODEDATA(node) };
  return MDB_SUCCESS;
}

/* ---- by the leaf --------------------------------------------------------------------------- */

#define Cursor(w) ((MDB_cursor *)(w)->cursor)

static uint32_t place(MDB_cursor *c, MDB_val *key) {
  mdb_node_search(c, key, NULL);
  return c->mc_ki[c->mc_top];
}

/* What of this leaf is in the range. The way begins in the first leaf, and can end in any. */
static void enter(walk *w, int first) {
  MDB_cursor *c = Cursor(w);
  MDB_page *leaf = c->mc_pg[c->mc_top];
  uint32_t n = NUMKEYS(leaf);
  w->at = 0;
  w->end = n;
  if (n == 0) return;
  if (w->lo.mv_size && (w->backwards || first) && compare(&w->lo, NODEPTR(leaf, 0)) > 0) w->at = place(c, &w->lo);
  if (w->hi.mv_data && (!w->backwards || first) && compare(&w->hi, NODEPTR(leaf, n - 1)) <= 0) w->end = place(c, &w->hi);
  w->more = w->backwards ? w->at == 0 : w->end == n;
}

int walk_start(walk *w, MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, int backwards) {
  int rc = usable(txn, table);
  if (rc != MDB_SUCCESS) return rc;
  w->lo = lo;
  w->hi = hi;
  w->backwards = backwards;
  w->at = w->end = w->more = 0;
  mdb_cursor_init(Cursor(w), txn, table, NULL);
  if (backwards) rc = mdb_page_search(Cursor(w), &w->hi, hi.mv_data ? 0 : MDB_PS_LAST);
  else rc = mdb_page_search(Cursor(w), &w->lo, lo.mv_size ? 0 : MDB_PS_FIRST);
  if (rc == MDB_SUCCESS) enter(w, 1);
  return rc == MDB_NOTFOUND ? MDB_SUCCESS : rc;
}

/* to the next leaf, if this one is done */
static int go_on(walk *w) {
  while (w->at >= w->end && w->more) {
    int rc = mdb_cursor_sibling(Cursor(w), !w->backwards);
    if (rc == MDB_SUCCESS) enter(w, 0);
    else {
      w->more = 0;
      if (rc != MDB_NOTFOUND) return rc;
    }
  }
  return MDB_SUCCESS;
}

/* so many of what is left of the leaf */
static uint32_t taken(walk *w, size_t most) {
  uint32_t n = w->at < w->end ? w->end - w->at : 0;
  if (n > most) n = (uint32_t)most;
  if (w->backwards) w->end -= n;
  else w->at += n;
  return n;
}

int walk_next(walk *w, entry *into, uint32_t room, uint32_t *n) {
  int rc = go_on(w);
  *n = 0;
  if (rc != MDB_SUCCESS || w->at >= w->end) return rc;
  MDB_cursor *c = Cursor(w);
  MDB_page *leaf = c->mc_pg[c->mc_top];
  uint32_t many = taken(w, room), from = w->backwards ? w->end + many - 1 : w->at - many;
  for (uint32_t i = 0; i < many; i++)
    if ((rc = read_node(c, NODEPTR(leaf, w->backwards ? from - i : from + i), &into[i])) != MDB_SUCCESS) return rc;
  *n = many;
  return MDB_SUCCESS;
}

int walk_skip(walk *w, size_t most, size_t *passed) {
  int rc = MDB_SUCCESS;
  *passed = 0;
  while (*passed < most && (rc = go_on(w)) == MDB_SUCCESS && w->at < w->end) *passed += taken(w, most - *passed);
  return rc;
}

/* If it is not in this leaf, the way begins anew at the root, which is as short as any. */
int walk_to(walk *w, MDB_val key, int *far) {
  MDB_cursor *c = Cursor(w);
  MDB_page *leaf = c->mc_pg[c->mc_top];
  uint32_t left = w->end - w->at;
  *far = 1;
  if (w->at < w->end) {
    int here = w->backwards ? compare(&key, NODEPTR(leaf, w->at)) > 0 : compare(&key, NODEPTR(leaf, w->end - 1)) <= 0;
    if (here) {
      uint32_t to = place(c, &key);
      if (w->backwards && to < w->end) w->end = to;
      if (!w->backwards && to > w->at) w->at = to;
      *far = left - (w->end - w->at) >= 8;
      return MDB_SUCCESS;
    }
  }
  w->at = w->end;
  if (!w->more) return MDB_SUCCESS;
  return w->backwards ? walk_start(w, c->mc_txn, c->mc_dbi, w->lo, key, 1) : walk_start(w, c->mc_txn, c->mc_dbi, key, w->hi, 0);
}

int walk_around(const walk *w, entry *first, entry *last) {
  MDB_cursor *c = Cursor(w);
  if (!(c->mc_flags & C_INITIALIZED) || NUMKEYS(c->mc_pg[c->mc_top]) == 0) return 0;
  MDB_page *leaf = c->mc_pg[c->mc_top];
  return read_node(c, NODEPTR(leaf, 0), first) == MDB_SUCCESS && read_node(c, NODEPTR(leaf, NUMKEYS(leaf) - 1), last) == MDB_SUCCESS;
}

/* To the first entry that is not before the key, or without a key to one of the ends of the table. */
static int descend(MDB_cursor *c, MDB_val *key, int end) {
  int rc = mdb_page_search(c, key, end);
  if (rc != MDB_SUCCESS) return rc;
  if (end == 0) place(c, key);
  else c->mc_ki[c->mc_top] = end == MDB_PS_LAST ? NUMKEYS(c->mc_pg[c->mc_top]) : 0;
  return MDB_SUCCESS;
}

/* Two ways down the tree, and on each level how far they are from one another. The pages between them are not looked at: they are
   taken for the average of their level, which is known. So it is exact as long as there are none between them. */
int walk_estimate(MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, size_t *n) {
  MDB_cursor from, to;
  int rc = usable(txn, table);
  *n = 0;
  if (rc != MDB_SUCCESS) return rc;
  mdb_cursor_init(&from, txn, table, NULL);
  mdb_cursor_init(&to, txn, table, NULL);
  if ((rc = descend(&from, &lo, lo.mv_size ? 0 : MDB_PS_FIRST)) == MDB_SUCCESS) rc = descend(&to, &hi, hi.mv_data ? 0 : MDB_PS_LAST);
  if (rc != MDB_SUCCESS) return rc == MDB_NOTFOUND ? MDB_SUCCESS : rc;
  MDB_db *all = &txn->mt_dbs[table];
  double pages = 1, above = 0, far = 0; /* pages of this level, and of those above it */
  for (int i = 0, leaf = from.mc_top; i <= leaf; i++) {
    MDB_page *a = from.mc_pg[i], *b = to.mc_pg[i];
    above += pages;
    double below = i == leaf ? all->md_entries : i == leaf - 1 ? all->md_leaf_pages : i == leaf - 2 ? all->md_branch_pages - above
                 : pages * (NUMKEYS(a) + NUMKEYS(b)) / 2;
    double between = far > 1 && pages > 2 ? (far - 1) * (below - NUMKEYS(a) - NUMKEYS(b)) / (pages - 2) : 0;
    far = a == b ? (double)to.mc_ki[i] - from.mc_ki[i] : NUMKEYS(a) - from.mc_ki[i] + between + to.mc_ki[i];
    if (far < 0) return MDB_SUCCESS;
    pages = below;
  }
  *n = (size_t)(far + 0.5);
  return MDB_SUCCESS;
}

/* ---- many at once --------------------------------------------------------------------------- */

/* Looking up one key is waiting for memory, a few times over, and nothing else can go on meanwhile. So as many keys as this
   take each step together: what the next step needs of all of them is on its way when the first one comes to it. */
enum { TOGETHER = 32 };

/* The entry looked for is among the [among] from [at] on. [first] and [last] are the ends of the key, eight bytes each. */
typedef struct { MDB_page *page; uint32_t at, among; uint64_t first, last; } search;

static void await(const void *p) {
  __builtin_prefetch(p);
  __builtin_prefetch((const char *)p + 64);
}

/* Whether the node is not after the key. Most keys are of 8 to 16 bytes, and then there is no branch that could be guessed
   wrong, which it would be every other time. */
static inline uint32_t reached(const search *s, const MDB_val *key, const MDB_node *node) {
  size_t n = key->mv_size;
  if (n != NODEKSZ(node) || n < 8 || n > 16) return compare(key, node) >= 0;
  uint64_t first = first_bytes(NODEKEY(node)), last = first_bytes((char *)NODEKEY(node) + n - 8);
  return (s->first > first) | ((s->first == first) & (s->last >= last));
}

/* [at] becomes the last entry of the page that is not after the key, or the first one if all are */
static void in_page(search *s, const entry *wanted, uint32_t n) {
  uint32_t most = 0;
  for (uint32_t i = 0; i < n; i++) {
    s[i].at = 0;
    s[i].among = NUMKEYS(s[i].page);
    if (s[i].among > most) most = s[i].among;
    if (s[i].among > 1) await(NODEPTR(s[i].page, s[i].among / 2));
  }
  for (; most > 1; most -= most / 2)
    for (uint32_t i = 0; i < n; i++) {
      uint32_t half = s[i].among / 2;
      if (half == 0) continue;
      s[i].at += half & -reached(&s[i], &wanted[i].key, NODEPTR(s[i].page, s[i].at + half));
      s[i].among -= half;
      if (s[i].among > 1) await(NODEPTR(s[i].page, s[i].at + s[i].among / 2));
    }
}

static int look_up(finder *f, entry *wanted, uint32_t n) {
  MDB_cursor *c = Cursor(f);
  search s[TOGETHER];
  int rc;
  for (uint32_t i = 0; i < n; i++) {
    const MDB_val *key = &wanted[i].key;
    s[i].page = c->mc_pg[0];
    if (key->mv_size >= 8) s[i].first = first_bytes(key->mv_data), s[i].last = first_bytes((char *)key->mv_data + key->mv_size - 8);
  }
  while (IS_BRANCH(s[0].page)) { /* all leaves are equally deep; the first entry of a branch has no key, and is before all */
    in_page(s, wanted, n);
    for (uint32_t i = 0; i < n; i++) {
      if ((rc = MDB_PAGE_GET(c, NODEPGNO(NODEPTR(s[i].page, s[i].at)), 1, &s[i].page)) != MDB_SUCCESS) return rc;
      await(s[i].page);
    }
  }
  in_page(s, wanted, n);
  for (uint32_t i = 0; i < n; i++) {
    MDB_node *node = NUMKEYS(s[i].page) ? NODEPTR(s[i].page, s[i].at) : NULL;
    if (!node || compare(&wanted[i].key, node) != 0) wanted[i].data = (MDB_val){ 0, NULL };
    else if ((rc = read_node(c, node, &wanted[i])) != MDB_SUCCESS) return rc;
    else await(wanted[i].data.mv_data);
  }
  f->leaf = s[n - 1].page;
  f->at = s[n - 1].at;
  return MDB_SUCCESS;
}

/* Whether it is beside the last one: on the side where the one before was, or on the other. */
static int is_beside(finder *f, const MDB_val *key) {
  MDB_page *leaf = f->leaf;
  for (int i = 0; leaf && i < 2; i++, f->step = -f->step) {
    uint32_t at = f->at + f->step;
    if (at < NUMKEYS(leaf) && compare(key, NODEPTR(leaf, at)) == 0) { f->at = at; return 1; }
  }
  return 0;
}

static int find_start(finder *f, MDB_txn *txn, MDB_dbi table) {
  int rc = usable(txn, table);
  if (rc != MDB_SUCCESS) return rc;
  mdb_cursor_init(Cursor(f), txn, table, NULL);
  f->leaf = NULL;
  f->step = 1;
  return mdb_page_search(Cursor(f), NULL, MDB_PS_ROOTONLY);
}

/* Behind a row of neighbours, which ends where a leaf does, only one is looked up, for it can be the first of another row. */
int find_all(finder *f, MDB_txn *txn, MDB_dbi table, entry *wanted, uint32_t n) {
  int rc = Cursor(f)->mc_snum ? MDB_SUCCESS : find_start(f, txn, table);
  if (rc == MDB_NOTFOUND) {
    for (uint32_t i = 0; i < n; i++) wanted[i].data = (MDB_val){ 0, NULL };
    return MDB_SUCCESS;
  }
  for (uint32_t m = 1; n > 0 && rc == MDB_SUCCESS; wanted += m, n -= m)
    if (is_beside(f, &wanted->key)) {
      rc = read_node(Cursor(f), NODEPTR((MDB_page *)f->leaf, f->at), wanted);
      f->row++;
      m = 1;
    } else {
      m = f->row >= 8 ? 1 : n < TOGETHER ? n : TOGETHER;
      f->row = 0;
      rc = look_up(f, wanted, m);
    }
  return rc;
}
