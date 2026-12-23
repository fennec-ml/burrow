#include "mdb.c"

#include "leaves.h"

_Static_assert(sizeof(MDB_cursor) <= sizeof(((walk *)0)->cursor), "a walk has room for a cursor");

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

/* ---- many at once --------------------------------------------------------------------------- */

/* Looking up one key is waiting for memory, a few times over, and nothing else can go on meanwhile. So as many keys as this
   take each step together: what the next step needs of all of them is on its way when the first one comes to it. */
enum { TOGETHER = 32 };

typedef struct { MDB_page *page; int low, high; } search;

static void await(const void *p) {
  __builtin_prefetch(p);
  __builtin_prefetch((const char *)p + 64);
}

/* [high] becomes the last entry of the page that is not after the key, or [from - 1] */
static void in_page(search *s, const entry *wanted, uint32_t n, int from) {
  int open = 0;
  for (uint32_t i = 0; i < n; i++) {
    s[i].low = from;
    s[i].high = (int)NUMKEYS(s[i].page) - 1;
    if (s[i].low <= s[i].high) await(NODEPTR(s[i].page, (s[i].low + s[i].high) / 2)), open = 1;
  }
  while (open) {
    open = 0;
    for (uint32_t i = 0; i < n; i++) {
      if (s[i].low > s[i].high) continue;
      int middle = (s[i].low + s[i].high) / 2;
      if (compare(&wanted[i].key, NODEPTR(s[i].page, middle)) >= 0) s[i].low = middle + 1;
      else s[i].high = middle - 1;
      if (s[i].low <= s[i].high) await(NODEPTR(s[i].page, (s[i].low + s[i].high) / 2)), open = 1;
    }
  }
}

int find_all(MDB_txn *txn, MDB_dbi table, entry *wanted, uint32_t n) {
  MDB_cursor c;
  search s[TOGETHER];
  int rc = usable(txn, table);
  if (rc != MDB_SUCCESS) return rc;
  mdb_cursor_init(&c, txn, table, NULL);
  rc = mdb_page_search(&c, NULL, MDB_PS_ROOTONLY);
  if (rc == MDB_NOTFOUND) {
    for (uint32_t i = 0; i < n; i++) wanted[i].data = (MDB_val){ 0, NULL };
    return MDB_SUCCESS;
  }
  if (rc != MDB_SUCCESS) return rc;
  for (uint32_t m; n > 0; wanted += m, n -= m) {
    m = n < TOGETHER ? n : TOGETHER;
    for (uint32_t i = 0; i < m; i++) s[i].page = c.mc_pg[0];
    while (IS_BRANCH(s[0].page)) { /* all leaves are equally deep */
      in_page(s, wanted, m, 1);
      for (uint32_t i = 0; i < m; i++) {
        if ((rc = MDB_PAGE_GET(&c, NODEPGNO(NODEPTR(s[i].page, s[i].high)), 1, &s[i].page)) != MDB_SUCCESS) return rc;
        await(s[i].page);
      }
    }
    in_page(s, wanted, m, 0);
    for (uint32_t i = 0; i < m; i++) {
      MDB_node *node = s[i].high >= 0 ? NODEPTR(s[i].page, s[i].high) : NULL;
      if (!node || compare(&wanted[i].key, node) != 0) wanted[i].data = (MDB_val){ 0, NULL };
      else if ((rc = read_node(&c, node, &wanted[i])) != MDB_SUCCESS) return rc;
      else await(wanted[i].data.mv_data);
    }
  }
  return MDB_SUCCESS;
}
