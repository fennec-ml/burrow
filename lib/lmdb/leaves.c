/* a part of lmdb.c */

#include "bytes.h"
#include "leaves.h"

_Static_assert(sizeof(MDB_cursor) <= sizeof(((walk *)0)->cursor) && sizeof(MDB_cursor) <= sizeof(((finder *)0)->cursor), "there is room for a cursor");

static int usable(MDB_txn *txn, MDB_dbi table) {
  if (!TXN_DBI_EXIST(txn, table, DB_USRVALID)) return EINVAL;
  return txn->mt_flags & MDB_TXN_BLOCKED ? MDB_BAD_TXN : MDB_SUCCESS;
}

/* what is in the leaf itself */
static inline MDB_val key_of(const MDB_node *node) { return (MDB_val){ NODEKSZ(node), NODEKEY(node) }; }
static inline MDB_val data_of(const MDB_node *node) { return (MDB_val){ NODEDSZ(node), NODEDATA(node) }; }

static int read_node(MDB_cursor *c, MDB_node *node, entry *e) {
  e->key = key_of(node);
  if (F_ISSET(node->mn_flags, F_BIGDATA)) return mdb_node_read(c, node, &e->data);
  e->data = data_of(node);
  return MDB_SUCCESS;
}

/* ---- by the leaf --------------------------------------------------------------------------- */

#define Cursor(w) ((MDB_cursor *)(w)->cursor)

static uint32_t position(MDB_cursor *c, MDB_val *key) {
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
  if (w->lo.mv_size && (w->backwards || first) && compare(&w->lo, NODEPTR(leaf, 0)) > 0) w->at = position(c, &w->lo);
  if (w->hi.mv_data && (!w->backwards || first) && compare(&w->hi, NODEPTR(leaf, n - 1)) <= 0) w->end = position(c, &w->hi);
  w->more = w->backwards ? w->at == 0 : w->end == n;
}

/* the page that a node of this level leads to */
static int page_below(MDB_cursor *c, int level, uint32_t node, MDB_page **below) {
  const int rc = page_of_tree(c, NODEPGNO(NODEPTR(c->mc_pg[level], node)), below);
  if (rc != MDB_SUCCESS) return rc;
  return IS_LEAF(*below) == (level + 1 == c->mc_db->md_depth - 1) ? MDB_SUCCESS : MDB_CORRUPTED;
}

/* to the page beside the one of this level */
static inline __attribute__((always_inline)) int beside(MDB_cursor *c, int of, int backwards) {
  int level = of - 1;
  while (level >= 0 && (backwards ? c->mc_ki[level] == 0 : c->mc_ki[level] + 1u >= NUMKEYS(c->mc_pg[level]))) level--;
  if (level < 0) return MDB_NOTFOUND;
  c->mc_ki[level] += backwards ? -1 : 1;
  for (int rc; level < of; level++) {
    MDB_page *below;
    if ((rc = page_below(c, level, c->mc_ki[level], &below)) != MDB_SUCCESS) return rc;
    c->mc_pg[level + 1] = below;
    c->mc_ki[level + 1] = backwards ? NUMKEYS(below) - 1 : 0;
  }
  return MDB_SUCCESS;
}

static void await(const void *p) {
  __builtin_prefetch(p);
  __builtin_prefetch((const char *)p + 64);
}

#include "ahead.c"

/* to the leaf beside this one */
static int step(walk *w) {
  if (w->left == w->ahead.look) look_ahead(w);
  if (w->left-- == 0) return MDB_CORRUPTED;
  return beside(Cursor(w), Cursor(w)->mc_top, w->backwards);
}

/* to the next leaf, if this one is done */
static int go_on(walk *w) {
  while (w->at >= w->end && w->more) {
    int rc = step(w);
    if (rc == MDB_SUCCESS) enter(w, 0);
    else {
      w->more = 0;
      if (rc != MDB_NOTFOUND) return rc;
    }
  }
  return MDB_SUCCESS;
}

/* From the root. If all of the leaf there is before the range, the next one has to begin in it. Otherwise who goes on behind the last key that he has
   would come there again and again. */
static int begin(walk *w, MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, int backwards) {
  MDB_cursor *c = Cursor(w);
  int rc = usable(txn, table);
  if (rc != MDB_SUCCESS) return rc;
  w->lo = lo;
  w->hi = hi;
  w->backwards = backwards;
  w->at = w->end = w->more = 0;
  w->ahead = (coming){ .look = w->left - PATIENCE, .pace = PATIENCE, .leaf = w->left };
  mdb_cursor_init(c, txn, table, NULL);
  if (backwards) rc = mdb_page_search(c, &w->hi, hi.mv_data ? 0 : MDB_PS_LAST);
  else rc = mdb_page_search(c, &w->lo, lo.mv_size ? 0 : MDB_PS_FIRST);
  if (rc != MDB_SUCCESS) return rc == MDB_NOTFOUND ? MDB_SUCCESS : rc;
  enter(w, 1);
  if (w->at < w->end || !w->more) return MDB_SUCCESS;
  if ((rc = go_on(w)) != MDB_SUCCESS || w->at >= w->end) return rc;
  const MDB_page *leaf = c->mc_pg[c->mc_top];
  const int is_in = backwards ? compare(&hi, NODEPTR(leaf, NUMKEYS(leaf) - 1)) > 0 : compare(&lo, NODEPTR(leaf, 0)) <= 0;
  return is_in ? MDB_SUCCESS : MDB_CORRUPTED;
}

/* A way comes to a leaf by a step or from the root, and each time to one that is farther on. */
int walk_start(walk *w, MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, int backwards) {
  w->left = 2 * txn->mt_next_pgno;
  return begin(w, txn, table, lo, hi, backwards);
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
  MDB_cursor *c = Cursor(w);
  const MDB_page *last = c->mc_pg[c->mc_top];
  int rc = go_on(w);
  *n = 0;
  if (rc != MDB_SUCCESS || w->at >= w->end) return rc;
  MDB_page *leaf = c->mc_pg[c->mc_top];
  if (leaf != last && !(w->backwards ? are_in_order(leaf, last, OF_TABLES) : are_in_order(last, leaf, OF_TABLES))) return MDB_CORRUPTED;
  const uint32_t many = taken(w, room), passed = w->backwards ? NUMKEYS(leaf) - w->end - many : w->at - many;
  unsigned flags = 0;
  for (uint32_t i = 0; i < many; i++) {
    const MDB_node *node = node_after(w, leaf, passed + i);
    into[i].key = key_of(node);
    into[i].data = data_of(node);
    flags |= node->mn_flags;
  }
  if (F_ISSET(flags, F_BIGDATA) && (rc = read_large(w, leaf, passed, passed + many, into)) != MDB_SUCCESS) return rc;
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
      uint32_t to = position(c, &key);
      if (w->backwards && to < w->end) w->end = to;
      if (!w->backwards && to > w->at) w->at = to;
      *far = left - (w->end - w->at) >= 8;
      return MDB_SUCCESS;
    }
  }
  w->at = w->end;
  if (!w->more) return MDB_SUCCESS;
  if (w->left-- == 0) return MDB_CORRUPTED;
  return w->backwards ? begin(w, c->mc_txn, c->mc_dbi, w->lo, key, 1) : begin(w, c->mc_txn, c->mc_dbi, key, w->hi, 0);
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
  if (end == 0) position(c, key);
  else c->mc_ki[c->mc_top] = end == MDB_PS_LAST ? NUMKEYS(c->mc_pg[c->mc_top]) : 0;
  return MDB_SUCCESS;
}

/* Two ways down the tree, and on each level how far they are from one another. The pages between them are not looked at: they are
   taken for the average of their level, which is known. So it is exact as long as there are none between them. */
static size_t distance(const MDB_cursor *from, const MDB_cursor *to) {
  const MDB_db *all = from->mc_db;
  double pages = 1, above = 0, far = 0; /* pages of this level, and of those above it */
  for (int i = 0, leaf = from->mc_top; i <= leaf; i++) {
    const MDB_page *a = from->mc_pg[i], *b = to->mc_pg[i];
    above += pages;
    double below = i == leaf ? all->md_entries : i == leaf - 1 ? all->md_leaf_pages : i == leaf - 2 ? all->md_branch_pages - above
                 : pages * (NUMKEYS(a) + NUMKEYS(b)) / 2;
    double inside = far > 1 && pages > 2 ? (far - 1) * (below - NUMKEYS(a) - NUMKEYS(b)) / (pages - 2) : 0;
    far = a == b ? (double)to->mc_ki[i] - from->mc_ki[i] : NUMKEYS(a) - from->mc_ki[i] + inside + to->mc_ki[i];
    if (far < 0) return 0;
    pages = below;
  }
  return (size_t)(far + 0.5);
}

/* As a rule a range ends in the leaf where it begins, and one way is enough. */
static int ends(MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, MDB_cursor *from, MDB_cursor *to) {
  int rc = usable(txn, table);
  if (rc != MDB_SUCCESS) return rc;
  mdb_cursor_init(from, txn, table, NULL);
  if ((rc = descend(from, &lo, lo.mv_size ? 0 : MDB_PS_FIRST)) != MDB_SUCCESS) return rc;
  MDB_page *leaf = from->mc_pg[from->mc_top];
  if (hi.mv_data && NUMKEYS(leaf) && compare(&hi, NODEPTR(leaf, NUMKEYS(leaf) - 1)) <= 0) {
    *to = *from;
    position(to, &hi);
    return MDB_SUCCESS;
  }
  mdb_cursor_init(to, txn, table, NULL);
  return descend(to, &hi, hi.mv_data ? 0 : MDB_PS_LAST);
}

int walk_estimate(MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, size_t *n) {
  MDB_cursor from, to;
  int rc = ends(txn, table, lo, hi, &from, &to);
  *n = rc == MDB_SUCCESS ? distance(&from, &to) : 0;
  return rc == MDB_NOTFOUND ? MDB_SUCCESS : rc;
}

/* To about this part of the entries between two places. What is below a few nodes is as much as their pages have, and below many it is taken for
   the same. */
static int go_between(MDB_cursor *c, const MDB_cursor *from, const MDB_cursor *to, double part) {
  enum { FEW = 8 };
  const int leaf = from->mc_top;
  int first = 1, last = 1, rc; /* whether the page is that of the one place, or of the other */
  *c = *from;
  for (int i = 0;; i++) {
    c->mc_top = i;
    c->mc_snum = i + 1;
    MDB_page *below;
    const uint32_t a = first ? from->mc_ki[i] : 0, b = last ? to->mc_ki[i] + (i < leaf) : NUMKEYS(c->mc_pg[i]), n = b > a ? b - a : 1;
    double sizes[FEW], all = 0;
    const int is_weighed = i < leaf && n <= FEW;
    for (uint32_t k = 0; is_weighed && k < n; k++) {
      if ((rc = page_below(c, i, a + k, &below)) != MDB_SUCCESS) return rc;
      const double end = last && k == n - 1 ? to->mc_ki[i + 1] + (i + 1 < leaf) : NUMKEYS(below), at = first && k == 0 ? from->mc_ki[i + 1] : 0;
      all += sizes[k] = end > at ? end - at : 0;
    }
    uint32_t k = 0;
    if (is_weighed) {
      for (part *= all; k + 1 < n && part >= sizes[k]; k++) part -= sizes[k];
      part = sizes[k] > part ? part / sizes[k] : 0;
    } else {
      part *= n;
      k = part < n ? (uint32_t)part : n - 1;
      part -= k;
    }
    c->mc_ki[i] = a + k;
    if (i == leaf) return MDB_SUCCESS;
    first = first && k == 0;
    last = last && a + k == to->mc_ki[i];
    if ((rc = page_below(c, i, a + k, &below)) != MDB_SUCCESS) return rc;
    c->mc_pg[i + 1] = below;
  }
}

int walk_spread(MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, int backwards, walk *ways, uint32_t n, size_t *all) {
  MDB_cursor from, to;
  int rc = ends(txn, table, lo, hi, &from, &to);
  *all = rc == MDB_SUCCESS ? distance(&from, &to) : 0;
  if (rc != MDB_SUCCESS || *all == 0) return rc == MDB_NOTFOUND ? MDB_SUCCESS : rc;
  if ((rc = walk_start(&ways[0], txn, table, lo, hi, backwards)) != MDB_SUCCESS) return rc;
  for (uint32_t i = 1; i < n; i++) {
    walk *w = &ways[i];
    MDB_cursor *c = Cursor(w);
    w->more = 0;
    if ((rc = go_between(c, &from, &to, (double)(backwards ? n - i : i) / n)) != MDB_SUCCESS) return rc;
    const uint32_t here = c->mc_ki[c->mc_top];
    w->lo = lo;
    w->hi = hi;
    w->backwards = backwards;
    w->left = ways[0].left;
    w->ahead = ways[0].ahead;
    enter(w, 1);
    if (backwards && here + 1 < w->end) w->end = here + 1;
    if (!backwards && here > w->at) w->at = here;
  }
  return MDB_SUCCESS;
}

/* ---- one range for several threads -------------------------------------------------------- */

/* the first key of the page to which the way leads at this level: a branch above has it, unless there is nothing before it */
static MDB_node *key_before(const MDB_cursor *c, int level) {
  while (level >= 0 && c->mc_ki[level] == 0) level--;
  return level < 0 ? NULL : NODEPTR(c->mc_pg[level], c->mc_ki[level]);
}

static int leapt(walk *w, const MDB_node *node, MDB_val *key) {
  if (node && (w->backwards ? !w->lo.mv_size || compare(&w->lo, node) < 0 : !w->hi.mv_data || compare(&w->hi, node) > 0)) *key = key_of(node);
  else w->at = w->end = w->more = 0;
  return MDB_SUCCESS;
}

/* Of the next few branches behind the one of this level those that no twig has had. A way that leaps has no leaves on their way: it counts these there. */
static twig branches_behind(walk *w, int level) {
  const MDB_cursor *c = Cursor(w);
  const uint32_t n = least(nodes_behind(w, c, level), BRANCHES), known = least(w->ahead.leaves, n);
  w->ahead.leaves = n;
  return (twig){ c->mc_pg[level], w->backwards ? c->mc_ki[level] - n : c->mc_ki[level] + 1u + known, n - known };
}

/* Never farther than to the end of a branch, whose nodes lie side by side. */
int walk_leap(walk *w, uint32_t leaves, MDB_val *key, twig over[2]) {
  MDB_cursor *c = Cursor(w);
  const int above = c->mc_top - 1;
  *key = (MDB_val){ 0, NULL };
  over[0] = over[1] = (twig){ NULL, 0, 0 };
  if (walk_is_over(w) || above < 0) return leapt(w, NULL, key);
  const uint32_t at = c->mc_ki[above], n = least(leaves, nodes_behind(w, c, above) + 1), first = w->backwards ? at + 1 - n : at;
  const int is_last = n == nodes_behind(w, c, above) + 1; /* of this branch */
  int rc = MDB_SUCCESS;
  over[0] = (twig){ c->mc_pg[above], first, n };
  if (above > 0) over[1] = branches_behind(w, above - 1);
  if (is_last && w->ahead.leaves > 0) w->ahead.leaves--;
  if (w->backwards) {
    c->mc_ki[above] = first;
    leapt(w, key_before(c, above), key);
    if (!key->mv_data) return MDB_SUCCESS;
    if (!is_last) c->mc_ki[above]--;
    else rc = beside(c, above, 1);
    return rc == MDB_NOTFOUND ? MDB_CORRUPTED : rc;
  }
  if (is_last) rc = beside(c, above, 0);
  else c->mc_ki[above] = at + n;
  if (rc == MDB_NOTFOUND) return leapt(w, NULL, key);
  return rc == MDB_SUCCESS ? leapt(w, key_before(c, above), key) : rc;
}

int walk_ready(MDB_txn *txn, MDB_dbi table, size_t entries, uint32_t *leaves) {
  MDB_cursor c;
  int rc = usable(txn, table);
  *leaves = 1;
  if (rc != MDB_SUCCESS) return rc;
  if (!(txn->mt_flags & MDB_TXN_RDONLY)) return MDB_INCOMPATIBLE;
  mdb_cursor_init(&c, txn, table, NULL);
  rc = mdb_page_search(&c, NULL, MDB_PS_ROOTONLY);
  if (rc != MDB_SUCCESS) return rc == MDB_NOTFOUND ? MDB_SUCCESS : rc;
  const double each = (double)c.mc_db->md_leaf_pages / c.mc_db->md_entries * entries;
  *leaves = each < 1 ? 1 : each < UINT16_MAX ? (uint32_t)each : UINT16_MAX;
  return MDB_SUCCESS;
}

int walk_is_over(const walk *w) { return w->at >= w->end && !w->more; }

size_t walk_between(const walk *start, const walk *w) {
  const MDB_cursor *c = Cursor(start), *d = Cursor(w);
  const uint32_t was = w->backwards ? start->end : start->at, is = w->backwards ? w->end : w->at;
  if (c->mc_pg[c->mc_top] == d->mc_pg[d->mc_top]) return w->backwards ? was - is : is - was;
  MDB_cursor from = *c, to = *d;
  from.mc_ki[from.mc_top] = was;
  to.mc_ki[to.mc_top] = is;
  return w->backwards ? distance(&to, &from) : distance(&from, &to);
}

/* ---- many at once --------------------------------------------------------------------------- */

/* Looking up one key is waiting for memory, a few times over, and nothing else can go on meanwhile. So many keys take each step
   at the same time: what the next step needs of all of them is on its way when the first one comes to it. */

/* The entry looked for is among the [among] from [at] on. [first] and [last] are the ends of the key, eight bytes each. */
typedef struct { MDB_page *page; pgno_t number; uint32_t at, among; uint64_t first, last; } search;

static void touch(const MDB_page *p) { (void)*(volatile const uint16_t *)&p->mp_flags; }

/* Whether the node is not after the key. Most keys are of 8 to 16 bytes, and then there is no branch that could be guessed
   wrong, which it would be every other time. */
static inline uint32_t reached(const search *s, const MDB_val *key, const MDB_node *node) {
  size_t n = key->mv_size;
  if (n != NODEKSZ(node) || n < 8 || n > 16) return compare(key, node) >= 0;
  uint64_t first = load_big(NODEKEY(node)), last = load_big((bytes)NODEKEY(node) + n - 8);
  return (s->first > first) | ((s->first == first) & (s->last >= last));
}

/* [at] becomes the last entry of the page that is not after the key, or the first one if all are */
static int in_page(const MDB_cursor *c, search *s, const entry *wanted, uint32_t n, int leaves) {
  uint32_t most = 0;
  for (uint32_t i = 0; i < n; i++) {
    if (IS_LEAF(s[i].page) != leaves || !is_still(c, s[i].page, s[i].number)) return MDB_CORRUPTED;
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
  return MDB_SUCCESS;
}

/* A look keeps the processor from going ahead, which would be a tenth of all it does if it came each time. So it comes less and less often as long as
   everything is in memory. */
static int is_time_to_look(finder *f) {
  enum { SELDOM = 31 };
  if (f->trusts > 0) { f->trusts--; return 0; }
  f->trusts = f->pace = f->pace < SELDOM ? 2 * f->pace + 1 : SELDOM;
  return 1;
}

/* To the pages that were found, so high above the leaves. */
static int go_down(finder *f, search *s, uint32_t n, int height) {
  MDB_cursor *c = Cursor(f);
  const MDB_env *env = c->mc_txn->mt_env;
  const int far = n > 1 && is_far(env, height), looks = !far && height == LEAVES && n >= 8 && is_time_to_look(f);
  const trust there = looks ? trusted(n) : (trust){ 0, 0 };
  stretch pages[MOST_TOGETHER];
  if (far) f->trusts = f->pace = 0;
  for (uint32_t i = 0; i < n; i++) s[i].number = NODEPGNO(NODEPTR(s[i].page, s[i].at));
  if (far || looks) for (uint32_t i = 0; i < n; i++) pages[i] = (stretch){ s[i].number, 1 };
  if (far) bring(env, height, pages, n);
  for (uint32_t i = 0; i < n; i++) {
    if (looks && i == there.first) judge(env, there, pages + i, n - i);
    const int rc = place_of_page(c, s[i].number, &s[i].page);
    if (rc != MDB_SUCCESS) return rc;
    if (looks && i < there.first) touch(s[i].page);
    else await(s[i].page);
  }
  return MDB_SUCCESS;
}

/* Their documents, or no place for one that is not there. The key is from now on the one beside the document, for where it came from can change as soon
   as somebody writes. */
static int read_found(MDB_cursor *c, const search *s, entry *wanted, uint32_t n) {
  const MDB_env *env = c->mc_txn->mt_env;
  values v;
  v.n = v.pages = 0;
  for (uint32_t i = 0; i < n; i++) {
    MDB_node *node = NODEPTR(s[i].page, s[i].at);
    wanted[i].data = (MDB_val){ 0, NULL };
    if (compare(&wanted[i].key, node) != 0) continue;
    wanted[i].key = key_of(node);
    if (F_ISSET(node->mn_flags, F_BIGDATA)) add_value(env, &v, node, &wanted[i].data);
    else await((wanted[i].data = data_of(node)).mv_data);
  }
  if (v.n == 0) return MDB_SUCCESS;
  if (is_far(env, VALUES)) bring(env, VALUES, v.at, v.n);
  return read_values(c, &v);
}

static int look_up(finder *f, entry *wanted, uint32_t n) {
  MDB_cursor *c = Cursor(f);
  search s[MOST_TOGETHER];
  int rc;
  for (uint32_t i = 0; i < n; i++) {
    const MDB_val *key = &wanted[i].key;
    s[i].page = c->mc_pg[0];
    s[i].number = c->mc_db->md_root;
    if (key->mv_size >= 8) s[i].first = load_big(key->mv_data), s[i].last = load_big((bytes)key->mv_data + key->mv_size - 8);
  }
  for (int height = c->mc_db->md_depth - 1; height-- > 0;) { /* the first entry of a branch has no key, and is before all */
    if ((rc = in_page(c, s, wanted, n, 0)) != MDB_SUCCESS) return rc;
    if ((rc = go_down(f, s, n, height)) != MDB_SUCCESS) return rc;
  }
  if ((rc = in_page(c, s, wanted, n, 1)) != MDB_SUCCESS || (rc = read_found(c, s, wanted, n)) != MDB_SUCCESS) return rc;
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
  const uint32_t most = so_many_together(txn);
  for (uint32_t m = 1; n > 0 && rc == MDB_SUCCESS; wanted += m, n -= m)
    if (is_beside(f, &wanted->key)) {
      rc = read_node(Cursor(f), NODEPTR((MDB_page *)f->leaf, f->at), wanted);
      f->row++;
      m = 1;
    } else {
      m = f->row >= 8 ? 1 : n < most ? n : most;
      f->row = 0;
      rc = look_up(f, wanted, m);
    }
  return rc;
}
