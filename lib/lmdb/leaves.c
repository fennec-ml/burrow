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

static inline MDB_page *leaf_of(const walk *w) { return Cursor(w)->mc_pg[Cursor(w)->mc_top]; }

/* the ends of the range as this way comes to them, and whether nothing that is there is before the one, or behind the other */
static inline const sought *beginning(const walk *w) { return w->backwards ? &w->hi : &w->lo; }
static inline const sought *ending(const walk *w) { return w->backwards ? &w->lo : &w->hi; }
static inline int begins_with_all(const walk *w) { return w->backwards ? !w->hi.key.mv_data : !w->lo.key.mv_size; }
static inline int ends_with_all(const walk *w) { return w->backwards ? !w->lo.key.mv_size : !w->hi.key.mv_data; }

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

/* A key on its way through a page, or down a tree. What comes between two others begins with what these have in common. So nobody looks again at what the key
   has in common with the last one that was found to be before it, and with the first one that was not. */
typedef struct {
  const MDB_val *key;
  uint64_t eight;                 /* of its bytes, behind those that are alike */
  uint32_t alike, before, behind; /* multiples of eight: how many are in both neighbours, and in each of them */
} seek;

static inline seek seek_for(const sought *key) { return (seek){ &key->key, key->eight, 0, 0, 0 }; }

static __attribute__((noinline)) int look_farther(seek *s, const MDB_node *node, int or_there) {
  uint32_t alike = s->alike;
  const int is_before = compare_from(s->key, node, &alike) + or_there > 0;
  if (is_before) s->before = alike;
  else s->behind = alike;
  alike = least(s->before, s->behind);
  if (alike > s->alike) s->eight = eight_behind(s->key->mv_data, (uint32_t)s->key->mv_size, alike);
  s->alike = alike;
  return is_before;
}

/* Whether the node is before the key, or also if it is there. It has to be between those that were looked at. */
static inline int is_before(seek *s, const MDB_node *node, int or_there) {
  const uint64_t other = eight_of(node, s->alike);
  return s->eight != other ? s->eight > other : look_farther(s, node, or_there);
}

/* The last one of these nodes that is before the key. If there is none it is the first one, at which nobody looks. No branch here could be guessed wrong,
   which it would be every other time. */
static inline uint32_t last_before(seek *s, const MDB_page *p, uint32_t at, uint32_t n, int or_there) {
  for (uint32_t half; (half = n / 2) > 0; n -= half) at += half & -(uint32_t)is_before(s, NODEPTR(p, at + half), or_there);
  return at;
}

/* Whether the way is past the key when it comes to this node: there begins what begins with the key, and there ends what ends with it. */
static inline int is_past(const walk *w, const sought *key, const MDB_node *node) { return w->backwards ? order(key, node) > 0 : order(key, node) <= 0; }

/* The same for the one behind so many others of this leaf. */
static inline int comes_past(const walk *w, const MDB_page *leaf, seek *key, uint32_t passed) {
  return is_before(key, node_after(w, leaf, passed), 0) == w->backwards;
}

/* behind how many of them that is, [from] or more and [until] or fewer */
static uint32_t first_past(const walk *w, const MDB_page *leaf, seek *key, uint32_t from, uint32_t until) {
  for (uint32_t half, n = until - from + 1; (half = n / 2) > 0; n -= half) from += half & -(uint32_t)!comes_past(w, leaf, key, from + half - 1);
  return from;
}

/* It is likely to be near, and then one look leaves only a few of them. */
static inline void look_near(const walk *w, const MDB_page *leaf, seek *key, uint32_t *from, uint32_t *until) {
  enum { NEAR = 3 };
  const uint32_t at = *from + NEAR;
  if (at >= *until) return;
  if (comes_past(w, leaf, key, at)) *until = at;
  else *from = at + 1;
}

static uint32_t soon_past(const walk *w, const MDB_page *leaf, const sought *key, uint32_t from, uint32_t until) {
  seek s = seek_for(key);
  look_near(w, leaf, &s, &from, &until);
  return first_past(w, leaf, &s, from, until);
}

/* What of this leaf is in the range, which begins behind so many entries. Most ranges are short and end near to where they begin. Who comes to the next leaf
   has a long one, which has as a rule all of that. */
static void enter(walk *w, uint32_t begins, int is_first) {
  const MDB_page *leaf = leaf_of(w);
  const uint32_t n = NUMKEYS(leaf);
  uint32_t from = begins, until = n;
  if (!ends_with_all(w)) {
    seek s = seek_for(ending(w));
    if (is_first) look_near(w, leaf, &s, &from, &until);
    if (from < n && until == n) {
      if (comes_past(w, leaf, &s, n - 1)) until--;
      else from = n;
    }
    until = first_past(w, leaf, &s, from, until);
  }
  w->at = w->backwards ? n - until : begins;
  w->end = w->backwards ? n - begins : until;
  w->more = until == n;
}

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
    if (rc == MDB_SUCCESS) enter(w, 0, 0);
    else {
      w->more = 0;
      if (rc != MDB_NOTFOUND) return rc;
    }
  }
  return MDB_SUCCESS;
}

/* In the leaf where the range begins. If all of that is before the range, the next one has to begin in it. Otherwise who goes on behind the last key that was
   there would come there again and again. */
static int begin(walk *w, uint32_t passed) {
  enter(w, passed, 1);
  if (w->at < w->end || !w->more) return MDB_SUCCESS;
  const int rc = go_on(w);
  return rc != MDB_SUCCESS || w->at >= w->end || is_past(w, beginning(w), node_after(w, leaf_of(w), 0)) ? rc : MDB_CORRUPTED;
}

/* From the page of this level down to the leaf where the range begins, which so many entries there are before. The first node of a branch has no key, and
   leads to what is before the key of the second one. */
static int descend(walk *w, int level, uint32_t *passed) {
  MDB_cursor *c = Cursor(w);
  seek s = seek_for(beginning(w));
  const int is_whole = begins_with_all(w), leaf = c->mc_db->md_depth - 1;
  c->mc_flags &= ~C_INITIALIZED;
  for (;; level++) {
    const MDB_page *p = c->mc_pg[level];
    const uint32_t n = NUMKEYS(p);
    c->mc_top = level;
    c->mc_snum = level + 1; /* what comes below it must be none of these */
    if (level == leaf) {
      const uint32_t before = is_whole ? 0 : last_before(&s, p, -1, n + 1, 0) + 1;
      *passed = is_whole || !w->backwards ? before : n - before;
      c->mc_flags |= C_INITIALIZED;
      return MDB_SUCCESS;
    }
    MDB_page *below;
    const uint32_t node = is_whole ? w->backwards ? n - 1 : 0 : last_before(&s, p, 0, n, !w->backwards);
    const int rc = page_below(c, level, node, &below);
    if (rc != MDB_SUCCESS) return rc;
    c->mc_ki[level] = node;
    c->mc_pg[level + 1] = below;
  }
}

static int begin_below(walk *w, int level) {
  uint32_t passed;
  const int rc = descend(w, level, &passed);
  return rc == MDB_SUCCESS ? begin(w, passed) : rc;
}

static inline sought sought_for(MDB_val key) { return (sought){ key, first_eight(key.mv_data, key.mv_size) }; }

/* A way comes to a leaf by a step or from above, and each time to one that is farther on. */
static void aim(walk *w, sought lo, sought hi, uint64_t left) {
  w->lo = lo;
  w->hi = hi;
  w->left = left;
  w->ahead = (coming){ .look = left - PATIENCE, .pace = PATIENCE, .leaf = left };
}

/* whether there can be nothing between them */
static int is_nothing(const sought *lo, const sought *hi) {
  if (!hi->key.mv_data || lo->eight < hi->eight) return 0;
  return compare_text(lo->key.mv_data, lo->key.mv_size, hi->key.mv_data, hi->key.mv_size) >= 0;
}

static int start(walk *w, MDB_txn *txn, MDB_dbi table, sought lo, sought hi, int backwards) {
  MDB_cursor *c = Cursor(w);
  int rc = usable(txn, table);
  if (rc != MDB_SUCCESS) return rc;
  w->backwards = backwards;
  w->at = w->end = w->more = 0;
  aim(w, lo, hi, 2 * txn->mt_next_pgno);
  mdb_cursor_init(c, txn, table, NULL);
  if (is_nothing(&lo, &hi)) return MDB_SUCCESS;
  if ((rc = mdb_page_search(c, NULL, MDB_PS_ROOTONLY)) != MDB_SUCCESS) return rc == MDB_NOTFOUND ? MDB_SUCCESS : rc;
  if (IS_LEAF(c->mc_pg[0]) != (c->mc_db->md_depth == 1)) return MDB_CORRUPTED;
  return begin_below(w, 0);
}

int walk_start(walk *w, MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, int backwards) {
  return start(w, txn, table, sought_for(lo), sought_for(hi), backwards);
}

/* The leaf, or the first page above it that goes on up to this key. */
static int level_of(const walk *w, const sought *key) {
  const MDB_cursor *c = Cursor(w);
  int level = c->mc_top;
  for (int above = level - 1; above >= 0; above--) {
    if (nodes_behind(w, c, above) == 0) continue;
    const int d = order(key, NODEPTR(c->mc_pg[above], c->mc_ki[above] + !w->backwards));
    if (w->backwards ? d > 0 : d < 0) return level;
    level = above;
  }
  return level;
}

/* From the range where it is to one behind that: up as far as it has to be, and down from there. */
static int go_over(walk *w) {
  const MDB_page *leaf = leaf_of(w);
  const uint32_t n = NUMKEYS(leaf), passed = w->backwards ? n - w->at : w->end;
  const int level = level_of(w, beginning(w));
  if (level == Cursor(w)->mc_top) return begin(w, soon_past(w, leaf, beginning(w), passed, n));
  w->at = w->end = w->more = 0;
  return begin_below(w, level);
}

/* What is left of the range does not count. The way stays where it is, for the next range is looked for from there. */
static void end_here(walk *w) { w->at = w->end, w->more = 0; }

/* whether all of the range comes before the key */
static int is_behind_it(const walk *w, const sought *key) { return w->backwards ? is_nothing(&w->lo, key) : is_nothing(key, &w->hi); }

int walk_on(walk *w, MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, int backwards) {
  const sought from = sought_for(lo), to = sought_for(hi);
  if (!(Cursor(w)->mc_flags & C_INITIALIZED) || !is_behind_it(w, backwards ? &to : &from)) return start(w, txn, table, from, to, backwards);
  if (is_nothing(&from, &to)) {
    end_here(w);
    return MDB_SUCCESS;
  }
  aim(w, from, to, 2 * txn->mt_next_pgno);
  return go_over(w);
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

/* The way never goes beyond the end of its range, for the next one can begin there. */
int walk_to(walk *w, MDB_val key, int *far) {
  const MDB_page *leaf = leaf_of(w);
  const uint32_t n = NUMKEYS(leaf), left = w->end > w->at ? w->end - w->at : 0, passed = w->backwards ? n - w->end : w->at;
  const sought to = sought_for(key);
  *far = 1;
  if (left > 0 && is_past(w, &to, node_after(w, leaf, passed + left - 1))) {
    const uint32_t more = soon_past(w, leaf, &to, passed, passed + left - 1) - passed;
    if (w->backwards) w->end -= more;
    else w->at += more;
    *far = more >= 8;
    return MDB_SUCCESS;
  }
  if (!w->more || is_behind_it(w, &to)) {
    end_here(w);
    return MDB_SUCCESS;
  }
  if (w->left == 0) return MDB_CORRUPTED;
  aim(w, w->backwards ? w->lo : to, w->backwards ? to : w->hi, w->left - 1);
  return go_over(w);
}

int walk_around(const walk *w, entry *first, entry *last) {
  MDB_cursor *c = Cursor(w);
  if (!(c->mc_flags & C_INITIALIZED) || NUMKEYS(c->mc_pg[c->mc_top]) == 0) return 0;
  MDB_page *leaf = c->mc_pg[c->mc_top];
  return read_node(c, NODEPTR(leaf, 0), first) == MDB_SUCCESS && read_node(c, NODEPTR(leaf, NUMKEYS(leaf) - 1), last) == MDB_SUCCESS;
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

/* The two places between which the entries of a way are that begins forwards. The end is where the range begins backwards. As a rule it is in the same leaf,
   and nobody has to go down once more. */
static int ends_of(const walk *w, MDB_cursor *from, MDB_cursor *to) {
  walk back = *w;
  MDB_cursor *c = Cursor(&back);
  *from = *Cursor(w);
  from->mc_ki[from->mc_top] = w->at;
  c->mc_ki[c->mc_top] = w->end;
  if (w->more) {
    back.backwards = 1;
    uint32_t behind;
    const int rc = descend(&back, w->hi.key.mv_data ? level_of(w, &w->hi) : 0, &behind);
    if (rc != MDB_SUCCESS) return rc;
    c->mc_ki[c->mc_top] = NUMKEYS(leaf_of(&back)) - behind;
  }
  *to = *c;
  return MDB_SUCCESS;
}

int walk_estimate(walk *w, MDB_txn *txn, MDB_dbi table, MDB_val lo, MDB_val hi, size_t *n) {
  MDB_cursor from, to;
  int rc = walk_start(w, txn, table, lo, hi, 0);
  *n = w->at < w->end ? w->end - w->at : 0;
  if (rc != MDB_SUCCESS || !w->more || (rc = ends_of(w, &from, &to)) != MDB_SUCCESS) return rc;
  *n = distance(&from, &to);
  return MDB_SUCCESS;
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
  int rc = walk_start(&ways[0], txn, table, lo, hi, 0);
  *all = 0;
  if (rc != MDB_SUCCESS || walk_is_over(&ways[0]) || (rc = ends_of(&ways[0], &from, &to)) != MDB_SUCCESS) return rc;
  if ((*all = distance(&from, &to)) == 0) return MDB_SUCCESS;
  if (backwards && (rc = walk_start(&ways[0], txn, table, lo, hi, 1)) != MDB_SUCCESS) return rc;
  for (uint32_t i = 1; i < n; i++) {
    walk *w = &ways[i];
    MDB_cursor *c = Cursor(w);
    w->more = 0;
    if ((rc = go_between(c, &from, &to, (double)(backwards ? n - i : i) / n)) != MDB_SUCCESS) return rc;
    const uint32_t here = c->mc_ki[c->mc_top], passed = backwards ? NUMKEYS(leaf_of(w)) - 1 - here : here;
    w->lo = ways[0].lo;
    w->hi = ways[0].hi;
    w->backwards = backwards;
    w->left = ways[0].left;
    w->ahead = ways[0].ahead;
    seek s = seek_for(beginning(w));
    const uint32_t begins = begins_with_all(w) ? 0 : first_past(w, leaf_of(w), &s, 0, NUMKEYS(leaf_of(w)));
    enter(w, begins > passed ? begins : passed, 1);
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
  if (node && (ends_with_all(w) || (w->backwards ? order(&w->lo, node) < 0 : order(&w->hi, node) > 0))) *key = key_of(node);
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

int entry_by_chance(MDB_txn *txn, MDB_dbi table, uint64_t chance, MDB_val *key, uint64_t *among) {
  MDB_cursor c;
  int rc = usable(txn, table);
  if (rc != MDB_SUCCESS) return rc;
  mdb_cursor_init(&c, txn, table, NULL);
  if ((rc = mdb_page_search(&c, NULL, MDB_PS_ROOTONLY)) != MDB_SUCCESS) return rc;
  MDB_page *page = c.mc_pg[0];
  *among = 1;
  for (int level = 0;; level++) {
    const uint32_t n = NUMKEYS(page), at = n > 0 ? (uint32_t)(chance % n) : 0;
    if (n == 0) return level == 0 ? MDB_NOTFOUND : MDB_CORRUPTED;
    chance /= n;
    if (level > 0) *among *= n;
    if (IS_LEAF(page)) { *key = key_of(NODEPTR(page, at)); return MDB_SUCCESS; }
    if (level + 1 >= CURSOR_STACK) return MDB_CORRUPTED;
    if ((rc = page_below(&c, level, at, &page)) != MDB_SUCCESS) return rc;
    c.mc_pg[level + 1] = page;
  }
}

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

/* Whether the node is not after the key. Most keys are of 8 to 16 bytes, and then there is no branch that could be guessed wrong, which it would be every
   other time. Of the others the first eight bytes most often say it. */
static inline uint32_t reached(const search *s, const MDB_val *key, const MDB_node *node) {
  const size_t n = key->mv_size, size = NODEKSZ(node);
  if (n == size && n >= 8 && n <= 16) {
    const uint64_t first = load_big(NODEKEY(node)), last = load_big((bytes)NODEKEY(node) + n - 8);
    return (s->first > first) | ((s->first == first) & (s->last >= last));
  }
  const uint64_t first = eight_of(node, 0);
  return s->first != first ? s->first > first : compare(key, node) >= 0;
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
    s[i].first = first_eight(key->mv_data, key->mv_size);
    if (key->mv_size >= 8) s[i].last = load_big((bytes)key->mv_data + key->mv_size - 8);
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
