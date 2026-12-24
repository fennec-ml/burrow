/* A part of lmdb.c: pages that are on their way before they are needed.

   Who comes to a page that is not in memory waits for the disk, a tenth of a millisecond or more, and in that time it could bring dozens. Only the
   system knows what is in memory, and to ask it takes longer than all that is done with most pages. So the clock says it: who has waited can afford to
   ask, and as long as everything is there nobody does. */

enum {
  PATIENCE = 8,    /* so many leaves of a way before the first look at the clock: most are over by then */
  WINDOW = 512,    /* so many pages are on their way for it at most */
  AT_ONCE = WINDOW / 2,
  BRANCHES = 4,    /* and so many of those that lead to more */
  CLOSE = 1 << 14, /* bytes: what is no farther apart is read in one go */
  LOOKS = 8,       /* at whether a page is there, each of about a microsecond, among many of them */
  WAITED = 6000    /* nanoseconds for a page: it was read from the disk, or somebody has much to do with it */
};

static inline uint32_t least(uint32_t a, uint32_t b) { return a < b ? a : b; }

/* pages side by side */
typedef struct { pgno_t at, n; } stretch;

static int by_place(const void *a, const void *b) {
  const pgno_t x = ((const stretch *)a)->at, y = ((const stretch *)b)->at;
  return (x > y) - (x < y);
}

static void ask_for(const MDB_env *env, stretch *s, uint32_t n) {
  const size_t page = env->me_psize;
  qsort(s, n, sizeof *s, by_place);
  for (uint32_t i = 0; i < n;) {
    const pgno_t from = s[i].at;
    pgno_t to = from + s[i].n;
    while (++i < n && (s[i].at <= to || (s[i].at - to) * page <= CLOSE)) if (s[i].at + s[i].n > to) to = s[i].at + s[i].n;
    burrow_disk_expect(env->me_fd, (off_t)(from * page), (to - from) * page);
  }
}

/* Whether some of them have to be read, as far as so many looks tell. */
static int are_missing(const MDB_env *env, const stretch *s, uint32_t n, uint32_t looks) {
  if (looks > n) looks = n;
  for (uint32_t k = 0; k < looks; k++) if (!burrow_disk_is_near(env->me_map, (off_t)(s[n - 1 - k * n / looks].at * env->me_psize))) return 1;
  return 0;
}

/* The pages of a tree by how high they are above the leaves, and the documents that have pages of their own. */
enum { LEAVES = 0, VALUES = 31 };

static _Atomic unsigned *far_ones(const MDB_env *env) { return &((burrow_env *)env->me_userctx)->far; }

/* What was far the last time is taken to be so again. */
static inline int is_far(const MDB_env *env, int what) { return atomic_load_explicit(far_ones(env), memory_order_relaxed) >> what & 1; }

/* They are of a kind that is far: all are asked for before somebody waits for the first one. If they are there after all, their kind is far no more. */
static void bring(const MDB_env *env, int what, stretch *s, uint32_t n) {
  if (are_missing(env, s, n, LOOKS)) ask_for(env, s, n);
  else atomic_fetch_and_explicit(far_ones(env), ~(1u << what), memory_order_relaxed);
}

/* ---- a way through a table ------------------------------------------------------------------------------------------------------------------- */

/* so many nodes of the branch at this level come behind the one where the way is */
static uint32_t nodes_behind(const walk *w, const MDB_cursor *c, int level) {
  return w->backwards ? c->mc_ki[level] : NUMKEYS(c->mc_pg[level]) - 1u - c->mc_ki[level];
}

/* Adds the pages below the last [left] nodes of a branch, up to where the range ends. That is not here if it is 1. */
static int pages_below(const walk *w, MDB_page *branch, uint32_t left, stretch *into, uint32_t *n, uint32_t most) {
  for (; left > 0 && *n < most; left--) {
    const uint32_t i = w->backwards ? left - 1 : NUMKEYS(branch) - left; /* the first one has no key */
    const MDB_node *node = NODEPTR(branch, i);
    if (!w->backwards && w->hi.key.mv_data && i > 0 && order(&w->hi, node) <= 0) return 0;
    into[(*n)++] = (stretch){ NODEPGNO(node), 1 };
    if (w->backwards && w->lo.key.mv_size && i > 0 && order(&w->lo, node) >= 0) return 0;
  }
  return 1;
}

/* The leaves that come behind the next [skip] ones, and in the list behind them the branches that lead to more. */
static uint32_t leaves_behind(const walk *w, uint32_t skip, stretch *into, uint32_t most, uint32_t *branches) {
  MDB_cursor c = *Cursor(w);
  const int above = c.mc_top - 1;
  uint32_t n = 0;
  *branches = 0;
  if (above < 0) return 0;
  for (uint32_t left = nodes_behind(w, &c, above);; left = NUMKEYS(c.mc_pg[above])) {
    const uint32_t passed = least(skip, left);
    skip -= passed;
    if (!pages_below(w, c.mc_pg[above], left - passed, into, &n, most)) return n;
    if (n == most) break;
    if (beside(&c, above, w->backwards) != MDB_SUCCESS) return n;
  }
  if (above > 0) pages_below(w, c.mc_pg[above - 1], nodes_behind(w, &c, above - 1), into + n, branches, BRANCHES);
  return n;
}

/* Before the way goes on to the next leaf. When half of what was on its way has come, as much is asked for again, and more at first. */
static __attribute__((noinline)) void look_ahead(walk *w) {
  coming *a = &w->ahead;
  const MDB_env *env = Cursor(w)->mc_txn->mt_env;
  const uint64_t now = burrow_disk_clock(), took = a->since ? now - a->since : 0;
  const uint32_t passed = a->pace;
  a->since = now;
  a->look = 0; /* none is left there: this was the last look, if there is nothing more to ask for */
  a->leaves -= least(passed, a->leaves);
  if (a->leaves > 0 || took > (uint64_t)passed * WAITED) {
    stretch next[AT_ONCE + BRANCHES];
    uint32_t branches;
    const uint32_t n = leaves_behind(w, a->leaves, next, least(least(4 * passed, WINDOW) - a->leaves, AT_ONCE), &branches);
    if (n == 0) return;
    if (are_missing(env, next, n, a->leaves > 0 ? LOOKS : least(1 + took / 100000, LOOKS))) { /* it costs a hundredth of the time that went by */
      atomic_fetch_or_explicit(far_ones(env), 1u << LEAVES, memory_order_relaxed);
      ask_for(env, next, n + branches);
      a->leaves += n;
      a->pace = (a->leaves + 1) / 2;
    } else a->leaves = 0;
  }
  if (a->leaves == 0) a->pace = took ? least(2 * passed, AT_ONCE) : passed;
  a->look = w->left - a->pace;
}

/* ---- pages that are needed now, or soon ------------------------------------------------------------------------------------------------------- */

int leaves_are_far(const MDB_txn *txn) { return is_far(txn->mt_env, LEAVES); }
uint32_t so_many_together(const MDB_txn *txn) { return is_far(txn->mt_env, LEAVES) || is_far(txn->mt_env, VALUES) ? MOST_TOGETHER : TOGETHER; }

void expect_twigs(const MDB_txn *txn, const twig *twigs, uint32_t n) {
  stretch next[AT_ONCE];
  uint32_t k = 0;
  for (const twig *t = twigs; t < twigs + n; t++)
    for (uint32_t i = 0; i < t->n; i++) {
      next[k++] = (stretch){ NODEPGNO(NODEPTR(t->branch, t->at + i)), 1 };
      if (k == AT_ONCE) { bring(txn->mt_env, LEAVES, next, k); k = 0; }
    }
  if (k > 0) bring(txn->mt_env, LEAVES, next, k);
}

/* They are taken to be in memory. How long the [first] few of them take shows whether that is right. */
typedef struct { uint64_t begun; uint32_t first; } trust;

static inline trust trusted(uint32_t n) { return (trust){ burrow_disk_clock(), n / 8 + 1 }; }

/* The first few were there, or were waited for: then the others are asked for if they are missing, too. */
static inline void judge(const MDB_env *env, trust t, stretch *others, uint32_t n) {
  if (burrow_disk_clock() - t.begun < (uint64_t)t.first * WAITED || !are_missing(env, others, n, LOOKS)) return;
  atomic_store_explicit(far_ones(env), ~0u, memory_order_relaxed);
  ask_for(env, others, n);
}

/* Documents that have pages of their own, and where it is to be written what is in them. */
typedef struct {
  uint32_t n, pages;
  stretch at[MOST_TOGETHER];
  MDB_node *node[MOST_TOGETHER];
  MDB_val *into[MOST_TOGETHER];
} values;

static stretch pages_of(const MDB_node *node) {
  MDB_ovpage at;
  memcpy(&at, NODEDATA(node), sizeof at);
  return (stretch){ at.op_pgno, at.op_pages };
}

static void add_value(const MDB_env *env, values *v, MDB_node *node, MDB_val *into) {
  const stretch at = pages_of(node);
  await(env->me_map + at.at * env->me_psize);
  v->at[v->n] = at;
  v->node[v->n] = node;
  v->into[v->n++] = into;
  v->pages += (uint32_t)at.n;
}

static int read_values(MDB_cursor *c, values *v) {
  const MDB_env *env = c->mc_txn->mt_env;
  const trust there = trusted(v->n);
  for (uint32_t i = 0; i < v->n; i++) {
    if (i == there.first) judge(env, there, v->at + i, v->n - i);
    const int rc = mdb_node_read(c, v->node[i], v->into[i]);
    if (rc != MDB_SUCCESS) return rc;
  }
  return MDB_SUCCESS;
}

/* ---- the documents of a way ------------------------------------------------------------------------------------------------------------------ */

/* the node that comes so many behind the first one that the way finds in a leaf */
static MDB_node *node_after(const walk *w, const MDB_page *leaf, uint32_t passed) {
  return NODEPTR(leaf, w->backwards ? NUMKEYS(leaf) - 1 - passed : passed);
}

static int is_outside(const walk *w, const MDB_node *node) {
  if (w->backwards) return w->lo.key.mv_size && order(&w->lo, node) > 0;
  return w->hi.key.mv_data && order(&w->hi, node) <= 0;
}

/* The leaf that comes so many behind this one, or NULL if none does. */
static const MDB_page *leaf_after(const walk *w, uint32_t passed) {
  MDB_cursor c = *Cursor(w);
  MDB_page *leaf = c.mc_pg[c.mc_top];
  stretch next[1 + BRANCHES];
  uint32_t branches;
  if (passed == 0) return leaf;
  if (!leaves_behind(w, passed - 1, next, 1, &branches) || page_of_tree(&c, next->at, &leaf) != MDB_SUCCESS || !IS_LEAF(leaf)) return NULL;
  return leaf;
}

/* On from the place up to which they are on their way, until there are so many pages, or the range ends. */
static uint32_t values_behind(walk *w, stretch *into, uint32_t pages) {
  coming *a = &w->ahead;
  uint32_t n = 0;
  for (const MDB_page *leaf = leaf_after(w, w->left - a->leaf); leaf;) {
    for (; a->entry < NUMKEYS(leaf); a->entry++) {
      const MDB_node *node = node_after(w, leaf, a->entry);
      if (n == AT_ONCE || a->pages >= pages || is_outside(w, node)) return n;
      if (!F_ISSET(node->mn_flags, F_BIGDATA)) continue;
      into[n] = pages_of(node);
      a->pages += into[n++].n;
    }
    if (!(leaf = leaf_after(w, w->left - a->leaf + 1))) break;
    a->leaf--;
    a->entry = 0;
  }
  return n;
}

/* The documents of the entries [from]..[to] of this leaf have so many pages. They are on their way when this comes back, and more behind them: a few at
   first, for the way may end soon. */
static void look_for_values(walk *w, uint32_t from, uint32_t to, uint32_t pages) {
  coming *a = &w->ahead;
  const MDB_env *env = Cursor(w)->mc_txn->mt_env;
  const uint32_t window = pages > WINDOW / 2 ? 2 * pages : least(4 * pages, WINDOW);
  if (a->leaf < w->left || (a->leaf == w->left && a->entry >= to)) a->pages -= least(pages, a->pages);
  else {
    a->entry = a->leaf == w->left && a->entry > from ? a->entry : from;
    a->leaf = w->left;
    a->pages = 0;
  }
  if (a->pages >= window / 2) return;
  stretch next[AT_ONCE];
  const uint32_t n = values_behind(w, next, window);
  if (n > 0) bring(env, VALUES, next, n);
}

/* Reads those of the entries [from]..[to] of this leaf that have pages of their own. */
static __attribute__((noinline)) int read_large(walk *w, const MDB_page *leaf, uint32_t from, uint32_t to, entry *into) {
  const MDB_env *env = Cursor(w)->mc_txn->mt_env;
  values v;
  v.n = v.pages = 0;
  for (uint32_t i = from, first = from; i < to; i++) {
    MDB_node *node = node_after(w, leaf, i);
    if (F_ISSET(node->mn_flags, F_BIGDATA)) add_value(env, &v, node, &into[i - from].data);
    if (v.n < TOGETHER && i + 1 < to) continue;
    if (v.n > 0 && is_far(env, VALUES)) look_for_values(w, first, i + 1, v.pages);
    const int rc = read_values(Cursor(w), &v);
    if (rc != MDB_SUCCESS) return rc;
    v.n = v.pages = 0;
    first = i + 1;
  }
  return MDB_SUCCESS;
}
