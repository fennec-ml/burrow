/* a part of lmdb.c */

#include "between.h"

/* A way through the tree of one state. It stands before one thing in the page at [top]: in a leaf that is an entry, and else
   another page. At first that is the root, which is in no page. */
typedef struct {
  MDB_cursor cursor;
  MDB_page *page[CURSOR_STACK];
  uint32_t at[CURSOR_STACK];
  int top, over;
  int wrong;     /* why a part of it cannot be read */
  uint64_t left; /* so many pages it can still come to */
} side;

struct between { side was, now; };
const size_t between_size = sizeof(between);

static MDB_node *node(const side *s) { return NODEPTR(s->page[s->top], s->at[s->top]); }
static pgno_t page_ahead(const side *s) { return s->top < 0 ? s->cursor.mc_db->md_root : NODEPGNO(node(s)); }

/* how many levels of pages are ahead: none before an entry, and less at the end */
static int height(const side *s) { return s->over ? -1 : s->cursor.mc_db->md_depth - 1 - s->top; }

static void pass(side *s) {
  while (s->top >= 0 && ++s->at[s->top] >= NUMKEYS(s->page[s->top])) s->top--;
  if (s->top < 0) s->over = 1;
}

/* What cannot be read is passed over like what is not there, so that all the rest is found. */
static void go_into(side *s) {
  MDB_page *page;
  int rc = s->left ? page_of_tree(&s->cursor, page_ahead(s), &page) : MDB_CORRUPTED;
  if (!rc && IS_LEAF(page) != (height(s) == 1)) rc = MDB_CORRUPTED;
  if (!rc) {
    s->page[++s->top] = page;
    s->at[s->top] = 0;
  }
  else {
    s->wrong = rc;
    pass(s);
  }
  if (s->left) s->left--;
  else s->over = 1;
}

static void begin_side(side *s, MDB_txn *txn, MDB_dbi table) {
  s->top = -1;
  s->over = 1;
  s->wrong = MDB_SUCCESS;
  if (!TXN_DBI_EXIST(txn, table, DB_USRVALID)) return;
  mdb_cursor_init(&s->cursor, txn, table, NULL);
  const int rc = mdb_page_search(&s->cursor, NULL, MDB_PS_ROOTONLY);
  if (rc == MDB_NOTFOUND || rc == MDB_BAD_DBI) return;
  s->cursor.mc_snum = 0; /* the way is here, and begins with the root once more */
  s->over = rc != MDB_SUCCESS;
  s->wrong = rc;
  s->left = txn->mt_next_pgno;
}

int between_open(MDB_txn *was, MDB_dbi its, MDB_txn *now, MDB_dbi table, between *b) {
  begin_side(&b->was, was, its);
  begin_side(&b->now, now, table);
  if (b->was.over || b->now.over) return !b->was.over || !b->now.over || b->was.wrong || b->now.wrong;
  return page_ahead(&b->was) != page_ahead(&b->now);
}

static int same_leaf(const side *a, const side *b) { return a->page[a->top] == b->page[b->top] && a->at[a->top] == b->at[b->top]; }

static void pass_leaf(side *s) {
  s->at[s->top] = NUMKEYS(s->page[s->top]) - 1;
  pass(s);
}

/* a large record has pages of its own, and is not read if they are the same */
static int same_pages(const MDB_node *a, const MDB_node *b) {
  return F_ISSET(a->mn_flags, F_BIGDATA) && F_ISSET(b->mn_flags, F_BIGDATA) && memcmp(NODEDATA(a), NODEDATA(b), sizeof(pgno_t)) == 0;
}

static int compare_entries(const side *was, const side *now) {
  if (was->over || now->over) return was->over - now->over;
  const MDB_val key = { NODEKSZ(node(was)), NODEKEY(node(was)) };
  return compare(&key, node(now));
}

static MDB_val value_of(side *s, entry *e) {
  const int rc = read_node(&s->cursor, node(s), e);
  if (rc) e->data = (MDB_val){ 0, NULL }, s->wrong = rc;
  return e->data;
}

/* both stand before entries, or one is at its end; [n] stays if there was no change */
static void next_entry(side *was, side *now, entry *into, uint32_t *n) {
  const int c = compare_entries(was, now);
  if (c != 0 || !same_pages(node(was), node(now))) {
    memset(into, 0, 2 * sizeof *into);
    const MDB_val a = c <= 0 ? value_of(was, &into[0]) : into[0].data, b = c >= 0 ? value_of(now, &into[1]) : into[1].data;
    const int same = a.mv_data && b.mv_data ? a.mv_size == b.mv_size && memcmp(a.mv_data, b.mv_data, a.mv_size) == 0 : a.mv_data == b.mv_data;
    if (!same) ++*n;
  }
  if (c <= 0) pass(was);
  if (c >= 0) pass(now);
}

int between_next(between *b, entry *into, uint32_t room, uint32_t *n) {
  side *was = &b->was, *now = &b->now;
  *n = 0;
  while (*n < room && !(was->over && now->over)) {
    const int a = height(was), c = height(now);
    if (a > 0 && a == c && page_ahead(was) == page_ahead(now)) pass(was), pass(now);
    else if (a > 0 || c > 0) { /* the higher one first, until they meet */
      if (a >= c) go_into(was);
      if (c >= a) go_into(now);
    }
    else if (a == 0 && c == 0 && same_leaf(was, now)) pass_leaf(was), pass_leaf(now);
    else next_entry(was, now, into + 2 * *n, n);
  }
  return *n ? MDB_SUCCESS : was->wrong ? was->wrong : now->wrong;
}
