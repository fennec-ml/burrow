/* a part of lmdb.c */

#include "between.h"

/* A way through the tree of one state. It stands before one thing in the page at [top]: in a leaf that is an entry, and else
   another page. At first that is the root, which is in no page. */
typedef struct {
  MDB_cursor cursor;
  MDB_page *page[CURSOR_STACK];
  uint32_t at[CURSOR_STACK];
  int top, over;
  uint64_t left; /* so many pages it can still come to */
} side;

struct between { side was, now; };

static MDB_node *node(const side *s) { return NODEPTR(s->page[s->top], s->at[s->top]); }
static pgno_t page_ahead(const side *s) { return s->top < 0 ? s->cursor.mc_db->md_root : NODEPGNO(node(s)); }

/* how many levels of pages are ahead: none before an entry, and less at the end */
static int height(const side *s) { return s->over ? -1 : s->cursor.mc_db->md_depth - 1 - s->top; }

static void pass(side *s) {
  while (s->top >= 0 && ++s->at[s->top] >= NUMKEYS(s->page[s->top])) s->top--;
  if (s->top < 0) s->over = 1;
}

static int go_into(side *s) {
  MDB_page *page;
  const int rc = page_of_tree(&s->cursor, page_ahead(s), &page);
  if (rc) return rc;
  if (s->left-- == 0 || IS_LEAF(page) != (height(s) == 1)) return MDB_CORRUPTED;
  s->page[++s->top] = page;
  s->at[s->top] = 0;
  return MDB_SUCCESS;
}

static int begin_side(side *s, MDB_txn *txn, MDB_dbi table) {
  s->top = -1;
  s->over = 1;
  if (!TXN_DBI_EXIST(txn, table, DB_USRVALID)) return MDB_SUCCESS;
  mdb_cursor_init(&s->cursor, txn, table, NULL);
  const int rc = mdb_page_search(&s->cursor, NULL, MDB_PS_ROOTONLY);
  if (rc == MDB_NOTFOUND || rc == MDB_BAD_DBI) return MDB_SUCCESS;
  s->cursor.mc_snum = 0; /* the way is here, and begins with the root once more */
  s->over = 0;
  s->left = txn->mt_next_pgno;
  return rc;
}

int between_open(MDB_txn *was, MDB_dbi its, MDB_txn *now, MDB_dbi table, between **out) {
  between *b = malloc(sizeof *b);
  *out = NULL;
  if (!b) return ENOMEM;
  int rc = begin_side(&b->was, was, its);
  if (!rc) rc = begin_side(&b->now, now, table);
  const int same = b->was.over || b->now.over ? b->was.over && b->now.over : page_ahead(&b->was) == page_ahead(&b->now);
  if (rc || same) free(b);
  else *out = b;
  return rc;
}

void between_close(between *b) { free(b); }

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

/* both stand before entries, or one is at its end; [n] stays if there was no change */
static int next_entry(side *was, side *now, entry *into, uint32_t *n) {
  const int c = compare_entries(was, now);
  int rc = MDB_SUCCESS, same = c == 0 && same_pages(node(was), node(now));
  if (!same) {
    memset(into, 0, 2 * sizeof *into);
    if (c <= 0) rc = read_node(&was->cursor, node(was), &into[0]);
    if (c >= 0 && !rc) rc = read_node(&now->cursor, node(now), &into[1]);
    const MDB_val *a = &into[0].data, *b = &into[1].data;
    same = c == 0 && a->mv_size == b->mv_size && memcmp(a->mv_data, b->mv_data, a->mv_size) == 0;
  }
  if (c <= 0) pass(was);
  if (c >= 0) pass(now);
  if (!same) ++*n;
  return rc;
}

int between_next(between *b, entry *into, uint32_t room, uint32_t *n) {
  side *was = &b->was, *now = &b->now;
  int rc = MDB_SUCCESS;
  *n = 0;
  while (!rc && *n < room && !(was->over && now->over)) {
    const int a = height(was), c = height(now);
    if (a > 0 && a == c && page_ahead(was) == page_ahead(now)) pass(was), pass(now);
    else if (a > 0 || c > 0) { /* the higher one first, until they meet */
      if (a >= c) rc = go_into(was);
      if (c >= a && !rc) rc = go_into(now);
    }
    else if (a == 0 && c == 0 && same_leaf(was, now)) pass_leaf(was), pass_leaf(now);
    else rc = next_entry(was, now, into + 2 * *n, n);
  }
  return rc;
}
