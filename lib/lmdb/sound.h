/* What LMDB calls in sound.c; mdb.c takes this in, see mdb.awk. Each is 0 or MDB_CORRUPTED, or whether it is so. */

/* a page of a tree */
static int page_of_tree(MDB_cursor *, pgno_t, MDB_page **);

/* The one beside another, which is still in the cursor behind the end of its way: to its right, or to its left. */
static int page_beside(MDB_cursor *, pgno_t, int right, MDB_page **);

/* The cursor goes to the next one at its level of a tree whose pages are all given up. */
static int page_behind(MDB_cursor *);

/* one that could be put together with the page where the cursor is */
static int page_alike(MDB_cursor *, pgno_t, MDB_page **);

/* the first page of a large value */
static int page_of_value(MDB_cursor *, const MDB_ovpage *, MDB_page **);

/* the cursor is in a leaf, and as deep in the tree as each of them is */
static int is_leaf_reached(const MDB_cursor *);

/* free pages, and each of them once */
static int is_list(const MDB_txn *, const pgno_t *list, size_t size);
