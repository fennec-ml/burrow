/* A part of lmdb.c: one commit of several databases, which is there in all of them or in none.

   Each is a file of its own, and no two files change in the same moment. So this commit has one more file, and that it is there is the decision. Before
   that, every database has all pages of its new state, but not the meta page that leads to them, and a note: what the meta page will be, and where the
   decision is looked for. Nobody sees the new states yet, and without a decision their pages are used for something else. With it, the meta pages are
   put in place one after the other.

   If the process is killed meanwhile, that is done by whoever comes to one of the databases next: who writes or reads finds in [prepared] that there is
   something, and who opens the file after a power failure finds the note. If one of the databases is to be safe from that, all this comes to the disk in
   the same order, too. That is enough, and nobody waits until it is there: before one of them saves this state by itself, see syncer.c, it puts
   everything that was sent in order, and so the disk has the decision by then. The others can go by that, and as long as it is not there, none of them
   has this state.

   The decision is needed until each of them has saved this state, or a later one. Then it puts a mark into the file, and whoever puts the last one deletes
   it. If the power fails before the disk has all of the file, anything can stand where the rest would be, also what another decision had there. So it says
   which one it is, and a mark is a number that nothing else is. The file lies in the directory of the first one, which stays so long if that database is
   dropped. The next such commits do not wait for that. A later one stands for those before it as soon as the disk has its decision, and that was sent before
   the next commit has put its pages in order. So of three notes the first is not needed any more.

   Who copies the files with the means of the system copies the notes, too. All of them together have a copy of the decision as well, and are like after
   a power failure. One alone finds the decision if it lies beside the others, and nothing if it does not: then it is as it was before. */

typedef struct { uint64_t kind, of, name, sum; } decision; /* and behind it the mark of each */

enum { NOTES = 1024 /* their place in the first page of the data file, where nothing else is */, A_PATH = 816 };
typedef struct {
  uint64_t kind;
  burrow_state state;
  uint64_t which;    /* of them this one is */
  uint64_t name;     /* of its directory: a copy that lies beside it has another one */
  char path[A_PATH]; /* of the decision: from the directory of this one, unless it begins with a slash */
  uint64_t sum;
} note;

_Static_assert(NOTES + BURROW_NOTES * sizeof(note) <= PAGE, "they are all in one page");

#define NOTED 0x3165746f4e4b5242u   /* "BRKNote1" */
#define DECIDED 0x316c6c41734b5242u /* "BRKsAll1" */

static uint64_t sum_before(const void *it, size_t size) { return burrow_sum(BURROW_SUM, it, size); }

static int read_note(int data, int k, note *n) {
  return read_all(data, n, sizeof *n, NOTES + k * (off_t)sizeof *n) && n->kind == NOTED && n->sum == sum_before(n, offsetof(note, sum));
}

static uint64_t mark_of(const decision *d, uint64_t which) { return burrow_sum(d->sum, &which, sizeof which); }
static decision decision_of(const char *path, uint64_t n) {
  const char *name = strrchr(path, '/');
  decision d = { DECIDED, n, sum_before(name, strlen(name)), 0 };
  d.sum = sum_before(&d, offsetof(decision, sum));
  return d;
}
static int is_of(const decision *d, const char *path) { const decision it = decision_of(path, d->of); return memcmp(d, &it, sizeof it) == 0; }

static uint64_t name_of(burrow_env *b, const char *path) {
  const char *name = *path == '/' ? b->dir : strrchr(b->dir, '/');
  return sum_before(name, strlen(name));
}

/* The file that a note leads to, or -1 if nothing was decided. One that was not finished says nothing, and goes. */
static int find(burrow_env *b, const note *n, char path[PATH_MAX], decision *d, int *file) {
  const int is_whole = n->path[0] == '/';
  *file = -1;
  if (snprintf(path, PATH_MAX, "%s%s%s", is_whole ? "" : b->dir, is_whole ? "" : "/", n->path) >= PATH_MAX) return ENAMETOOLONG;
  const int found = open(path, O_RDWR | O_CLOEXEC);
  if (found < 0) return errno == ENOENT || errno == ENOTDIR ? 0 : errno;
  const ssize_t size = pread(found, d, sizeof *d, 0);
  const int rc = size < 0 ? errno : 0;
  if (size == sizeof *d && is_of(d, path) && n->which < d->of) *file = found;
  else close(found);
  if (!rc && *file < 0) burrow_disk_remove(path);
  return rc;
}

/* Nothing orders what goes to two disks. */
static int are_apart(int data, int file) {
  struct stat a, b;
  return fstat(data, &a) || fstat(file, &b) || a.st_dev != b.st_dev;
}

/* On its way to the disk, or there by now. */
static int send(int file, const char *path, int certain) {
  char dir[PATH_MAX];
  snprintf(dir, sizeof dir, "%.*s", (int)(strrchr(path, '/') - path), path);
  const int rc = burrow_disk_sync_names(dir);
  return rc ? rc : certain ? burrow_disk_sync(file) : burrow_disk_send(file);
}

/* With the last mark the file goes, and with it the directory of a database that was dropped meanwhile. */
static int mark(int file, char *path, const decision *d, uint64_t which) {
  uint64_t it = mark_of(d, which);
  int rc = burrow_disk_put(file, &it, sizeof it, (off_t)(sizeof *d + which * sizeof it));
  for (uint64_t k = 0; !rc && k < d->of; k++) {
    const ssize_t size = pread(file, &it, sizeof it, (off_t)(sizeof *d + k * sizeof it));
    if (size != sizeof it || it != mark_of(d, k)) return size < 0 ? errno : 0;
  }
  if (rc) return rc;
  burrow_disk_remove(path);
  *strrchr(path, '/') = 0;
  rmdir(path);
  return 0;
}

/* Two can do this at the same time, and there may be another note in that place by then. */
int burrow_settle(burrow_env *b, int data, uint64_t id) {
  int rc = 0;
  for (int k = 0; !rc && k < BURROW_NOTES; k++) {
    char path[PATH_MAX];
    decision d;
    note n;
    int file = -1;
    uint64_t it = atomic_load(&b->shared->prepared[k]);
    if (!it || it > id) continue;
    if (read_note(data, k, &n) && n.state.id == it) rc = find(b, &n, path, &d, &file);
    if (file >= 0) {
      if (are_apart(data, file)) rc = burrow_disk_sync(data); /* what this state is safe by may be on its way */
      if (!rc && name_of(b, n.path) == n.name) rc = mark(file, path, &d, n.which); /* a copy has no say in what the others need */
      close(file);
    }
    if (!rc) atomic_compare_exchange_strong(&b->shared->prepared[k], &it, 0);
  }
  return rc;
}

/* No decision is needed here any more. */
static int settled(burrow_env *b) {
  uint64_t last = 0;
  for (int k = 0; k < BURROW_NOTES; k++) if (atomic_load(&b->shared->prepared[k]) > last) last = atomic_load(&b->shared->prepared[k]);
  const int rc = last ? burrow_syncer_wait(b, last) : 0;
  return rc ? rc : burrow_settle(b, b->lmdb->me_fd, last);
}

/* For who has the writer's lock: neither this state nor a later one is going to be there. */
static void not_ready(burrow_env *b, uint64_t id) {
  if (atomic_load(&b->shared->ready) >= id) atomic_store(&b->shared->ready, 0);
  for (int k = 0; k < BURROW_NOTES; k++) if (atomic_load(&b->shared->prepared[k]) >= id) atomic_store(&b->shared->prepared[k], 0);
}

/* ---- the commit ------------------------------------------------------------------------------------------------------ */

static burrow_env *env_of(MDB_txn *txn) { return txn->mt_env->me_userctx; }

/* Where the next note goes: where none is needed, or that of the first. */
static int a_place(burrow_env *b, int *place) {
  uint64_t first = UINT64_MAX;
  for (int k = 0; k < BURROW_NOTES; k++) {
    const uint64_t it = atomic_load(&b->shared->prepared[k]);
    if (it < first) { first = it; *place = k; }
  }
  return first ? burrow_settle(b, b->lmdb->me_fd, first) : 0;
}

/* Everything but the meta page. It is [over] if LMDB has ended the transaction. */
static int make_ready(MDB_txn *txn, const char *path, uint64_t which, int *over) {
  burrow_env *b = env_of(txn);
  note n;
  int k = 0, rc = b->lmdb->me_psize < PAGE ? MDB_INCOMPATIBLE : a_place(b, &k);
  if (!rc) rc = txn->mt_flags & MDB_TXN_ERROR ? MDB_BAD_TXN : BURROW_WATCHED(txn, leave_freed(b, txn));
  if (rc) return rc;
  rc = BURROW_WATCHED(txn, mdb_txn_prepare(txn));
  *over = rc && rc != BURROW_GIVEN_UP;
  if (rc) return rc;
  memset(&n, 0, sizeof n);
  n.kind = NOTED;
  n.which = which;
  n.name = name_of(b, path);
  burrow_state_of(txn, &n.state);
  if (snprintf(n.path, sizeof n.path, "%s", path) >= A_PATH) return ENAMETOOLONG;
  n.sum = sum_before(&n, offsetof(note, sum));
  if ((rc = burrow_disk_put(b->lmdb->me_fd, &n, sizeof n, NOTES + k * (off_t)sizeof n))) return rc;
  atomic_store(&b->shared->prepared[k], n.state.id);
  atomic_store(&b->shared->ready, n.state.id);
  return 0;
}

/* What was made ready comes to the disk before the decision. What is on [another] disk has to be there by now. */
static int send_first(MDB_txn **txns, int n, int file, int *another) {
  int rc = 0, last = -1;
  for (int k = 0; k < n && !rc; k++) {
    const int data = txns[k]->mt_env->me_fd;
    if (!atomic_load(&env_of(txns[k])->shared->syncs)) continue;
    if (are_apart(data, file)) { rc = burrow_disk_sync(data); *another = 1; continue; }
    if (last >= 0) rc = burrow_disk_send(last);
    last = data;
  }
  return rc || last < 0 ? rc : burrow_disk_order(last);
}

int burrow_prepare(MDB_txn **txns, int n, const char *name) {
  const char *first = env_of(txns[0])->dir;
  const size_t parent = (size_t)(strrchr(first, '/') + 1 - first);
  char path[PATH_MAX], beside[PATH_MAX + 3];
  int rc = 0, over = 0, last = 0, file = -1, syncs = 0, another = 0, decided = 0;
  if (snprintf(path, sizeof path, "%s/commit-%s", first, name) >= (int)sizeof path) rc = ENAMETOOLONG;
  snprintf(beside, sizeof beside, "../%s", path + parent);
  for (int k = 0; k < n && !rc; k++) {
    /* those that lie side by side can be moved together */
    const char *dir = env_of(txns[k])->dir;
    const int is_beside = strncmp(dir, first, parent) == 0 && !strchr(dir + parent, '/');
    rc = make_ready(txns[last = k], k == 0 ? path + strlen(first) + 1 : is_beside ? beside : path, (uint64_t)k, &over);
  }
  if (!rc && (file = open(path, O_RDWR | O_CREAT | O_EXCL | O_CLOEXEC, 0600)) < 0) rc = errno;
  for (int k = 0; k < n; k++) if (atomic_load(&env_of(txns[k])->shared->syncs)) syncs = 1;
  if (!rc && syncs) rc = send_first(txns, n, file, &another);
  const decision d = decision_of(path, (uint64_t)n);
  if (!rc) decided = !(rc = burrow_disk_put(file, &d, sizeof d, 0));
  if (decided && syncs) rc = send(file, path, another);
  if (file >= 0) close(file);
  if (!rc) return 0;
  if (file >= 0 && !decided) burrow_disk_remove(path);
  for (int k = 0; k < n; k++) {
    burrow_env *b = env_of(txns[k]);
    if (decided) burrow_syncer_fail(b, rc); /* nobody knows whether the disk has it: that is seen when the files are opened anew */
    if (!over || k != last) { burrow_abort(txns[k]); continue; }
    burrow_time_given(b);
    burrow_syncer_end(b, 0);
  }
  return rc;
}

/* ---- if whoever did that is gone ----------------------------------------------------------------------------------------- */

int burrow_decided(burrow_env *b, int data, burrow_state *last) {
  int rc = 0;
  for (int k = 0; !rc && k < BURROW_NOTES; k++) {
    char path[PATH_MAX];
    decision d;
    note n;
    int file;
    if (!read_note(data, k, &n)) continue;
    const int is_later = n.state.id > last->id;
    if (is_later && !burrow_state_fits(data, &n.state)) continue;
    if ((rc = find(b, &n, path, &d, &file)) || file < 0) continue;
    /* If it is there already, somebody may have been killed in here when he had just recorded it, and the disk may not have that. */
    rc = is_later ? send(file, path, 1) : burrow_disk_sync(b->file);
    close(file);
    if (!rc && is_later) *last = n.state;
    if (!rc) atomic_store(&b->shared->prepared[k], n.state.id);
  }
  return rc;
}

/* This transaction has the lock now, and would leave the state that was prepared. It is over after this, and the next one goes on from there. */
static int finish(burrow_env *b, MDB_txn *txn) {
  char path[PATH_MAX];
  decision d;
  note n;
  MDB_meta m;
  int k = 0, rc = (int)atomic_load(&b->shared->error), file = -1;
  while (k < BURROW_NOTES - 1 && atomic_load(&b->shared->prepared[k]) != txn->mt_txnid) k++;
  if (!rc && read_note(b->lmdb->me_fd, k, &n) && n.state.id == txn->mt_txnid) rc = find(b, &n, path, &d, &file);
  const int decided = file >= 0;
  if (decided && atomic_load(&b->shared->syncs)) rc = send(file, path, are_apart(b->lmdb->me_fd, file));
  if (decided) close(file);
  if (rc || !decided) {
    if (!rc) not_ready(b, txn->mt_txnid);
    mdb_txn_abort(txn);
    return rc;
  }
  memcpy(&m, n.state.meta, sizeof m);
  memcpy(txn->mt_dbs, m.mm_dbs, sizeof m.mm_dbs);
  txn->mt_next_pgno = m.mm_last_pg + 1;
  txn->mt_flags |= MDB_TXN_PREPARE; /* only the meta page is left */
  rc = mdb_txn_commit(txn);
  b->freed.by = 0;
  if (rc) return rc;
  burrow_syncer_adopt(b, n.state.id);
  burrow_bell_ring(b);
  return 0;
}

/* What a copy that was made here has is whole without any decision. */
static int without_notes(burrow_env *b, int copy) {
  static const note none[BURROW_NOTES];
  return b->lmdb->me_psize < PAGE ? 0 : burrow_disk_put(copy, none, sizeof none, NOTES);
}

int burrow_is_coming(burrow_env *b) { return atomic_load(&b->shared->ready) > burrow_newest(b) && atomic_load(&b->shared->writer.holder) != b->writer.me; }

/* Who reads can do that, for nobody opens a file to which he cannot write. He waits for no one: if somebody is alive who does it, he reads what was there
   before, and the lock of one who is not is his. */
void burrow_put_in_place(burrow_env *b) {
  const uint32_t holder = atomic_load(&b->shared->writer.holder);
  MDB_txn *txn;
  if (!burrow_is_coming(b) || (holder && burrow_lock_alive(&b->writer, holder))) return;
  if (burrow_begin_write(b, 0, &txn) == 0) burrow_abort(txn);
}
