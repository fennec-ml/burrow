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
   dropped.

   With the decision all of them have the commit, also if the disk does not take it: nobody is to see it in one of them and not in another. It holds as soon as
   it can be read, whatever the system has said when it was written. But those that are to be safe have failed then, so nobody is told that it is, and nothing
   more is written there. When they are opened anew they have it or not, as after a power failure. The system may take for written what the disk has refused, so
   whoever finds a decision writes it again before going by it.

   The next such commits do not wait for that. When one of them has put its pages in order, the disk has the decision before it, which stands for all that
   are older: so it puts the marks for those. But nothing except its note leads to such a file, and if a mark was lost with the power and the note as well,
   the file would lie there for ever. So a note is written over when the disk has the mark, or knows that the file is gone. For that there are four places
   which take turns: the second commit after a note sends its mark, the third puts that in order together with its pages, and the fourth writes over the note.

   One that is never to be safe from a power failure needs the decision, too, for its process can be killed, and it puts its mark. But nobody makes sure that
   the disk has that, and after a power failure the database may be gone. So those that are to be safe come first, the file lies in the directory of the
   first one of them, and whoever finds it when the system was started anew puts the marks of the others.

   Who copies the files with the means of the system copies the notes, too. All of them together have a copy of the decision as well, and are like after
   a power failure. One alone finds the decision if it lies beside the others, and nothing if it does not: then it is as it was before. */

/* Behind it is the mark of each. The first ones are those that are to be safe from a power failure. If there are others, it names the run of the system. */
typedef struct { uint64_t kind, of, safe, run, name, sum; } decision;

enum { NOTES = 1024 /* their place in the first page of the data file, where nothing else is */, A_PATH = 576 };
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
static off_t place_of(uint64_t which) { return (off_t)(sizeof(decision) + which * sizeof(uint64_t)); }
static int put_at(int file, const decision *d, uint64_t which) {
  const uint64_t it = mark_of(d, which);
  return burrow_disk_put(file, &it, sizeof it, place_of(which));
}
static decision decision_of(const char *path, uint64_t of, uint64_t safe, uint64_t run) {
  const char *name = strrchr(path, '/');
  decision d = { DECIDED, of, safe, run, sum_before(name, strlen(name)), 0 };
  d.sum = sum_before(&d, offsetof(decision, sum));
  return d;
}
static int is_of(const decision *d, const char *path) {
  const decision it = decision_of(path, d->of, d->safe, d->run);
  return memcmp(d, &it, sizeof it) == 0;
}
static uint64_t run_of(int file) {
  char run[BURROW_RUN];
  return burrow_disk_run(file, run) ? 0 : sum_before(run, sizeof run);
}

static uint64_t name_of(burrow_env *b, const char *path) {
  const char *name = *path == '/' ? b->dir : strrchr(b->dir, '/');
  return sum_before(name, strlen(name));
}

/* A copy has no say in what the others need. */
static int is_own(burrow_env *b, const note *n) { return name_of(b, n->path) == n->name; }

/* The file that a note leads to. */
static int path_of(burrow_env *b, const note *n, char path[PATH_MAX]) {
  const int is_whole = n->path[0] == '/';
  return snprintf(path, PATH_MAX, "%s%s%s", is_whole ? "" : b->dir, is_whole ? "" : "/", n->path) < PATH_MAX ? 0 : ENAMETOOLONG;
}

/* It is -1 if nothing was decided. */
static int find(const note *n, const char *path, decision *d, int *file) {
  *file = -1;
  const int found = open(path, O_RDWR | O_CLOEXEC);
  if (found < 0) return errno == ENOENT || errno == ENOTDIR ? 0 : errno;
  const ssize_t size = pread(found, d, sizeof *d, 0);
  const int rc = size < 0 ? errno : 0;
  if (size == sizeof *d && is_of(d, path) && n->which < d->of) *file = found;
  else close(found);
  return rc;
}

/* Nothing orders what goes to two disks. What is gone is on none. */
static int are_apart(int data, const char *path) {
  struct stat a, b;
  if (stat(path, &b)) return errno != ENOENT && errno != ENOTDIR;
  return fstat(data, &a) || a.st_dev != b.st_dev;
}

/* Those in the directory of this file or, if that is gone, too, in the one around it. */
static int open_names(const char *path, int *names) {
  char dir[PATH_MAX];
  int rc = ENOENT;
  snprintf(dir, sizeof dir, "%s", path);
  for (char *last; rc == ENOENT && (last = strrchr(dir, '/')) > dir; rc = burrow_disk_open_names(dir, names)) *last = 0;
  return rc;
}

/* On their way to the disk, or there by now. */
static int send_and_close(int names) {
  const int rc = burrow_disk_send_names(names);
  burrow_disk_close_names(names);
  return rc;
}
static int send_names(const char *path) {
  int names;
  const int rc = open_names(path, &names);
  return rc ? rc : send_and_close(names);
}
static int send(int file, int names, int certain) {
  const int rc = send_and_close(names);
  return rc ? rc : certain ? burrow_disk_sync(file) : burrow_disk_send(file);
}

static int write_again(int file, const char *path, const decision *d, int *names) {
  const int rc = burrow_disk_put(file, d, sizeof *d, 0);
  return rc ? rc : open_names(path, names);
}

/* The system can say that it has not taken it, and have it all the same. */
static int can_be_read(int file, const decision *d) {
  decision there;
  return read_all(file, &there, sizeof there, 0) && memcmp(&there, d, sizeof there) == 0;
}

/* What was not finished says nothing, and never will. It is not to lie there for ever: its note is written over after this. Whoever is just opening [data]
   has it before LMDB does. */
static int take_away(burrow_env *b, int data, const char *path) {
  burrow_disk_remove(path);
  send_names(path);
  return burrow_to_disk(b, data, burrow_disk_order);
}

/* ---- when it is not needed any more ---------------------------------------------------------------------------------- */

static int has_all_marks(int file, const decision *d) {
  uint64_t some[64], n;
  for (uint64_t k = 0; k < d->of; k += n) {
    n = d->of - k < 64 ? d->of - k : 64;
    if (!read_all(file, some, n * sizeof *some, place_of(k))) return 0;
    for (uint64_t j = 0; j < n; j++) if (some[j] != mark_of(d, k + j)) return 0;
  }
  return 1;
}

/* With the last mark the file goes, and with it the directory of a database that was dropped meanwhile. */
static int mark(int file, const char *path, const decision *d, uint64_t which) {
  char dir[PATH_MAX];
  const int rc = put_at(file, d, which);
  if (rc || !has_all_marks(file, d)) return rc;
  burrow_disk_remove(path);
  snprintf(dir, sizeof dir, "%.*s", (int)(strrchr(path, '/') - path), path);
  rmdir(dir);
  return 0;
}

static int put_mark(burrow_env *b, int data, const note *n) {
  char path[PATH_MAX];
  decision d;
  int file = -1, names, rc = path_of(b, n, path);
  if (!rc) rc = find(n, path, &d, &file);
  if (file < 0) return rc;
  const int another = are_apart(data, path);
  if (another) rc = burrow_to_disk(b, data, burrow_disk_sync); /* what this state is safe by may be on its way */
  if (!rc && is_own(b, n)) rc = mark(file, path, &d, n->which);
  if (!rc && another && !(rc = open_names(path, &names))) rc = send(file, names, 1);
  close(file);
  return rc;
}

static int lie_together(const char *a, const char *b) {
  const char *last = strrchr(a, '/');
  const size_t dir = last ? (size_t)(last - a) : 0;
  return strncmp(a, b, dir) == 0 && strrchr(b, '/') == (last ? b + dir : NULL);
}

/* The mark, or that the file is gone. The names around the file of the [later] one are sent after this. A mark that was sent when somebody had just taken the
   file away is in no file that anybody finds. */
static int send_mark(burrow_env *b, const note *n, const note *later) {
  char path[PATH_MAX];
  struct stat it;
  int rc = path_of(b, n, path);
  if (rc) return rc;
  const int file = open(path, O_RDWR | O_CLOEXEC);
  if (file < 0 && errno != ENOENT && errno != ENOTDIR) return errno;
  if (file >= 0) {
    rc = burrow_disk_send(file);
    const int is_there = fstat(file, &it) == 0 && it.st_nlink > 0;
    close(file);
    if (rc || is_there) return rc;
  }
  return later && lie_together(n->path, later->path) ? 0 : send_names(path);
}

/* The note in this place, if it is still the one of that state. Two can be at it at the same time, and there may be another one by then. */
static int has_note(int data, int k, uint64_t id, note *n) { return read_note(data, k, n) && n->state.id == id; }
static void let_go(burrow_env *b, int k, uint64_t id) { atomic_compare_exchange_strong(&b->shared->prepared[k], &id, 0); }

int burrow_settle(burrow_env *b, int data, uint64_t id, int certain) {
  int rc = 0, sent = 0;
  for (int k = 0; !rc && k < BURROW_NOTES; k++) {
    const uint64_t it = atomic_load(&b->shared->prepared[k]);
    note n;
    if (it && it <= id) {
      if (has_note(data, k, it, &n)) rc = put_mark(b, data, &n);
      if (!rc) let_go(b, k, it);
    }
    if (rc || !certain || !read_note(data, k, &n) || n.state.id > id) continue;
    rc = send_mark(b, &n, NULL);
    sent = 1;
  }
  const int ordered = sent ? burrow_to_disk(b, data, burrow_disk_order) : 0;
  return rc ? rc : ordered;
}

/* No decision is needed here any more, and the disk will know that before it hears that the database is gone. */
static int settled(burrow_env *b) {
  uint64_t last = 0;
  for (int k = 0; k < BURROW_NOTES; k++) {
    const uint64_t it = atomic_load(&b->shared->prepared[k]);
    if (it > last) last = it;
  }
  const int rc = last ? burrow_syncer_wait(b, last) : 0;
  return rc ? rc : burrow_settle(b, b->lmdb->me_fd, UINT64_MAX, 1);
}

/* For who has the writer's lock: neither this state nor a later one is going to be there. */
static void not_ready(burrow_env *b, uint64_t id) {
  if (atomic_load(&b->shared->ready) >= id) atomic_store(&b->shared->ready, 0);
  atomic_store(&b->is_deciding, 0);
  for (int k = 0; k < BURROW_NOTES; k++) if (atomic_load(&b->shared->prepared[k]) >= id) atomic_store(&b->shared->prepared[k], 0);
}

/* ---- the commit ------------------------------------------------------------------------------------------------------ */

static burrow_env *env_of(MDB_txn *txn) { return txn->mt_env->me_userctx; }

/* The place of the next note, of the one after it, and so on. The last one is in the place before. */
static int next_place(burrow_env *b, int later) { return (int)((atomic_load(&b->shared->turn) + 1u + (uint32_t)later) % BURROW_NOTES); }

/* Everything but the meta page. It is [over] if LMDB has ended the transaction. */
static int make_ready(MDB_txn *txn, const char *path, uint64_t which, int *over) {
  burrow_env *b = env_of(txn);
  note n;
  const int k = next_place(b, 0);
  const uint64_t there = atomic_load(&b->shared->prepared[k]);
  int rc = b->lmdb->me_psize < PAGE ? MDB_INCOMPATIBLE : 0;
  if (!rc && there) rc = burrow_settle(b, b->lmdb->me_fd, there, 1); /* it is still needed only if something went wrong */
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
  atomic_store(&b->is_deciding, 1);
  atomic_store(&b->shared->ready, n.state.id);
  return 0;
}

/* Those that are to be safe from a power failure come first, and this says how many they are. */
static int safe_first(MDB_txn **txns, int n) {
  int safe = 0;
  for (int k = 0; k < n; k++) {
    MDB_txn *it = txns[k];
    if (!atomic_load(&env_of(it)->shared->syncs)) continue;
    memmove(txns + safe + 1, txns + safe, (size_t)(k - safe) * sizeof *txns);
    txns[safe++] = it;
  }
  return safe;
}

/* What was made ready comes to the disk before the decision. What is on another disk has to be there by now. */
static int send_first(MDB_txn **txns, int safe, int *apart) {
  burrow_env *last = NULL;
  int rc = 0;
  for (int k = 0; k < safe && !rc; k++) {
    burrow_env *b = env_of(txns[k]);
    if (are_apart(b->lmdb->me_fd, env_of(txns[0])->dir)) { rc = burrow_to_disk(b, b->lmdb->me_fd, burrow_disk_sync); *apart = 1; continue; }
    if (last) rc = burrow_to_disk(last, last->lmdb->me_fd, burrow_disk_send);
    last = b;
  }
  return rc || !last ? rc : burrow_to_disk(last, last->lmdb->me_fd, burrow_disk_order);
}

/* The disk has the decision before this one by now, so this database does not need the one before that, nor any that is older. */
static int leave_older(burrow_env *b) {
  const uint64_t it = atomic_load(&b->shared->prepared[next_place(b, 2)]);
  return it ? burrow_settle(b, b->lmdb->me_fd, it, 0) : 0;
}

/* The names are sent with this decision, and most of the time that says that the file of the older one is gone. If somebody takes it away only after this, the
   mark was sent. If the disk fails and does not hear of either, a small file may be left after a power failure, and nothing else is wrong. */
static void send_older(burrow_env *b) {
  const int data = b->lmdb->me_fd;
  note n, latest;
  if (read_note(data, next_place(b, 2), &n) && read_note(data, next_place(b, 0), &latest)) send_mark(b, &n, &latest);
}

int burrow_prepare(MDB_txn **txns, int n, const char *name, int *apart) {
  const int safe = safe_first(txns, n);
  const char *first = env_of(txns[0])->dir;
  const size_t parent = (size_t)(strrchr(first, '/') + 1 - first);
  char path[PATH_MAX], beside[PATH_MAX + 3];
  int rc = 0, over = 0, last = 0, file = -1, names = -1, lost = 0;
  *apart = 0;
  if (snprintf(path, sizeof path, "%s/commit-%s", first, name) >= (int)sizeof path) rc = ENAMETOOLONG;
  snprintf(beside, sizeof beside, "../%s", path + parent);
  for (int k = 0; k < n && !rc; k++) {
    /* those that lie side by side can be moved together */
    const char *dir = env_of(txns[k])->dir;
    const int is_beside = strncmp(dir, first, parent) == 0 && !strchr(dir + parent, '/');
    rc = make_ready(txns[last = k], k == 0 ? path + strlen(first) + 1 : is_beside ? beside : path, (uint64_t)k, &over);
  }
  if (!rc) rc = send_first(txns, safe, apart);
  for (int k = 0; k < n && !rc; k++) rc = leave_older(env_of(txns[k]));
  for (int k = 0; k < safe && !rc; k++) send_older(env_of(txns[k]));
  if (!rc && safe) rc = open_names(path, &names);
  if (!rc) rc = burrow_disk_create(path, &file); /* and not before all notes are in order, for without them nobody would find it */
  const decision d = decision_of(path, (uint64_t)n, (uint64_t)safe, !rc && safe < n ? run_of(file) : 0);
  if (!rc) rc = burrow_disk_put(file, &d, sizeof d, 0);
  if (rc && file >= 0 && can_be_read(file, &d)) { lost = rc; rc = 0; }
  if (rc) {
    if (names >= 0) burrow_disk_close_names(names);
    if (file >= 0) close(file);
    if (file >= 0) take_away(env_of(txns[0]), env_of(txns[0])->lmdb->me_fd, path);
    for (int k = 0; k < n; k++) {
      if (!over || k != last) { burrow_abort(txns[k]); continue; }
      burrow_time_given(env_of(txns[k]));
      burrow_syncer_end(env_of(txns[k]), 0);
    }
    return rc;
  }
  /* from here on there is no way back */
  if (safe) rc = send(file, names, *apart);
  if (rc) lost = rc;
  close(file);
  for (int k = 0; lost && k < safe; k++) burrow_syncer_fail(env_of(txns[k]), lost);
  for (int k = 0; k < n; k++) atomic_fetch_add(&env_of(txns[k])->shared->turn, 1);
  return 0;
}

/* ---- if whoever did that is gone ----------------------------------------------------------------------------------------- */

/* Those that are not to be safe from a power failure need it only as long as the system runs. */
static int mark_others(int file, const decision *d) {
  int rc = 0;
  if (d->safe == d->of || d->run == run_of(file)) return 0;
  for (uint64_t k = d->safe; !rc && k < d->of; k++) rc = put_at(file, d, k);
  return rc;
}

int burrow_decided(burrow_env *b, int data, burrow_state *last) {
  char path[PATH_MAX];
  decision d;
  note n;
  int rc = 0, file, names;
  uint64_t latest = 0;
  for (int k = 0; !rc && k < BURROW_NOTES; k++) {
    if (!read_note(data, k, &n) || n.state.id <= last->id || !burrow_state_fits(data, &n.state)) continue;
    if ((rc = path_of(b, &n, path)) || (rc = find(&n, path, &d, &file))) continue;
    if (file < 0) { if (is_own(b, &n)) rc = take_away(b, data, path); continue; }
    rc = write_again(file, path, &d, &names);
    if (!rc) rc = send(file, names, 1);
    close(file);
    if (!rc) *last = n.state;
  }
  for (int k = 0; !rc && k < BURROW_NOTES; k++) {
    if (!read_note(data, k, &n) || n.state.id > last->id) continue;
    if (n.state.id >= latest) { latest = n.state.id; atomic_store(&b->shared->turn, (uint32_t)k); }
    if ((rc = path_of(b, &n, path)) || (rc = find(&n, path, &d, &file)) || file < 0) continue;
    rc = mark_others(file, &d);
    close(file);
    if (!rc) atomic_store(&b->shared->prepared[k], n.state.id);
  }
  return rc;
}

/* This transaction has the lock now, and would leave the state that was prepared. It is over after this, and the next one goes on from there. What the others
   have by now is put in place here, too, also if the disk has failed. */
static int finish(burrow_env *b, MDB_txn *txn) {
  char path[PATH_MAX];
  decision d;
  note n;
  MDB_meta m;
  int k = 0, rc = 0, file = -1, names;
  const int data = b->lmdb->me_fd, safe = atomic_load(&b->shared->syncs) && !atomic_load(&b->shared->error);
  while (k < BURROW_NOTES - 1 && atomic_load(&b->shared->prepared[k]) != txn->mt_txnid) k++;
  const int knows = has_note(data, k, txn->mt_txnid, &n);
  if (!knows && atomic_load(&b->shared->prepared[k]) == txn->mt_txnid) rc = EIO; /* there was one: whether it is decided is not known */
  if (knows && !(rc = path_of(b, &n, path))) rc = find(&n, path, &d, &file);
  const int decided = file >= 0;
  if (!rc && !decided) {
    if (knows && is_own(b, &n)) rc = take_away(b, data, path);
    not_ready(b, txn->mt_txnid);
  }
  if (decided && safe && !(rc = write_again(file, path, &d, &names))) {
    const int lost = send(file, names, are_apart(data, path));
    if (lost) burrow_syncer_fail(b, lost);
    /* Who has made it may not have come to the marks for those before it. */
    else if (!burrow_to_disk(b, data, burrow_disk_order)) burrow_settle(b, data, txn->mt_txnid - 1, 1);
  }
  if (decided) close(file);
  if (rc || !decided) {
    mdb_txn_abort(txn);
    return rc;
  }
  atomic_store(&b->shared->turn, (uint32_t)k);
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

int burrow_is_coming(burrow_env *b) { return atomic_load(&b->shared->ready) > burrow_newest(b) && !atomic_load(&b->is_deciding); }

/* Those who read can do that, for all who open a file can write to it. They wait for no one: if somebody is alive who does it, they read what was there
   before, and the lock of one who is not is theirs. */
void burrow_put_in_place(burrow_env *b) {
  const uint32_t holder = atomic_load(&b->shared->writer.holder);
  MDB_txn *txn;
  if (!burrow_is_coming(b) || holder == b->writer.me || (holder && burrow_lock_alive(&b->writer, holder))) return;
  if (burrow_begin_write(b, 0, &txn) == 0) burrow_abort(txn);
}
