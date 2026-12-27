/* What lib/lmdb/disk.c does, without its haste, and with a record of all that a power failure could undo. */

#define _GNU_SOURCE 1

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <pthread.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

#include "disk.h"

/* ---- the record ------------------------------------------------------------------------------------------------------ */

/* as in recorder.ml */
enum { WRITTEN, ORDER_BEGUN, ORDER_DONE, SYNC_BEGUN, SYNC_DONE, SENT, FAILED, NAMES_DONE, REMOVED, SAFE };
enum { DATA, NEW, SYNC, DECISION, OTHER };

/* A file of one of the databases in the watched directory, or of the one that it is itself. Its name is from there on. */
typedef struct { int kind, name; } file;
enum { NAMES = 1 << 13, A_NAME = 64 };

/* This process has the record in common with those that it forks. What is done and that it is noted is one thing: only one thread
   of one process is at it, and nobody is killed meanwhile. */
typedef struct { int what, by; file file; off_t at; size_t size, from; } event;
typedef struct {
  _Atomic int busy;
  _Atomic int killer; /* who comes to this moment next is killed then */
  _Atomic size_t last; /* and who does the one with this number, if it is not 0 */
  _Atomic size_t breaks; /* for who does the one with this number the disk is broken from then on */
  _Atomic size_t number;
  int turn, steps, then; /* whose turn it is, or 0 if nobody waits for one; how much is left of it, and what the second one is to do */
  size_t seen;           /* how many events there were when somebody who waits has looked, */
  int64_t since;         /* and since when */
  size_t used;
  int names;
  char name[NAMES][A_NAME];
  event events[1 << 22];
  char data[(size_t)1 << 32];
} record;

static record *all;
static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static char watched[PATH_MAX], run[BURROW_RUN];
static unsigned slow; /* microseconds that the disk may take */
static int broken, saving, changes; /* how often another directory was watched */
static int fails, in_a_row;         /* so many times until the disk fails, or 0, and how often then */
static int full, so_long, refusals, why; /* the same for writes that the system refuses, how many it has, and what it says */
static int there = -1, go_on;       /* whoever waits for the disk next says so there, and goes on when the other one has answered */

static int number_of(const char *name) {
  for (int k = all->names - 1; k >= 0; k--) if (strcmp(all->name[k], name) == 0) return k;
  if (all->names == NAMES || strlen(name) >= A_NAME) { fprintf(stderr, "no room for the name of %s\n", name); abort(); }
  strcpy(all->name[all->names], name);
  return all->names++;
}

static file file_at(const char *path) {
  static const char *const names[] = { "data.mdb", "new.mdb", "sync.mdb" };
  const size_t dir = strlen(watched);
  const char *last = strrchr(path, '/');
  file f = { OTHER, 0 };
  if (!dir || strncmp(path, watched, dir) || path[dir] != '/') return f;
  for (int k = 0; k < DECISION; k++) if (strcmp(last + 1, names[k]) == 0) f.kind = k;
  if (strncmp(last + 1, "commit-", 7) == 0) f.kind = DECISION;
  if (f.kind != OTHER) f.name = number_of(path + dir + 1);
  return f;
}

/* It has one name, whichever way leads to its directory. */
static file file_in(const char *dir, const char *name) {
  char whole[PATH_MAX], path[PATH_MAX + 64];
  if (!realpath(dir, whole)) return (file){ OTHER, 0 };
  snprintf(path, sizeof path, "%s/%s", whole, name);
  return file_at(path);
}

/* What somebody else has removed has no name any more, and nobody finds it after a power failure. Linux would tell its old one, and a word behind that. */
static file file_of(int fd) {
  char path[PATH_MAX] = "";
  struct stat st;
  if (fstat(fd, &st) || !st.st_nlink) return (file){ OTHER, 0 };
#ifdef __APPLE__
  if (fcntl(fd, F_GETPATH, path)) *path = 0;
#else
  char link[64];
  snprintf(link, sizeof link, "/proc/self/fd/%d", fd);
  if (readlink(link, path, sizeof path - 1) < 0) *path = 0;
#endif
  return file_at(path);
}

static void begin(void) {
  if (all) munmap(all, sizeof *all);
  all = mmap(NULL, sizeof *all, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (all == MAP_FAILED) { perror("the record"); abort(); }
}

/* Two processes can take turns: the first one does so many steps, then the second one, and after that both go on as they like. Whoever waits for the other
   does none, so after a while the turn is over all the same. */
enum { A_WHILE = 10000 };
static int which; /* of the two this process is, or 0 */

static int64_t microseconds(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (int64_t)t.tv_sec * 1000000 + t.tv_nsec / 1000;
}

static void look_again(void) { all->seen = atomic_load(&all->number); all->since = microseconds(); }

static void next_turn(void) {
  all->turn = all->turn == 1 && all->then ? 2 : 0;
  all->steps = all->then;
  look_again();
}

static int has_to_wait(void) {
  if (!which || !all->turn || all->turn == which) return 0;
  if (all->seen != atomic_load(&all->number)) look_again();
  if (microseconds() - all->since < A_WHILE) return 1;
  next_turn();
  return all->turn && all->turn != which;
}

static void enter(void) {
  pthread_mutex_lock(&mutex);
  for (;;) {
    for (int nobody = 0; !atomic_compare_exchange_strong(&all->busy, &nobody, 1); nobody = 0) usleep(5);
    if (!has_to_wait()) return;
    atomic_store(&all->busy, 0);
    usleep(20);
  }
}

static void leave(void) {
  atomic_store(&all->busy, 0);
  pthread_mutex_unlock(&mutex);
}

/* On macOS a process goes on for a moment after it has killed itself. Nothing of what it does then would be noted, but others could
   find it. */
static void die(void) {
  atomic_store(&all->busy, 0);
  kill(getpid(), SIGKILL);
  for (;;) pause();
}

static int moment(int what, int file) { return 1 + 4 * what + file; }

/* Which one it is. */
static size_t note(int what, file file, off_t at, const void *data, size_t size) {
  const size_t number = atomic_load(&all->number);
  if (file.kind == OTHER) return number;
  all->events[number] = (event){ what, getpid(), file, at, size, all->used };
  if (size) memcpy(all->data + all->used, data, size);
  all->used += size;
  atomic_store(&all->number, number + 1);
  if (which && all->turn == which && --all->steps == 0) next_turn();
  int killer = moment(what, file.kind);
  size_t last = number + 1, breaks = last;
  if (atomic_compare_exchange_strong(&all->breaks, &breaks, 0)) broken = 1;
  if (atomic_compare_exchange_strong(&all->killer, &killer, 0) || atomic_compare_exchange_strong(&all->last, &last, 0)) die();
  return number;
}

/* sync.mdb has its room from the beginning. */
static int refused(file file) {
  if (file.kind == OTHER || file.kind == SYNC || !full || --full) return 0;
  if (--so_long > 0) full = 1;
  refusals++;
  return why;
}

static int put(int fd, file file, const void *data, size_t size, off_t at) {
  const int rc = refused(file);
  if (rc) return rc;
  if (pwrite(fd, data, size, at) != (ssize_t)size) return errno ? errno : EIO;
  note(WRITTEN, file, at, data, size);
  return 0;
}

static int has_failed(file file) {
  if (broken || file.kind == OTHER || !fails || --fails) return broken;
  if (--in_a_row > 0) fails = 1;
  return 1;
}

/* ---- disk.h ------------------------------------------------------------------------------------------------------------ */

struct burrow_disk { int fd; };

burrow_disk *burrow_disk_open(int fd) {
  burrow_disk *d = malloc(sizeof *d);
  if (d) d->fd = fd;
  return d;
}

void burrow_disk_close(burrow_disk *d) { free(d); }

/* The system can say of a decision that it did not take it, and have it all the same. */
int burrow_disk_put(int fd, const void *data, size_t size, off_t at) {
  static int has_it;
  enter();
  const file file = file_of(fd);
  const int lost = file.kind == DECISION && !broken && has_failed(file);
  int rc = lost && (has_it = !has_it) ? EIO : put(fd, file, data, size, at);
  if (lost) note(FAILED, file, (off_t)atomic_load(&all->number), NULL, 0);
  leave();
  return lost ? EIO : rc;
}

void *burrow_disk_place(burrow_disk *d, size_t size, off_t at) { (void)d; (void)size; (void)at; return NULL; }

int burrow_disk_write(burrow_disk *d, const struct iovec *parts, int n, size_t size, off_t at) {
  int rc = 0;
  enter();
  const file file = file_of(d->fd);
  for (int k = 0; k < n && !rc; at += (off_t)parts[k++].iov_len) rc = put(d->fd, file, parts[k].iov_base, parts[k].iov_len, at);
  leave();
  (void)size;
  return rc;
}

int burrow_disk_publish(burrow_disk *d, const void *meta, size_t size, off_t at) {
  static const uint64_t none = 0;
  const size_t rest = size - sizeof none;
  const char *from = meta;
  int rc = burrow_disk_put(d->fd, &none, sizeof none, at + (off_t)rest);
  if (!rc) rc = burrow_disk_put(d->fd, from, rest, at);
  return rc ? rc : burrow_disk_put(d->fd, from + rest, sizeof none, at + (off_t)rest);
}

/* The system asks the disk for nothing if there is no such file. */
static int is_open(int fd) { return fcntl(fd, F_GETFD) != -1; }

static void wait_for_others(void) {
  char any = 0;
  const int to = there;
  there = -1;
  if (to >= 0 && (write(to, &any, 1) != 1 || read(go_on, &any, 1) != 1)) { perror("others"); abort(); }
}

/* Several may be at it at the same time, and each end says which beginning is its own. */
static int take_time(int fd, int begun, int done) {
  if (!is_open(fd)) return EBADF;
  enter();
  const file file = file_of(fd);
  const int change = changes;
  const size_t from = note(begun, file, 0, NULL, 0);
  if (begun == SYNC_BEGUN && file.kind == SYNC) saving = 1;
  const unsigned time = slow ? (unsigned)rand() % slow : 0;
  leave();
  usleep(time);
  wait_for_others();
  enter();
  const int rc = has_failed(file) ? EIO : 0;
  if (change == changes) note(rc ? FAILED : done, file, (off_t)from, NULL, 0);
  if (change == changes) saving = 0;
  leave();
  return rc;
}

int burrow_disk_order(int fd) { return take_time(fd, ORDER_BEGUN, ORDER_DONE); }
int burrow_disk_sync(int fd) { return take_time(fd, SYNC_BEGUN, SYNC_DONE); }

int burrow_disk_send(int fd) {
  if (!is_open(fd)) return EBADF;
  enter();
  const file file = file_of(fd);
  const int rc = has_failed(file) ? EIO : 0;
  note(rc ? FAILED : SENT, file, (off_t)atomic_load(&all->number), NULL, 0);
  leave();
  return rc;
}

/* It is known by its data file. The names are only sent. */
int burrow_disk_open_names(const char *dir, int *names) {
  enter();
  const file file = file_in(dir, "data.mdb");
  *names = file.kind == OTHER ? NAMES : file.name;
  leave();
  return 0;
}

int burrow_disk_send_names(int names) {
  if (names == NAMES) return 0;
  enter();
  const file data = { DATA, names };
  const int rc = has_failed(data) ? EIO : 0;
  if (!rc) note(NAMES_DONE, data, 0, NULL, 0);
  else {
    char all_of_them[A_NAME];
    const char *slash = strrchr(all->name[names], '/');
    snprintf(all_of_them, sizeof all_of_them, "%.*snames", slash ? (int)(slash + 1 - all->name[names]) : 0, all->name[names]);
    note(FAILED, (file){ DECISION, number_of(all_of_them) }, (off_t)atomic_load(&all->number), NULL, 0);
  }
  leave();
  return rc;
}

void burrow_disk_close_names(int names) { (void)names; }

int burrow_disk_sync_names(const char *dir) {
  int names;
  const int rc = burrow_disk_open_names(dir, &names);
  return rc ? rc : burrow_disk_send_names(names);
}

static file file_that_may_be(const char *path) {
  char dir[PATH_MAX];
  const char *name = strrchr(path, '/') + 1;
  snprintf(dir, sizeof dir, "%.*s", (int)(name - path), path);
  return file_in(dir, name);
}

int burrow_disk_create(const char *path, int *fd) {
  enter();
  const file file = file_that_may_be(path);
  int rc = has_failed(file) ? EIO : refused(file);
  *fd = rc ? -1 : open(path, O_RDWR | O_CREAT | O_EXCL | O_CLOEXEC, 0600);
  if (!rc && *fd < 0) rc = errno;
  note(rc ? FAILED : WRITTEN, file, rc ? (off_t)atomic_load(&all->number) : 0, NULL, 0);
  leave();
  return rc;
}

int burrow_disk_remove(const char *path) {
  enter();
  const file file = file_that_may_be(path);
  const int lost = has_failed(file), rc = lost ? EIO : unlink(path) ? errno : 0;
  /* one that was not there is not gone */
  if (lost || !rc) note(lost ? FAILED : REMOVED, file, lost ? (off_t)atomic_load(&all->number) : 0, NULL, 0);
  leave();
  return rc;
}

/* What the disk is asked for is noted, and nothing else of the file is in memory if it is FAR. Except for a QUICK one, each look at the clock says that it took
   long since the last. */
enum { QUICK, BUSY, FAR };
static struct { off_t at; size_t size; } asked[1 << 16];
static int reading, requests, looks;

void burrow_disk_expect(int fd, off_t at, size_t size) {
  (void)fd;
  if (reading == QUICK) return;
  enter();
  if (requests < (int)(sizeof asked / sizeof *asked)) {
    asked[requests].at = at;
    asked[requests++].size = size;
  }
  leave();
}

int burrow_disk_is_near(const void *map, off_t at) {
  (void)map;
  if (reading == QUICK) return 1;
  int is_near = reading == BUSY;
  enter();
  looks++;
  for (int k = 0; reading == FAR && !is_near && k < requests; k++) is_near = at >= asked[k].at && at < asked[k].at + (off_t)asked[k].size;
  leave();
  return is_near;
}

uint64_t burrow_disk_clock(void) {
  static _Atomic uint64_t time = 1;
  return reading == QUICK ? 1 : (time += 100000000);
}

int burrow_disk_run(int fd, char name[BURROW_RUN]) {
  (void)fd;
  memcpy(name, run, BURROW_RUN);
  return 0;
}

/* ---- for recorder.ml ---------------------------------------------------------------------------------------------------- */

value power_run(value name) {
  memset(run, 0, sizeof run);
  strncpy(run, String_val(name), sizeof run - 1);
  return Val_unit;
}

value power_reading(value how) {
  reading = Int_val(how);
  requests = looks = 0;
  return Val_unit;
}

value power_looks(value unit) { (void)unit; return Val_int(looks); }
value power_asked(value unit) {
  CAMLparam1(unit);
  CAMLlocal2(all, one);
  all = caml_alloc(requests, 0);
  for (int k = 0; k < requests; k++) {
    one = caml_alloc_tuple(2);
    Store_field(one, 0, Val_long(asked[k].at));
    Store_field(one, 1, Val_long(asked[k].size));
    Store_field(all, k, one);
  }
  CAMLreturn(all);
}

value power_broken(value yes) { broken = Bool_val(yes); return Val_unit; }
value power_fail_after(value n, value times) { fails = Int_val(n); in_a_row = Int_val(times); return Val_unit; }
value power_refuse_after(value n, value times, value is_full) {
  enter();
  full = Int_val(n);
  so_long = Int_val(times);
  why = Bool_val(is_full) ? ENOSPC : EIO;
  leave();
  return Val_unit;
}
value power_refusals(value unit) {
  (void)unit;
  enter();
  const int n = refusals;
  full = refusals = 0;
  leave();
  return Val_int(n);
}
value power_slow(value most) { slow = (unsigned)Int_val(most); return Val_unit; }
value power_meanwhile(value to, value from) { there = Int_val(to); go_on = Int_val(from); return Val_unit; }

value power_watch(value dir) {
  strncpy(watched, String_val(dir), sizeof watched - 1);
  changes++;
  saving = 0;
  return Val_unit;
}

value power_stop(value unit) {
  caml_enter_blocking_section();
  enter();
  caml_leave_blocking_section();
  return unit;
}

value power_go_on(value unit) { leave(); return unit; }
value power_saving(value unit) { (void)unit; return Val_bool(saving); }
value power_position(value unit) { (void)unit; return Val_long(atomic_load(&all->number)); }
value power_kill(value what, value file) { atomic_store(&all->killer, moment(Int_val(what), Int_val(file))); return Val_unit; }
static size_t behind(value n) { return n == Val_int(0) ? 0 : atomic_load(&all->number) + (size_t)Long_val(n); }
value power_kill_after(value n) { atomic_store(&all->killer, 0); atomic_store(&all->last, behind(n)); return Val_unit; }
value power_break_after(value n) { atomic_store(&all->breaks, behind(n)); return Val_unit; }
value power_number(value n) { which = Int_val(n); return Val_unit; }
value power_take_turns(value first, value second) {
  enter();
  all->turn = 1;
  all->steps = Int_val(first);
  all->then = Int_val(second);
  look_again();
  leave();
  return Val_unit;
}
value power_killed(value unit) { (void)unit; return Val_bool(!atomic_load(&all->killer)); }
value power_safe(value change) {
  enter();
  note(SAFE, (file){ DATA, number_of("") }, Long_val(change), NULL, 0);
  leave();
  return Val_unit;
}

/* those that are there by now */
value power_events(value unit) {
  CAMLparam1(unit);
  CAMLlocal4(found, one, data, name);
  const size_t number = atomic_load(&all->number);
  found = caml_alloc(number, 0);
  for (size_t k = 0; k < number; k++) {
    const event *e = all->events + k;
    data = caml_alloc_initialized_string(e->size, all->data + e->from);
    name = caml_copy_string(all->name[e->file.name]);
    one = caml_alloc_tuple(6);
    Store_field(one, 0, Val_int(e->what));
    Store_field(one, 1, Val_int(e->file.kind));
    Store_field(one, 2, name);
    Store_field(one, 3, Val_long(e->at));
    Store_field(one, 4, data);
    Store_field(one, 5, Val_int(e->by));
    Store_field(found, k, one);
  }
  CAMLreturn(found);
}

/* nobody else has the record yet */
value power_forget(value unit) {
  pthread_mutex_lock(&mutex);
  begin();
  pthread_mutex_unlock(&mutex);
  return unit;
}
