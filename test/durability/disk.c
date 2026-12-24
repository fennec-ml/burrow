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
#include <unistd.h>

#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

#include "disk.h"

/* ---- the record ------------------------------------------------------------------------------------------------------ */

/* as in recorder.ml */
enum { WRITTEN, ORDER_BEGUN, ORDER_DONE, SYNC_BEGUN, SYNC_DONE, NAMES_DONE, SAFE };
enum { DATA, NEW, SYNC, OTHER };

/* This process has the record in common with those that it forks. What is done and that it is noted is one thing: only one thread
   of one process is at it, and nobody is killed meanwhile. */
typedef struct { int what, file; off_t at; size_t size, from; } event;
typedef struct {
  _Atomic int busy;
  _Atomic int killer; /* who comes to this moment next is killed then */
  _Atomic size_t number;
  size_t used;
  event events[1 << 22];
  char data[(size_t)1 << 32];
} record;

static record *all;
static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static char watched[PATH_MAX], run[BURROW_RUN];
static unsigned slow; /* microseconds that the disk may take */
static int broken, saving, changes; /* how often another directory was watched */

static int file_of(int fd) {
  char path[PATH_MAX] = "";
#ifdef __APPLE__
  if (fcntl(fd, F_GETPATH, path)) return OTHER;
#else
  char link[64];
  snprintf(link, sizeof link, "/proc/self/fd/%d", fd);
  if (readlink(link, path, sizeof path - 1) < 0) return OTHER;
#endif
  const size_t dir = strlen(watched);
  if (!dir || strncmp(path, watched, dir) || path[dir] != '/') return OTHER;
  const char *name = path + dir + 1;
  static const char *const names[] = { "data.mdb", "new.mdb", "sync.mdb" };
  for (int k = 0; k < OTHER; k++) if (strcmp(name, names[k]) == 0) return k;
  return OTHER;
}

static void begin(void) {
  if (all) munmap(all, sizeof *all);
  all = mmap(NULL, sizeof *all, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (all == MAP_FAILED) { perror("the record"); abort(); }
}

static void enter(void) {
  pthread_mutex_lock(&mutex);
  for (int nobody = 0; !atomic_compare_exchange_strong(&all->busy, &nobody, 1); nobody = 0) usleep(5);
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

static void note(int what, int file, off_t at, const void *data, size_t size) {
  if (file == OTHER) return;
  const size_t number = atomic_load(&all->number);
  all->events[number] = (event){ what, file, at, size, all->used };
  if (size) memcpy(all->data + all->used, data, size);
  all->used += size;
  atomic_store(&all->number, number + 1);
  int killer = moment(what, file);
  if (atomic_compare_exchange_strong(&all->killer, &killer, 0)) die();
}

static int put(int fd, int file, const void *data, size_t size, off_t at) {
  if (pwrite(fd, data, size, at) != (ssize_t)size) return errno ? errno : EIO;
  note(WRITTEN, file, at, data, size);
  return 0;
}

/* ---- disk.h ------------------------------------------------------------------------------------------------------------ */

struct burrow_disk { int fd; };

burrow_disk *burrow_disk_open(int fd) {
  burrow_disk *d = malloc(sizeof *d);
  if (d) d->fd = fd;
  return d;
}

void burrow_disk_close(burrow_disk *d) { free(d); }

int burrow_disk_put(int fd, const void *data, size_t size, off_t at) {
  enter();
  const int rc = put(fd, file_of(fd), data, size, at);
  leave();
  return rc;
}

void *burrow_disk_place(burrow_disk *d, size_t size, off_t at) { (void)d; (void)size; (void)at; return NULL; }

int burrow_disk_write(burrow_disk *d, const struct iovec *parts, int n, size_t size, off_t at) {
  int rc = 0;
  enter();
  const int file = file_of(d->fd);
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

/* Several processes may be at it at the same time, and each has its own beginning and end. */
static int take_time(int fd, int begun, int done) {
  enter();
  const int file = file_of(fd), change = changes;
  note(begun, file, getpid(), NULL, 0);
  if (begun == SYNC_BEGUN && file == SYNC) saving = 1;
  const unsigned time = slow ? (unsigned)rand() % slow : 0;
  leave();
  usleep(time);
  enter();
  const int rc = broken ? EIO : 0;
  if (!rc && change == changes) note(done, file, getpid(), NULL, 0);
  if (change == changes) saving = 0;
  leave();
  return rc;
}

int burrow_disk_order(int fd) { return take_time(fd, ORDER_BEGUN, ORDER_DONE); }
int burrow_disk_sync(int fd) { return take_time(fd, SYNC_BEGUN, SYNC_DONE); }

int burrow_disk_sync_names(const char *dir) {
  enter();
  if (strcmp(dir, watched) == 0) note(NAMES_DONE, DATA, 0, NULL, 0);
  leave();
  return 0;
}

/* What the disk is asked for is noted, and nothing else of the file is in memory if it is FAR. Except for a QUICK one, each look at the clock says that it took
   long since the last. */
enum { QUICK, BUSY, FAR };
static struct { off_t at; size_t size; } asked[1 << 16];
static int reading, requests, looks;

void burrow_disk_expect(int fd, off_t at, size_t size) {
  (void)fd;
  if (reading == QUICK || requests == sizeof asked / sizeof *asked) return;
  asked[requests].at = at;
  asked[requests++].size = size;
}

int burrow_disk_is_near(const void *map, off_t at) {
  (void)map;
  if (reading == QUICK) return 1;
  looks++;
  for (int k = 0; reading == FAR && k < requests; k++) if (at >= asked[k].at && at < asked[k].at + (off_t)asked[k].size) return 1;
  return reading == BUSY;
}

uint64_t burrow_disk_clock(void) {
  static uint64_t time = 1;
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
value power_slow(value most) { slow = (unsigned)Int_val(most); return Val_unit; }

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
value power_killed(value unit) { (void)unit; return Val_bool(!atomic_load(&all->killer)); }
value power_safe(value change) {
  enter();
  note(SAFE, DATA, Long_val(change), NULL, 0);
  leave();
  return Val_unit;
}

/* those that are there by now */
value power_events(value unit) {
  CAMLparam1(unit);
  CAMLlocal3(found, one, data);
  const size_t number = atomic_load(&all->number);
  found = caml_alloc(number, 0);
  for (size_t k = 0; k < number; k++) {
    const event *e = all->events + k;
    data = caml_alloc_initialized_string(e->size, all->data + e->from);
    one = caml_alloc_tuple(4);
    Store_field(one, 0, Val_int(e->what));
    Store_field(one, 1, Val_int(e->file));
    Store_field(one, 2, Val_long(e->at));
    Store_field(one, 3, data);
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
