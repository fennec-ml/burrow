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

/* as in recorder.ml, but for the first */
enum { NOTHING, WRITTEN, ORDER_BEGUN, ORDER_DONE, SYNC_BEGUN, SYNC_DONE, NAMES_DONE, SAFE };
enum { DATA, NEW, SYNC, OTHER };

/* This process has the record in common with those that it forks. Each takes a place in it for what it has just done, and if it
   is killed meanwhile, nothing is there. */
typedef struct { _Atomic int what; int file; off_t at; size_t size, from; } event;
typedef struct {
  _Atomic size_t number, used;
  _Atomic int killer; /* who does this next, to that file, is killed when he has */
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

static void note(int what, int file, off_t at, const void *data, size_t size) {
  if (file == OTHER) return;
  event *e = all->events + atomic_fetch_add(&all->number, 1);
  e->file = file;
  e->at = at;
  e->size = size;
  e->from = atomic_fetch_add(&all->used, size);
  if (size) memcpy(all->data + e->from, data, size);
  atomic_store(&e->what, what);
  int killer = 4 * what + file;
  if (atomic_compare_exchange_strong(&all->killer, &killer, 0)) kill(getpid(), SIGKILL);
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
  pthread_mutex_lock(&mutex);
  const int rc = put(fd, file_of(fd), data, size, at);
  pthread_mutex_unlock(&mutex);
  return rc;
}

void *burrow_disk_place(burrow_disk *d, size_t size, off_t at) { (void)d; (void)size; (void)at; return NULL; }

int burrow_disk_write(burrow_disk *d, const struct iovec *parts, int n, size_t size, off_t at) {
  int rc = 0;
  pthread_mutex_lock(&mutex);
  const int file = file_of(d->fd);
  for (int k = 0; k < n && !rc; at += (off_t)parts[k++].iov_len) rc = put(d->fd, file, parts[k].iov_base, parts[k].iov_len, at);
  pthread_mutex_unlock(&mutex);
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

static int take_time(int fd, int begun, int done) {
  pthread_mutex_lock(&mutex);
  const int file = file_of(fd), change = changes;
  note(begun, file, 0, NULL, 0);
  if (begun == SYNC_BEGUN && file == SYNC) saving = 1;
  const unsigned pause = slow ? (unsigned)rand() % slow : 0;
  pthread_mutex_unlock(&mutex);
  usleep(pause);
  pthread_mutex_lock(&mutex);
  const int rc = broken ? EIO : 0;
  if (!rc && change == changes) note(done, file, 0, NULL, 0);
  if (change == changes) saving = 0;
  pthread_mutex_unlock(&mutex);
  return rc;
}

int burrow_disk_order(int fd) { return take_time(fd, ORDER_BEGUN, ORDER_DONE); }
int burrow_disk_sync(int fd) { return take_time(fd, SYNC_BEGUN, SYNC_DONE); }

int burrow_disk_sync_names(const char *dir) {
  pthread_mutex_lock(&mutex);
  if (strcmp(dir, watched) == 0) note(NAMES_DONE, DATA, 0, NULL, 0);
  pthread_mutex_unlock(&mutex);
  return 0;
}

void burrow_disk_run(int fd, char name[BURROW_RUN]) {
  (void)fd;
  memcpy(name, run, BURROW_RUN);
}

/* ---- for recorder.ml ---------------------------------------------------------------------------------------------------- */

value power_run(value name) {
  memset(run, 0, sizeof run);
  strncpy(run, String_val(name), sizeof run - 1);
  return Val_unit;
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
  pthread_mutex_lock(&mutex);
  caml_leave_blocking_section();
  return unit;
}

value power_go_on(value unit) { pthread_mutex_unlock(&mutex); return unit; }
value power_saving(value unit) { (void)unit; return Val_bool(saving); }
value power_position(value unit) { (void)unit; return Val_long(atomic_load(&all->number)); }
value power_kill(value what, value file) { atomic_store(&all->killer, 4 * (Int_val(what) + 1) + Int_val(file)); return Val_unit; }
value power_killed(value unit) { (void)unit; return Val_bool(!atomic_load(&all->killer)); }
value power_safe(value change) { note(SAFE, DATA, Long_val(change), NULL, 0); return Val_unit; }

/* whoever writes in this process waits meanwhile */
value power_events(value unit) {
  CAMLparam1(unit);
  CAMLlocal3(found, one, data);
  pthread_mutex_lock(&mutex);
  const size_t number = atomic_load(&all->number);
  size_t there = 0;
  for (size_t k = 0; k < number; k++) there += atomic_load(&all->events[k].what) != NOTHING;
  found = caml_alloc(there, 0);
  for (size_t k = 0, n = 0; n < there; k++) {
    const event *e = all->events + k;
    const int what = atomic_load(&e->what);
    if (what == NOTHING) continue;
    data = caml_alloc_initialized_string(e->size, all->data + e->from);
    one = caml_alloc_tuple(4);
    Store_field(one, 0, Val_int(what - 1));
    Store_field(one, 1, Val_int(e->file));
    Store_field(one, 2, Val_long(e->at));
    Store_field(one, 3, data);
    Store_field(found, n++, one);
  }
  pthread_mutex_unlock(&mutex);
  CAMLreturn(found);
}

value power_forget(value unit) {
  pthread_mutex_lock(&mutex);
  begin();
  pthread_mutex_unlock(&mutex);
  return unit;
}
