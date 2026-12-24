/* When what was written comes to the disk.

   A commit that does not wait for the disk outlives its process: the system has it. But if the power fails, the disk may
   have a meta page by then and not all of the pages that it leads to, and the file is broken. So a thread saves a state of
   the database from time to time. It sends all that was written to the disk, then it records the meta page of the state in
   another file, sync.mdb, and sends that to the disk, too. From then on until a later state is saved, no page of this one
   is used again, for which it is entered as a reader. After a power failure its meta page is put back.

   sync.mdb has room for two records. The older one makes room for the next, so that one of them is always whole. The first
   page is not a record, but memory that the processes share which have the file open. */

#define _GNU_SOURCE 1

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <signal.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

#include "env.h"

enum { PART = 16384, PAUSE = 100, PATIENCE = 5000 /* milliseconds */, A_DAY = 86400 };

typedef struct { uint64_t kind; burrow_state state; uint64_t sum; } record;

#define KIND 0x31636e79534b5242u /* "BRKSync1" */

/* ---- records ------------------------------------------------------------------------------------------------------- */

static off_t place(int k) { return (off_t)(k + 1) * PART; }
static uint64_t sum_of(const record *r) { return burrow_sum(BURROW_SUM, r, offsetof(record, sum)); }

static int read_record(burrow_env *b, int k, record *r) {
  return pread(b->file, r, sizeof *r, place(k)) == sizeof *r && r->kind == KIND && r->sum == sum_of(r);
}

static uint64_t synced(burrow_env *b) { return atomic_load(&b->shared->synced); }
static int failed(burrow_env *b) { return (int)atomic_load(&b->shared->error); }

static int free_place(burrow_env *b) { return synced(b) && atomic_load(&b->shared->recorded[0]) == synced(b); }

/* The record is written, and after this the disk has it. One that is there already is written once more if nobody knows whether the disk has it: if that has
   failed to take it, the system may say the next time that there is nothing left to do. */
static int make_certain(burrow_env *b, const record *r, int k) {
  int rc = burrow_disk_put(b->file, r, sizeof *r, place(k));
  if (!rc) rc = burrow_disk_sync(b->file);
  if (!rc) atomic_store(&b->shared->synced, r->state.id);
  return rc;
}

/* With the recorder's lock, or if nobody else has the file open. If a process was killed in here, the disk may have its record or not. It is not to be
   written over before that is certain: then it could still be there after a power failure, but the pages of its state would not be. */
static int record_state(burrow_env *b, record *r) {
  record left;
  int rc = 0, k = free_place(b);
  const uint64_t there = atomic_load(&b->shared->recorded[k]);
  if (there > synced(b) && read_record(b, k, &left) && left.state.id == there) {
    rc = make_certain(b, &left, k);
    k = free_place(b);
  }
  if (!rc && synced(b) < r->state.id) {
    r->kind = KIND;
    r->sum = sum_of(r);
    atomic_store(&b->shared->recorded[k], r->state.id);
    rc = make_certain(b, r, k);
  }
  return rc;
}

/* None of the records counts any more. Without them, the file has to be whole as it is; so it is synced first. And the
   older one goes first, for its pages may have been used again since the other was made. Before that the disk has to have
   the newer one: whoever made it may have been killed too soon to know. If this process is killed in here, nothing is
   certain, and the next one finds that there was something: in the records, or in [recorded]. */
static int forget(burrow_env *b, int data) {
  static const record none;
  burrow_shared *s = b->shared;
  record r[2];
  int rc = 0;
  burrow_lock_take(&b->recorder, 1);
  const int first = read_record(b, 0, &r[0]), second = read_record(b, 1, &r[1]);
  const int newer = second && (!first || r[1].state.id > r[0].state.id);
  if (first || second || atomic_load(&s->recorded[0]) || atomic_load(&s->recorded[1])) {
    rc = burrow_to_disk(b, data, burrow_disk_sync);
    if (!rc && (first || second)) rc = make_certain(b, &r[newer], newer);
    if (!rc) rc = burrow_disk_put(b->file, &none, sizeof none, place(!newer));
    if (!rc) rc = burrow_disk_order(b->file);
    if (!rc) atomic_store(&s->synced, 0);
    if (!rc) rc = burrow_disk_put(b->file, &none, sizeof none, place(newer));
    if (!rc) rc = burrow_disk_sync(b->file);
  }
  if (!rc) {
    atomic_store(&s->synced, 0);
    for (int k = 0; k < 2; k++) atomic_store(&s->recorded[k], 0);
  }
  burrow_lock_give(&b->recorder);
  return rc;
}

/* ---- saving a state ------------------------------------------------------------------------------------------------ */

static int data_file(burrow_env *b) {
  int fd;
  mdb_env_get_fd(b->lmdb, &fd);
  return fd;
}

static int save(burrow_env *b) {
  record r;
  int rc = burrow_begin_read(b, &b->next);
  if (rc) return rc;
  memset(&r, 0, sizeof r);
  burrow_state_of(b->next, &r.state);
  if (r.state.id > synced(b)) {
    rc = burrow_to_disk(b, data_file(b), burrow_disk_order);
    burrow_lock_take(&b->recorder, 1);
    if (!rc) rc = failed(b);
    if (!rc) rc = record_state(b, &r);
    if (rc) burrow_syncer_fail(b, rc); /* before another one takes for good what is left here */
    burrow_lock_give(&b->recorder);
  }
  pthread_mutex_lock(&b->mutex);
  if (!rc && b->pinned) burrow_pin(b->pin, r.state.id);
  pthread_cond_broadcast(&b->done); /* nobody has to wait for the rest */
  pthread_mutex_unlock(&b->mutex);
  if (!rc) burrow_settle(b, data_file(b), synced(b), 0); /* if it cannot now, it can the next time */
  mdb_txn_reset(b->next);
  return rc;
}

/* When the disk has failed, nobody knows which pages it has, and the system may say the next time that it has them all. So no
   more is written, and who opens the file next goes back to the last state that was saved. */
void burrow_syncer_fail(burrow_env *b, int rc) { atomic_store(&b->shared->error, (uint32_t)rc); }

/* The system says only once that something was lost, and of two who ask at the same time only one may hear of it. So they go one after the other. */
int burrow_to_disk(burrow_env *b, int file, int (*trip)(int)) {
  burrow_lock_take(&b->trips, 1);
  int rc = failed(b);
  if (rc == EINPROGRESS) rc = 0; /* it is being opened, and nobody else is there */
  if (!rc && (rc = trip(file))) burrow_syncer_fail(b, rc);
  burrow_lock_give(&b->trips);
  return rc;
}

static int64_t milliseconds(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (int64_t)t.tv_sec * 1000 + t.tv_nsec / 1000000;
}

/* Waits to be woken, but no longer than that, by a clock that nobody sets. Says whether it was woken. */
static int nap(burrow_env *b, int64_t ms) {
  struct timespec t = { ms / 1000, ms % 1000 * 1000000 };
#ifdef __APPLE__
  return pthread_cond_timedwait_relative_np(&b->wake, &b->mutex, &t) != ETIMEDOUT;
#else
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  t.tv_sec += now.tv_sec + (now.tv_nsec + t.tv_nsec) / 1000000000;
  t.tv_nsec = (now.tv_nsec + t.tv_nsec) % 1000000000;
  return pthread_cond_timedwait(&b->wake, &b->mutex, &t) != ETIMEDOUT;
#endif
}

static void unpin(burrow_env *b) {
  if (!b->pinned || b->writing || b->written > synced(b)) return;
  burrow_pin(b->pin, 0);
  b->pinned = 0;
}

/* There may be thousands of databases in which nobody writes for hours, so the thread ends when there was nothing to do for a
   while. The next one who writes finds that nothing is pinned, and starts another. */
static void *syncing(void *env) {
  burrow_env *b = env;
  int64_t since = 0;
  pthread_mutex_lock(&b->mutex);
  while (!b->stop) {
    unpin(b); /* another process may have saved it all */
    pthread_cond_broadcast(&b->done);
    const int wanted = b->wanted > synced(b), unsaved = b->written > synced(b);
    const int64_t left = since + PAUSE - milliseconds();
    if (!wanted && !unsaved) {
      b->asleep = 1;
      const int woken = nap(b, PATIENCE);
      b->asleep = 0;
      since = milliseconds();
      if (!woken && !b->stop && !b->pinned && b->wanted <= synced(b)) { b->life = OVER; break; }
    } else if (!wanted && left > 0) {
      nap(b, left);
    } else {
      since = milliseconds();
      pthread_mutex_unlock(&b->mutex);
      const int rc = save(b);
      pthread_mutex_lock(&b->mutex);
      if (rc) { burrow_syncer_fail(b, rc); b->written = b->wanted = 0; }
    }
  }
  pthread_mutex_unlock(&b->mutex);
  return NULL;
}

static int start(burrow_env *b) {
  sigset_t all, before;
  if (b->life == RUNNING) return 0;
  if (b->life == OVER) pthread_join(b->thread, NULL);
  sigfillset(&all);
  pthread_sigmask(SIG_SETMASK, &all, &before);
  const int rc = pthread_create(&b->thread, NULL, syncing, b);
  pthread_sigmask(SIG_SETMASK, &before, NULL);
  b->life = rc ? NONE : RUNNING;
  return rc ? ENOMEM : 0;
}

/* with the mutex */
static int wait_for(burrow_env *b, uint64_t id) {
  int rc;
  while (!(rc = failed(b)) && synced(b) < id) {
    if (b->wanted < id) b->wanted = id;
    pthread_cond_signal(&b->wake);
    pthread_cond_wait(&b->done, &b->mutex);
  }
  return rc;
}

/* ---- for who writes, and who waits ----------------------------------------------------------------------------------- */

/* What a reader needs is taken before a state is to be saved, for these two can be told that there is none. The thread can only say that it
   has failed, as if that had been the disk. */
static int reserve(burrow_env *b, MDB_txn **reader) {
  if (*reader) return 0;
  const int rc = burrow_begin_read(b, reader);
  if (!rc) mdb_txn_reset(*reader);
  return rc;
}

/* Each process that writes keeps the pages of the last saved state itself, for all others can end any time. So whoever
   wrote before has kept them, too. Only if nothing was saved yet, the newest state has to be, before it is changed. */
static int pin(burrow_env *b, uint64_t newest, int wait) {
  int rc = start(b);
  if (rc || (rc = reserve(b, &b->pin)) || (rc = reserve(b, &b->next))) return rc;
  uint64_t id = synced(b);
  if (!id) {
    if (!wait) return EBUSY;
    if ((rc = wait_for(b, newest))) return rc;
    id = newest;
  }
  burrow_pin(b->pin, id);
  b->pinned = 1;
  return 0;
}

int burrow_syncer_begin(burrow_env *b, uint64_t newest, int wait) {
  burrow_shared *s = b->shared;
  int rc = failed(b);
  if (rc) return rc;
  if (!atomic_load(&s->syncs)) {
    if (atomic_load(&s->recorded[0]) || atomic_load(&s->recorded[1])) rc = forget(b, data_file(b));
    if (rc) burrow_syncer_fail(b, rc);
    else burrow_settle(b, data_file(b), newest, 0);
    return rc;
  }
  pthread_mutex_lock(&b->mutex);
  if (b->pinned || !(rc = pin(b, newest, wait))) b->writing = 1;
  pthread_mutex_unlock(&b->mutex);
  return rc;
}

void burrow_syncer_end(burrow_env *b, uint64_t id) {
  if (!b->writing) return;
  pthread_mutex_lock(&b->mutex);
  b->writing = 0;
  if (id) b->written = id;
  if (id && b->asleep) pthread_cond_signal(&b->wake);
  unpin(b);
  pthread_mutex_unlock(&b->mutex);
}

/* If this cannot be done now, the next one who writes does it. */
void burrow_syncer_adopt(burrow_env *b, uint64_t id) {
  if (!atomic_load(&b->shared->syncs)) return;
  burrow_settle(b, data_file(b), synced(b), 0); /* who has decided may have saved it, and not have come any further */
  pthread_mutex_lock(&b->mutex);
  if (id > synced(b) && id > b->written && !start(b) && !reserve(b, &b->next)) {
    b->written = id;
    pthread_cond_signal(&b->wake);
  }
  pthread_mutex_unlock(&b->mutex);
}

int burrow_syncer_wait(burrow_env *b, uint64_t id) {
  int rc = failed(b);
  if (!atomic_load(&b->shared->syncs)) {
    int names;
    if (rc || (rc = burrow_disk_open_names(b->dir, &names))) return rc;
    rc = burrow_to_disk(b, names, burrow_disk_send_names);
    burrow_disk_close_names(names);
    return rc ? rc : burrow_to_disk(b, data_file(b), burrow_disk_sync);
  }
  pthread_mutex_lock(&b->mutex);
  rc = start(b);
  if (!rc) rc = reserve(b, &b->next);
  if (!rc) rc = wait_for(b, id);
  pthread_mutex_unlock(&b->mutex);
  return rc;
}

int burrow_syncer_stop(burrow_env *b, int wanted) {
  int rc = 0;
  if (b->life != NONE) {
    pthread_mutex_lock(&b->mutex);
    if (b->syncs && wanted) rc = wait_for(b, b->written);
    b->stop = 1;
    pthread_cond_signal(&b->wake);
    pthread_mutex_unlock(&b->mutex);
    pthread_join(b->thread, NULL);
    b->life = NONE;
    b->stop = 0;
  }
  if (b->pin) mdb_txn_abort(b->pin);
  if (b->next) mdb_txn_abort(b->next);
  b->pin = b->next = NULL;
  return rc;
}

/* ---- opening -------------------------------------------------------------------------------------------------------- */

static int open_in(const char *dir, const char *name, int flags) {
  char path[PATH_MAX];
  if (snprintf(path, sizeof path, "%s/%s", dir, name) >= (int)sizeof path) { errno = ENAMETOOLONG; return -1; }
  return open(path, O_RDWR | O_CLOEXEC | flags, 0600);
}

/* The last state that was saved, if this data file has it: -1 if not. */
static int last_saved(burrow_env *b, int data, record *last) {
  record r;
  int found = -1;
  for (int k = 0; k < 2; k++)
    if (read_record(b, k, &r) && (found < 0 || r.state.id > last->state.id)) { *last = r; found = k; }
  return found >= 0 && burrow_state_fits(data, &last->state) ? found : -1;
}

static int is_recorded(burrow_env *b, uint64_t id) {
  record r;
  for (int k = 0; k < 2; k++) if (read_record(b, k, &r) && r.state.id == id) return 1;
  return 0;
}

/* What the disk has failed to take may be in the memory of the system only, and count as done there. */
static int write_again(int data) {
  char part[PART];
  ssize_t size = 0;
  int rc = 0;
  for (off_t at = 0; !rc && (size = pread(data, part, sizeof part, at)) > 0; at += size) rc = burrow_disk_put(data, part, (size_t)size, at);
  return size < 0 ? errno : rc;
}

/* If the system still has all that was written to the file, there is nothing to do. If it was started anew since, or if the disk has failed, the last state
   that was saved counts, or all that the file has if none was. */
static int come_back(burrow_env *b, int data, const char run[BURROW_RUN]) {
  burrow_shared *s = b->shared;
  record last;
  int rc = 0;
  const int k = last_saved(b, data, &last), is_new = run[0] && memcmp(run, s->run, BURROW_RUN) != 0, has_failed = !is_new && failed(b);
  if (run[0] && !is_new && !has_failed) return k < 0 || (synced(b) && !is_recorded(b, synced(b))) ? forget(b, data) : 0;
  /* If this process is killed in here, the next one has all of this to do again: for that one it is as if the disk had failed. */
  uint32_t here = EINPROGRESS;
  atomic_store(&s->error, here);
  memcpy(s->run, run, sizeof s->run);
  atomic_store(&s->ready, 0);
  for (int n = 0; n < BURROW_NOTES; n++) atomic_store(&s->prepared[n], 0);
  if (k < 0) {
    /* There is no way back from what the file has. If only the disk has failed there may be one forward: all that was written is there, and with it a state that
       was decided and not put in place yet. After a power failure nobody knows how much of that there is. */
    last.state.id = has_failed ? burrow_state_newest(data) : UINT64_MAX;
    if (has_failed) rc = write_again(data);
    if (!rc) rc = forget(b, data);
  } else {
    for (int n = 0; n < 2; n++) atomic_store(&s->recorded[n], n == k ? last.state.id : 0);
    if (is_new) atomic_store(&s->synced, last.state.id); /* it was read from the disk */
    else rc = make_certain(b, &last, k); /* or somebody was killed before the disk had it, or that has failed; and not every system says when it was started */
  }
  const uint64_t known = last.state.id;
  if (!rc) rc = burrow_decided(b, data, &last.state);
  if (!rc && k >= 0) rc = record_state(b, &last);
  if (!rc && (k >= 0 || last.state.id != known)) rc = burrow_state_restore(data, &last.state, has_failed);
  if (rc) return rc;
  burrow_settle(b, data, last.state.id, 1);
  atomic_compare_exchange_strong(&s->error, &here, 0);
  return 0;
}

/* The file gets its name when it is whole, so that there never is a part of one. */
static int make_data(burrow_env *b) {
  char from[PATH_MAX], to[PATH_MAX];
  const int file = open_in(b->dir, "new.mdb", O_CREAT | O_TRUNC);
  if (file < 0) return errno;
  int rc = burrow_state_begin(file);
  if (!rc && b->syncs) rc = burrow_disk_sync(file);
  close(file);
  snprintf(from, sizeof from, "%s/new.mdb", b->dir);
  snprintf(to, sizeof to, "%s/data.mdb", b->dir);
  return !rc && rename(from, to) ? errno : rc;
}

/* Nobody else has the file open. */
static int first_of_all(burrow_env *b) {
  burrow_shared *s = b->shared;
  char run[BURROW_RUN];
  int rc = 0, data;
  memset(&s->readers, 0, sizeof s->readers);
  memset(&s->writer, 0, sizeof s->writer);
  memset(&s->recorder, 0, sizeof s->recorder);
  memset(&s->trips, 0, sizeof s->trips);
  atomic_store(&s->syncs, 0);
  atomic_store(&s->waits, 0);
  atomic_store(&s->giving, 0);
  if (atomic_load(&s->settled) >> 30 /* Clock.bits */ > (uint64_t)time(NULL) + A_DAY) atomic_store(&s->settled, 0); /* no clock has said that */
  data = open_in(b->dir, "data.mdb", 0);
  if (data < 0 ? errno == ENOENT : burrow_state_none(data)) {
    if (data >= 0) close(data);
    if ((rc = make_data(b))) return rc;
    data = open_in(b->dir, "data.mdb", 0);
  }
  if (data < 0) return errno;
  if (!(rc = burrow_disk_run(data, run))) rc = come_back(b, data, run);
  if (!rc) rc = burrow_state_look(data, b->most);
  close(data);
  return rc;
}

static void prepare(burrow_env *b) {
  pthread_condattr_t clock;
  pthread_condattr_init(&clock);
#ifndef __APPLE__
  pthread_condattr_setclock(&clock, CLOCK_MONOTONIC);
#endif
  pthread_mutex_init(&b->mutex, NULL);
  pthread_cond_init(&b->wake, &clock);
  pthread_cond_init(&b->done, NULL);
  pthread_condattr_destroy(&clock);
}

static int gate(burrow_env *b, short type) {
  struct flock l;
  memset(&l, 0, sizeof l);
  l.l_type = type;
  l.l_whence = SEEK_SET;
  l.l_len = 1;
  while (fcntl(b->file, F_SETLKW, &l)) if (errno != EINTR) return errno;
  return 0;
}

int burrow_syncer_enter(burrow_env *b) {
  for (;;) {
    struct stat s;
    if (!b->file) {
      const int file = open_in(b->dir, "sync.mdb", O_CREAT);
      if (file < 0) return errno;
      b->file = file;
    }
    const int rc = gate(b, F_WRLCK);
    if (rc || fstat(b->file, &s) || s.st_nlink) return rc;
    close(b->file); /* it was removed while we waited */
    b->file = 0;
  }
}

void burrow_syncer_leave(burrow_env *b) { if (b->file) gate(b, F_UNLCK); }

int burrow_syncer_open(burrow_env *b, int locks, uint32_t me, int first) {
  static const char part[PART];
  struct stat st;
  if (fstat(b->file, &st)) return errno;
  /* That there is room for it on the disk is found out now, and not when something has to be saved. After a power failure the file can end with a record. */
  for (off_t at = st.st_size, end; first && at < place(2); at = end) {
    end = (at / PART + 1) * PART;
    const int rc = burrow_disk_put(b->file, part, (size_t)(end - at), at);
    if (rc) return rc;
  }
  void *map = mmap(NULL, sizeof *b->shared, PROT_READ | PROT_WRITE, MAP_SHARED, b->file, 0);
  if (map == MAP_FAILED) return errno;
  b->shared = map;
  prepare(b);
  b->readers = (burrow_lock){ &b->shared->readers, locks, me };
  b->writer = (burrow_lock){ &b->shared->writer, locks, me };
  b->recorder = (burrow_lock){ &b->shared->recorder, locks, me };
  b->trips = (burrow_lock){ &b->shared->trips, locks, me };
  int rc = first ? first_of_all(b) : 0;
  /* As long as nothing was saved, the names of the files are not certain either. That takes an open directory, and there may be no
     room for that among the files of the process when somebody waits for the disk. */
  if (!rc && b->syncs && !synced(b)) rc = burrow_disk_sync_names(b->dir);
  uint32_t none = 0;
  if (!rc && b->syncs) atomic_compare_exchange_strong(&b->shared->syncs, &none, first && synced(b) ? BURROW_SAFE : BURROW_WANTED);
  return rc;
}

void burrow_syncer_close(burrow_env *b) {
  if (!b->shared) return;
  pthread_mutex_destroy(&b->mutex);
  pthread_cond_destroy(&b->wake);
  pthread_cond_destroy(&b->done);
  munmap(b->shared, sizeof *b->shared);
  b->shared = NULL;
}
