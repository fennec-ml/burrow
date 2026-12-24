/* What the processes that have a database open tell each other, so that none of them has to look again and again.

   Whoever waits for something new says so in the memory that they share, and watches the lock file: the system has a queue
   for what is written to a file, which can be waited for like a socket. Whoever has written something looks whether another
   process waits, and only then writes to the lock file, too: its first byte, as it is.

   What is written gets a time, later than all before it, a moment before it can be seen. Whoever wants to know up to which
   time everything was seen has to hear of that moment. So the writer says that it gives a time, and gives a later one
   than anybody was told to be settled. */

#define _GNU_SOURCE 1

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdio.h>
#include <unistd.h>

#ifdef __linux__
#include <sys/inotify.h>
#else
#include <sys/event.h>
#include <sys/time.h>
#include <sys/types.h>
#endif

#include "env.h"

static const uint32_t several = UINT32_MAX;

static int watch(burrow_env *b, int queue) {
#ifdef __linux__
  char path[PATH_MAX];
  if (snprintf(path, sizeof path, "%s/lock.mdb", b->dir) >= (int)sizeof path) return ENAMETOOLONG;
  return inotify_add_watch(queue, path, IN_MODIFY) < 0 ? errno : 0;
#else
  struct kevent written;
  EV_SET(&written, b->readers.file, EVFILT_VNODE, EV_ADD | EV_CLEAR, NOTE_WRITE, 0, NULL);
  fcntl(queue, F_SETFD, FD_CLOEXEC);
  return kevent(queue, &written, 1, NULL, 0, NULL) < 0 ? errno : 0;
#endif
}

int burrow_bell_open(burrow_env *b, int *queue) {
#ifdef __linux__
  *queue = inotify_init1(IN_NONBLOCK | IN_CLOEXEC);
#else
  *queue = kqueue();
#endif
  if (*queue < 0) return errno;
  const int rc = watch(b, *queue);
  if (rc) close(*queue);
  return rc;
}

void burrow_bell_heard(int queue) {
#ifdef __linux__
  char events[4096];
  while (read(queue, events, sizeof events) > 0) {}
#else
  struct kevent event;
  const struct timespec at_once = { 0, 0 };
  kevent(queue, NULL, 0, &event, 1, &at_once);
#endif
}

/* The fences: one says that it waits and then looks, the other writes and then looks who waits. So one of them sees the other. */
void burrow_bell_wait(burrow_env *b) {
  uint32_t who = 0;
  const uint32_t me = b->writer.me;
  if (!atomic_compare_exchange_strong(&b->shared->waits, &who, me) && who != me && who != several) atomic_store(&b->shared->waits, several);
  atomic_thread_fence(memory_order_seq_cst);
}

void burrow_bell_ring(burrow_env *b) {
  char first;
  atomic_thread_fence(memory_order_seq_cst);
  const uint32_t who = atomic_load(&b->shared->waits);
  if (who == 0 || who == b->writer.me) return;
  atomic_store(&b->shared->waits, 0);
  if (pread(b->readers.file, &first, 1, 0) == 1) (void)!pwrite(b->readers.file, &first, 1, 0);
}

uint64_t burrow_time_give(burrow_env *b) {
  atomic_store(&b->shared->giving, b->writer.me);
  return atomic_load(&b->shared->settled);
}

/* The lock is given back before that, and the next writer may have said so already. */
void burrow_time_given(burrow_env *b) {
  uint32_t me = b->writer.me;
  atomic_compare_exchange_strong(&b->shared->giving, &me, 0);
}

int burrow_time_settle(burrow_env *b, uint64_t time) {
  uint64_t settled = atomic_load(&b->shared->settled);
  while (settled < time && !atomic_compare_exchange_weak(&b->shared->settled, &settled, time)) {}
  uint32_t who = atomic_load(&b->shared->giving);
  if (who == 0) return 1;
  if (who == b->writer.me || burrow_lock_alive(&b->writer, who)) return 0;
  /* what one had written who was killed is there, or never will be */
  atomic_compare_exchange_strong(&b->shared->giving, &who, 0);
  return 1;
}
