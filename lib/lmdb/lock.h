/* A lock among processes: a word in memory that they share, with the number of the process that has it. LMDB offers two
   other kinds. A semaphore is kept for ever by a process that is killed while it has it, and all others wait. A mutex can
   only be given back by the thread that took it, and here a commit may run in another one than its transaction began in. */

#ifndef BURROW_LOCK_H
#define BURROW_LOCK_H

#include <stdatomic.h>
#include <stdint.h>

/* in shared memory; all zeros is free */
typedef struct { _Atomic uint32_t holder, waiting; } burrow_lock_word;

typedef struct {
  burrow_lock_word *word;
  int file; /* every process has the byte of its number locked in this file as long as it lives, see [mdb_reader_pid] */
  uint32_t me;
} burrow_lock;

/* EOWNERDEAD: it was taken from a process that is not there any more, so what it guards may be half done. EBUSY: somebody
   has it, and it is not to be waited for. */
int burrow_lock_take(burrow_lock *, int wait);
void burrow_lock_give(burrow_lock *);

/* Whether there still is the process with this number, which is another one. */
int burrow_lock_alive(const burrow_lock *, uint32_t process);

/* For a process that has just begun: one before it, which had its number, may have been killed with the lock. */
void burrow_lock_disown(burrow_lock *);

#endif
