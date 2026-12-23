#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <unistd.h>

#include "lock.h"

enum { SPINS = 100, NAP = 50 /* microseconds */ };

static const uint32_t nobody = UINT32_MAX;

int burrow_lock_alive(const burrow_lock *k, uint32_t process) {
  struct flock l;
  memset(&l, 0, sizeof l);
  l.l_type = F_WRLCK;
  l.l_whence = SEEK_SET;
  l.l_start = process;
  l.l_len = 1;
  return fcntl(k->file, F_GETLK, &l) != 0 || l.l_type != F_UNLCK;
}

static int taken(burrow_lock *l, uint32_t *holder) {
  *holder = 0;
  return atomic_compare_exchange_strong(&l->word->holder, holder, l->me);
}

/* One that has it again and again would leave others no chance: they look for it only now and then. */
static void let_others_go_first(burrow_lock *l) {
  uint32_t other = atomic_load(&l->word->waiting);
  if (other == 0 || other == l->me) return;
  for (int k = 0; k < 10 && atomic_load(&l->word->holder) == 0; k++) usleep(NAP);
  atomic_compare_exchange_strong(&l->word->waiting, &other, 0);
}

int burrow_lock_take(burrow_lock *l, int wait) {
  uint32_t holder;
  int rc = 0;
  let_others_go_first(l);
  for (int tries = 0; !taken(l, &holder); tries++) {
    if (tries < SPINS) continue;
    if (holder != l->me && !burrow_lock_alive(l, holder) && atomic_compare_exchange_strong(&l->word->holder, &holder, l->me)) {
      rc = EOWNERDEAD;
      break;
    }
    if (!wait) return EBUSY;
    atomic_store(&l->word->waiting, l->me);
    usleep(NAP);
  }
  uint32_t me = l->me;
  atomic_compare_exchange_strong(&l->word->waiting, &me, 0);
  return rc;
}

void burrow_lock_give(burrow_lock *l) { atomic_store(&l->word->holder, 0); }

void burrow_lock_disown(burrow_lock *l) {
  uint32_t me = l->me;
  atomic_compare_exchange_strong(&l->word->holder, &me, nobody);
}
