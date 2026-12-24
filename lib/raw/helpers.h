/* Threads that help where there is much to do. They come when they are called, sleep when there is nothing, and are gone when nobody has called for some
   seconds. OCaml knows nothing of them, and so they touch none of its values, but for those outside of the heap. */

#ifndef BURROW_HELPERS_H
#define BURROW_HELPERS_H

#include <stdatomic.h>
#include <stdint.h>

#include "names.h"

typedef struct work work;
struct work {
  /* What each of them does: a part of the work after the other, for as long as [are_too_many] says no. 1: there is more to do; 0: nothing for now. */
  int (*help)(work *);
  uint32_t most;          /* so many can come at once: one less than there are processors */
  _Atomic uint32_t there; /* so many are here */
  int is_known, is_wanting, is_lost;
  work *next;
};

/* They come soon, and [help] is called by each. Who calls does not wait, and can call again whenever there is more to do for them than there was. */
void call_helpers(work *w);

/* Others have work, too, and everybody gets as many as the others. */
int are_too_many(const work *w);

/* Nobody comes any more, and all that came are gone. */
void send_home(work *w);

/* This process was forked meanwhile. They never were here, and what they were at is as they have left it, with locks that nobody opens. */
static inline int are_lost(const work *w) { return w->is_lost; }

#endif
