/* Memory that is given back as a whole. */

#ifndef BURROW_ARENA_H
#define BURROW_ARENA_H

#include <string.h>

#include "held.h"

typedef struct arena { struct arena *next; size_t used, room; unsigned char at[]; } arena;

/* One whose first piece has so many bytes, for somebody who knows about how many there will be. NULL without memory. */
static inline arena *arena_of(size_t room) {
  arena *a = malloc(sizeof(arena) + room);
  if (a) *a = (arena){ NULL, 0, room };
  return a;
}

/* so many bytes, at a place for anything, or NULL */
static inline void *allot(arena **all, size_t size) {
  arena *a = *all;
  size = (size + 7) & ~(size_t)7;
  if (!a || a->room - a->used < size) {
    size_t room = !a ? 1 << 10 : a->room < 1 << 14 ? 4 * a->room : 1 << 16;
    if (room < size) room = size;
    a = malloc(sizeof(arena) + room);
    if (!a) return NULL;
    *a = (arena){ *all, 0, room };
    *all = a;
  }
  a->used += size;
  return a->at + a->used - size;
}

/* a copy, or NULL */
static inline void *keep(arena **all, const void *p, size_t size) {
  void *to = allot(all, size);
  return to && size > 0 ? memcpy(to, p, size) : to;
}

/* All of one goes to another, behind the piece in which that has room. */
static inline void hand_over(arena **from, arena **to) {
  arena **last = from;
  while (*last) last = &(*last)->next;
  if (last == from) return;
  arena **behind = *to ? &(*to)->next : to;
  *last = *behind;
  *behind = *from;
  *from = NULL;
}

static inline void forget(arena *a) {
  while (a) { arena *next = a->next; free(a); a = next; }
}

#endif
