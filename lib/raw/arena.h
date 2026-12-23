/* Memory that is given back as a whole. */

#ifndef BURROW_ARENA_H
#define BURROW_ARENA_H

#include <stdlib.h>
#include <string.h>

typedef struct arena { struct arena *next; size_t used, room; unsigned char at[]; } arena;

/* a copy, or NULL */
static inline void *keep(arena **all, const void *p, size_t size) {
  arena *a = *all;
  if (!a || a->room - a->used < size) {
    size_t room = !a ? 1024 : a->room < 1 << 16 ? 4 * a->room : 1 << 16;
    if (room < size) room = size;
    a = malloc(sizeof(arena) + room);
    if (!a) return NULL;
    *a = (arena){ *all, 0, room };
    *all = a;
  }
  void *to = a->at + a->used;
  memcpy(to, p, size);
  a->used += size;
  return to;
}

static inline void forget(arena *a) {
  while (a) { arena *next = a->next; free(a); a = next; }
}

#endif
