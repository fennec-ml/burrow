/* Which keys were there already. */

#ifndef BURROW_SEEN_H
#define BURROW_SEEN_H

#include <stdlib.h>

#include "hash.h"
#include "lmdb.h"

typedef struct { MDB_val *all; uint32_t room, count; } set;

static inline int same(const MDB_val *a, const MDB_val *b) { return a->mv_size == b->mv_size && memcmp(a->mv_data, b->mv_data, a->mv_size) == 0; }

/* 1 if it is new, 0 if not, -1 without memory */
static int add(set *s, const MDB_val *key) {
  if (2 * s->count >= s->room) {
    set more = { calloc(s->room ? 2 * s->room : 64, sizeof(MDB_val)), s->room ? 2 * s->room : 64, 0 };
    if (!more.all) return -1;
    for (uint32_t i = 0; i < s->room; i++)
      if (s->all[i].mv_data) add(&more, &s->all[i]);
    free(s->all);
    *s = more;
  }
  uint32_t i = hash(key->mv_data, key->mv_size) & (s->room - 1);
  for (; s->all[i].mv_data; i = (i + 1) & (s->room - 1))
    if (same(&s->all[i], key)) return 0;
  s->all[i] = *key;
  s->count++;
  return 1;
}

#endif
