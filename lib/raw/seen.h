/* Which keys were there already. */

#ifndef BURROW_SEEN_H
#define BURROW_SEEN_H

#include <stdlib.h>

#include "hash.h"
#include "lmdb.h"

typedef struct { MDB_val *all; uint32_t room, count; } set;

static inline int same(const MDB_val *a, const MDB_val *b) { return a->mv_size == b->mv_size && memcmp(a->mv_data, b->mv_data, a->mv_size) == 0; }

/* where the key is, or where it goes; there has to be room */
static inline MDB_val *slot_of(const set *s, const MDB_val *key) {
  uint32_t i = hash(key->mv_data, key->mv_size) & (s->room - 1);
  while (s->all[i].mv_data && !same(&s->all[i], key)) i = (i + 1) & (s->room - 1);
  return &s->all[i];
}

static inline int has(const set *s, const MDB_val *key) { return s->count && slot_of(s, key)->mv_data; }

/* 1 if it was not there, and is from now on; 0 if it was, -1 without memory */
static inline int is_new(set *s, const MDB_val *key) {
  if (2 * s->count >= s->room) {
    uint32_t room = s->room ? 2 * s->room : 64;
    set more = { calloc(room, sizeof(MDB_val)), room, s->count };
    if (!more.all) return -1;
    for (uint32_t i = 0; i < s->room; i++)
      if (s->all[i].mv_data) *slot_of(&more, &s->all[i]) = s->all[i];
    free(s->all);
    *s = more;
  }
  MDB_val *slot = slot_of(s, key);
  if (slot->mv_data) return 0;
  *slot = *key;
  s->count++;
  return 1;
}

#endif
