/* Which keys were there already, and where each of them is kept.

   A table that is half full is followed by one of twice the size, into which every call moves some of the keys: all of a million at once
   would take milliseconds, for which other domains may have to wait. */

#ifndef BURROW_SEEN_H
#define BURROW_SEEN_H

#include "hash.h"
#include "held.h"
#include "mdb_names.h"
#include "lmdb.h"

typedef struct { bytes at; uint32_t size, hash; } known;
typedef struct { known *all, *before; uint32_t room, count, left; } set; /* the first [left] of those before are still to be moved */

/* where the key is, or where it goes: there it is not [at] any place yet */
static inline known *slot_in(known *all, uint32_t room, bytes key, uint32_t size, uint32_t hash) {
  uint32_t i = hash & (room - 1);
  for (; all[i].at; i = (i + 1) & (room - 1))
    if (all[i].hash == hash && all[i].size == size && memcmp(all[i].at, key, size) == 0) break;
  return &all[i];
}

static inline void move_some(set *s, uint32_t some) {
  for (; s->left > 0 && some > 0; some--) {
    const known k = s->before[--s->left];
    if (!k.at) continue;
    uint32_t i = k.hash & (s->room - 1);
    while (s->all[i].at) i = (i + 1) & (s->room - 1);
    s->all[i] = k;
  }
  if (s->left > 0) return;
  free(s->before);
  s->before = NULL;
}

static inline int has(const set *s, const MDB_val *key) {
  if (!s->count) return 0;
  const uint32_t size = (uint32_t)key->mv_size, h = (uint32_t)hash(key->mv_data, size);
  return slot_in(s->all, s->room, key->mv_data, size, h)->at || (s->left && slot_in(s->before, s->room / 2, key->mv_data, size, h)->at);
}

/* The slot of a key, or NULL without memory. If it is not [at] any place it was not there, and is from now on: whoever has asked says at
   once where it stays. */
static inline known *slot_of(set *s, bytes key, uint32_t size) {
  const uint32_t h = (uint32_t)hash(key, size);
  if (s->left) move_some(s, 4);
  /* half as many keys as the table before had slots have come since then, so nothing is left in that */
  if (2 * s->count >= s->room) {
    const uint32_t room = s->room ? 2 * s->room : 64;
    known *all = calloc(room, sizeof(known));
    if (!all) return NULL;
    *s = (set){ all, s->all, room, s->count, s->room };
  }
  known *k = slot_in(s->all, s->room, key, size, h);
  if (!k->at && s->left) {
    known *old = slot_in(s->before, s->room / 2, key, size, h);
    if (old->at) return old;
  }
  if (!k->at) {
    *k = (known){ NULL, size, h };
    s->count++;
  }
  return k;
}

/* 1 if it was not there, and is from now on; 0 if it was, -1 without memory. It has to stay where it is. */
static inline int is_new(set *s, const MDB_val *key) {
  known *k = slot_of(s, key->mv_data, (uint32_t)key->mv_size);
  if (!k) return -1;
  if (k->at) return 0;
  k->at = key->mv_data;
  return 1;
}

static inline void forget_keys(set *s) {
  free(s->all);
  free(s->before);
}

#endif
