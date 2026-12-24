/* Whether a value is the same as one of some others, see alike.h: for a condition or an expression that has a list of them. */

#ifndef BURROW_AMONG_H
#define BURROW_AMONG_H

#include "alike.h"
#include "arena.h"

typedef struct {
  const slot *keys;
  uint32_t count, mask;
  const uint32_t *places; /* by the hash of a key its number and one, if they are many */
} among;

/* These keys, which stay where they are. False without memory. */
int among_of(among *a, const slot *keys, uint32_t count, arena **all);

static inline int is_among(const among *a, const slot *key) {
  if (!a->places) {
    for (uint32_t i = 0; i < a->count; i++) if (is_same_key(&a->keys[i], key)) return 1;
    return 0;
  }
  for (uint32_t at = (uint32_t)hash_of(key) & a->mask; a->places[at]; at = (at + 1) & a->mask)
    if (is_same_key(&a->keys[a->places[at] - 1], key)) return 1;
  return 0;
}

#endif
