#include "among.h"

/* so few are compared one by one */
enum { FEW = 6 };

int among_of(among *a, const slot *keys, uint32_t count, arena **all) {
  uint32_t room = 16;
  *a = (among){ .keys = keys, .count = count };
  if (count <= FEW) return 1;
  while (room < 2 * count) room *= 2;
  uint32_t *places = allot(all, room * sizeof(uint32_t));
  if (!places) return 0;
  memset(places, 0, room * sizeof(uint32_t));
  a->places = places;
  a->mask = room - 1;
  for (uint32_t i = 0; i < count; i++) {
    uint32_t at = (uint32_t)hash_of(&keys[i]) & a->mask;
    while (places[at]) at = (at + 1) & a->mask;
    places[at] = i + 1;
  }
  return 1;
}
