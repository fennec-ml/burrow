/* A hash that is good enough for tables in memory. Keys come from outside, so it is different in every process. */

#ifndef BURROW_HASH_H
#define BURROW_HASH_H

#include "raw.h"

extern uint64_t burrow_seed;

static inline uint64_t mix(uint64_t a, uint64_t b) {
  __uint128_t m = (__uint128_t)a * b;
  return (uint64_t)m ^ (uint64_t)(m >> 64);
}

/* the last bytes are read together with those before them, or twice, so that there is one way for all lengths */
static inline uint64_t hash(bytes p, size_t n) {
  uint64_t h = burrow_seed ^ n, last;
  if (n >= 8) {
    last = load64(p + n - 8);
    for (; n > 8; p += 8, n -= 8) h = mix(h ^ load64(p), 0x9e3779b97f4a7c15ull);
  } else if (n >= 4) last = (uint64_t)load32(p) << 32 | load32(p + n - 4);
  else last = n > 0 ? (uint64_t)p[0] << 16 | (uint64_t)p[n / 2] << 8 | p[n - 1] : 0;
  return mix(h ^ last, 0xd6e8feb86659fd93ull);
}

#endif
