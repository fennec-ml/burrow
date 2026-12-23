/* A hash that is good enough for tables in memory. Keys come from outside, so it is different in every process. */

#ifndef BURROW_HASH_H
#define BURROW_HASH_H

#include "raw.h"

extern uint64_t burrow_seed;

static inline uint64_t mix(uint64_t a, uint64_t b) {
  __uint128_t m = (__uint128_t)a * b;
  return (uint64_t)m ^ (uint64_t)(m >> 64);
}

/* [last]: the last bytes, with others or with zeros */
static inline uint64_t hash_until(bytes p, size_t n, uint64_t last) {
  uint64_t h = burrow_seed ^ n;
  for (; n >= 8; p += 8, n -= 8) h = mix(h ^ load64(p), 0x9e3779b97f4a7c15ull);
  return mix(h ^ last, 0xd6e8feb86659fd93ull);
}

/* the last bytes are read together with those before them, or twice, so that nothing behind them is touched */
static inline uint64_t hash(bytes p, size_t n) {
  if (n >= 8) return hash_until(p, n, load64(p + n - 8));
  if (n >= 4) return hash_until(p, n, (uint64_t)load32(p) << 32 | load32(p + n - 4));
  return hash_until(p, n, n > 0 ? (uint64_t)p[0] << 16 | (uint64_t)p[n / 2] << 8 | p[n - 1] : 0);
}

#endif
