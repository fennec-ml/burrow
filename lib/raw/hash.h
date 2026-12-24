/* A hash that is good enough for tables in memory. Keys come from outside, so it is different in every process. */

#ifndef BURROW_HASH_H
#define BURROW_HASH_H

#include "raw.h"

extern uint64_t burrow_seed;

/* Nothing from outside may be a factor by itself: whoever knew how to make it zero could send any number of keys with the same hash. */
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

/* Four lanes of sixteen bytes, which a processor computes side by side. */
enum { LANES = 4, LANE = 16 };

static inline uint64_t hash_of_long(bytes p, bytes end, uint64_t h) {
  uint64_t lanes[LANES], with[LANES];
  for (int i = 0; i < LANES; i++) lanes[i] = h + (uint64_t)i, with[i] = burrow_seed + (uint64_t)(i + 1) * 0xa0761d6478bd642full;
  for (; end - p > LANES * LANE; p += LANES * LANE)
    for (int i = 0; i < LANES; i++) lanes[i] = mix(load64(p + i * LANE) ^ with[i], load64(p + i * LANE + 8) ^ lanes[i]);
  /* and what is left once more, up to the end */
  p = end - LANES * LANE;
  for (int i = 0; i < LANES; i++) lanes[i] = mix(load64(p + i * LANE) ^ with[i], load64(p + i * LANE + 8) ^ lanes[i]);
  return mix(lanes[0] ^ with[1], lanes[1] ^ with[2]) ^ mix(lanes[2] ^ with[3], lanes[3] ^ with[0]);
}

/* The last bytes are read together with those before them, or twice, so that nothing behind them is touched, and no loop has to end. */
static inline uint64_t hash(bytes p, size_t n) {
  const uint64_t with = burrow_seed ^ 0xd6e8feb86659fd93ull;
  const bytes end = p + n;
  uint64_t h = burrow_seed ^ n;
  if (n > LANES * LANE) return hash_of_long(p, end, h);
  if (n > LANE) {
    h = mix(load64(p) ^ with, load64(p + 8) ^ h);
    if (n > 2 * LANE) {
      h = mix(load64(p + 16) ^ with, load64(p + 24) ^ h);
      h = mix(load64(end - 32) ^ with, load64(end - 24) ^ h);
    }
    return mix(load64(end - 16) ^ with, load64(end - 8) ^ h);
  }
  if (n >= 8) return mix(load64(p) ^ with, load64(end - 8) ^ h);
  if (n >= 4) return mix(load32(p) ^ with, load32(end - 4) ^ h);
  return mix((n > 0 ? (uint64_t)p[0] << 16 | (uint64_t)p[n / 2] << 8 | p[n - 1] : 0) ^ with, h);
}

#endif
