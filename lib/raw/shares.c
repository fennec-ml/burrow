#include "shares.h"

#include <math.h>

#include "hash.h"

static inline void swap(int64_t *a, int64_t *b) { const int64_t n = *a; *a = *b; *b = n; }

static void sort_few(int64_t *a, size_t n) {
  for (size_t i = 1; i < n; i++) for (size_t j = i; j > 0 && a[j] < a[j - 1]; j--) swap(&a[j], &a[j - 1]);
}

static inline int64_t middle(int64_t a, int64_t b, int64_t c) { return a < b ? (b < c ? b : a < c ? c : a) : (a < c ? a : b < c ? c : b); }

/* From places that nobody can foresee: there are no numbers that take long. */
static int64_t pivot(const int64_t *a, size_t n) {
  int64_t of[9];
  uint64_t at = burrow_seed ^ n;
  for (int i = 0; i < 9; i++) of[i] = a[mix(at += 0x9e3779b97f4a7c15ull, 0xd6e8feb86659fd93ull) % n];
  return middle(middle(of[0], of[1], of[2]), middle(of[3], of[4], of[5]), middle(of[6], of[7], of[8]));
}

/* How many are less than it, or with [or_equal] no more, and those come first now. No branch says which are, for nobody could guess that. */
static size_t split(int64_t *a, size_t n, int64_t by, int or_equal) {
  size_t low = 0;
  for (size_t i = 0; i < n; i++) {
    const int64_t x = a[i];
    a[i] = a[low];
    a[low] = x;
    low += (size_t)(x < by) | (size_t)(or_equal & (x == by));
  }
  return low;
}

/* Brings those with these places in the order, which rise, to where they belong. The first of [a] has the place [from]. */
static void bring(int64_t *a, size_t n, size_t from, const size_t *places, uint32_t wanted) {
  while (wanted > 0 && n > 16) {
    const int64_t by = pivot(a, n);
    const size_t low = split(a, n, by, 0), high = low + split(a + low, n - low, by, 1);
    uint32_t before = 0, behind;
    while (before < wanted && places[before] - from < low) before++;
    bring(a, low, from, places, before);
    for (behind = before; behind < wanted && places[behind] - from < high; behind++);
    places += behind;
    wanted -= behind;
    a += high;
    n -= high;
    from += high;
  }
  if (wanted > 0) sort_few(a, n);
}

static size_t place_at(double share, size_t n) {
  const double behind = ceil(share * (double)n);
  return !(behind >= 1) ? 0 : behind >= (double)n ? n - 1 : (size_t)behind - 1;
}

int numbers_at(const numbers *l, const double *shares, uint32_t n, double *to, arena **made) {
  int64_t *all = allot(made, l->count * sizeof(int64_t)), *next = all;
  size_t *places = allot(made, n * sizeof(size_t));
  if (!all || !places) return 0;
  for (const run *r = l->first; r; next += r->count, r = r->next) memcpy(next, r->all, r->count * sizeof(int64_t));
  for (uint32_t i = 0; i < n; i++) {
    const size_t place = place_at(shares[i], l->count);
    uint32_t k = i;
    for (; k > 0 && places[k - 1] > place; k--) places[k] = places[k - 1];
    places[k] = place;
  }
  bring(all, l->count, 0, places, n);
  for (uint32_t i = 0; i < n; i++) to[i] = of_ordered_bits(all[place_at(shares[i], l->count)]);
  return 1;
}
