#include "lines.h"

#include "hash.h"

/* While they are sorted, [start] is eight bytes from a depth on, which is the same for all that are compared: what is before it is equal. */
static int comes_first(bytes texts, const line *a, const line *b, uint32_t depth) {
  if (a->start != b->start) return a->start < b->start;
  if (a->size <= depth || b->size <= depth) return a->size < b->size;
  return compare_text(texts + a->at + depth, a->size - depth, texts + b->at + depth, b->size - depth) < 0;
}

static inline void swap(line *a, line *b) { line l = *a; *a = *b; *b = l; }
static inline uint64_t middle(uint64_t a, uint64_t b, uint64_t c) { return a < b ? (b < c ? b : a < c ? c : a) : (a < c ? a : b < c ? c : b); }

/* From places that nobody can foresee: there are no data that take long. */
static uint64_t pivot(const line *a, size_t n) {
  uint64_t of[9], at = burrow_seed ^ n;
  for (int i = 0; i < 9; i++) of[i] = a[mix(at += 0x9e3779b97f4a7c15ull, 0xd6e8feb86659fd93ull) % n].start;
  return middle(middle(of[0], of[1], of[2]), middle(of[3], of[4], of[5]), middle(of[6], of[7], of[8]));
}

/* Whether they are in order as they are. To find that out can take a look at all of their bytes, so it is asked again only where twice as
   many are equal as the last time. */
static int is_sorted(bytes texts, const line *a, size_t n, uint32_t depth) {
  if (depth & (depth - 1)) return 0;
  size_t i = 1;
  while (i < n && !comes_first(texts, &a[i], &a[i - 1], depth)) i++;
  return i == n;
}

/* Quicksort by eight bytes at a time. Those with the same eight go on with the next. */
static void sort_from(bytes texts, line *a, size_t n, uint32_t depth) {
  while (n > 16) {
    if (is_sorted(texts, a, n, depth)) return;
    uint64_t p = pivot(a, n);
    size_t low = 0, at = 0, high = n;
    while (at < high) {
      if (a[at].start < p) swap(&a[low++], &a[at++]);
      else if (a[at].start > p) swap(&a[at], &a[--high]);
      else at++;
    }
    sort_from(texts, a, low, depth);
    sort_from(texts, a + high, n - high, depth);
    a += low;
    n = high - low;
    depth += 8;
    int more = 0;
    for (size_t i = 0; i < n; i++) {
      size_t left = a[i].size > depth ? a[i].size - depth : 0;
      a[i].start = first_eight(texts + a[i].at + depth, left);
      more |= left > 0;
    }
    if (!more) return;
  }
  for (size_t i = 1; i < n; i++)
    for (size_t j = i; j > 0 && comes_first(texts, &a[j], &a[j - 1], depth); j--) swap(&a[j], &a[j - 1]);
}

void sort_lines(bytes texts, line *lines, size_t n) { sort_from(texts, lines, n, 0); }
