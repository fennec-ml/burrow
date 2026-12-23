#include "collate.h"

/* What the table has: how many levels there are and whether there are pairs; for each byte of a text the size of its primary weight, this
   one, and the third; and a bit for each pair. */
enum { LEVELS, HAS_PAIRS, WEIGHTS = 4, PAIRS = WEIGHTS + 4 * 256 };
enum { UNSURE = 0xff, THIRD = 3 };

/* two characters that can be one letter */
static inline int is_pair(bytes table, uint8_t a, uint8_t b) {
  const unsigned at = 128 * a + b;
  return table[PAIRS + at / 8] >> at % 8 & 1;
}

/* So many weights that are the usual one take a byte for each [most] of them. The last one says too whether what comes next is greater. */
enum { USUAL = 5, BELOW = 0xc5 };

static inline uint8_t *put_usual(uint8_t *to, size_t n, size_t most, int is_before_greater) {
  for (n--; n >= most; n -= most) *to++ = USUAL + most - 1;
  *to = is_before_greater ? BELOW - n : USUAL + n;
  return to + 1;
}

ptrdiff_t collate(value plain, bytes p, size_t n, uint8_t *key) {
  if (string_size(plain) == 0) return -1;
  bytes table = (bytes)String_val(plain), weights = table + WEIGHTS;
  const int levels = table[LEVELS], has_pairs = table[HAS_PAIRS];
  uint8_t *to = key;
  size_t letters = 0, usual = 0;
  for (size_t i = 0; i < n; i++) {
    const uint32_t weight = load32(weights + 4 * p[i]), size = weight & 0xff;
    if (size == UNSURE || (has_pairs && i > 0 && is_pair(table, p[i - 1], p[i]))) return -1;
    to[0] = weight >> 8;
    to[1] = weight >> 16;
    to += size;
    letters += size > 0;
  }
  if (levels == 1) return to - key;
  *to++ = 1;
  if (letters) to = put_usual(to, letters, 33, 0);
  if (levels == 2) return to - key;
  *to++ = 1;
  for (size_t i = 0; i < n; i++) {
    const uint8_t third = weights[4 * p[i] + THIRD];
    if (third == USUAL) usual++;
    else if (third) {
      if (usual) to = put_usual(to, usual, 97, 1);
      *to++ = third;
      usual = 0;
    }
  }
  return (usual ? put_usual(to, usual, 97, 0) : to) - key;
}

size_t first_letter(value plain, bytes p, size_t n, value other, uint8_t *key) {
  if (string_size(plain) == 0 || n == 0) return 0;
  bytes table = (bytes)String_val(plain), weight = table + WEIGHTS + 4 * p[0];
  const size_t size = weight[0], before = string_size(other);
  /* another character can be a part of it */
  if (size == UNSURE || (n > 1 && (p[1] >= 128 || (table[HAS_PAIRS] && is_pair(table, p[0], p[1]))))) return 0;
  memcpy(key, weight + 1, 2);
  return size > 0 && memcmp(key, String_val(other), size < before ? size : before) != 0 ? size : 0;
}
