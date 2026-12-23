/* A queue in an array, whose first one is before all others: none is before the one above it, which is at (i - 1) / 2. The size of its elements
   and their order are known where it is used, and all of it is inlined there. */

#ifndef BURROW_QUEUE_H
#define BURROW_QUEUE_H

#include <stddef.h>
#include <string.h>

typedef int (*order)(const void *, const void *); /* whether the first is before the second */

/* [moved] comes instead of the first one, and goes to where it belongs */
static inline void sink(void *queue, size_t n, size_t size, const void *moved, order before) {
  char *all = queue;
  size_t i = 0;
  for (size_t child; (child = 2 * i + 1) < n; i = child) {
    if (child + 1 < n && before(all + (child + 1) * size, all + child * size)) child++;
    if (!before(all + child * size, moved)) break;
    memcpy(all + i * size, all + child * size, size);
  }
  memcpy(all + i * size, moved, size);
}

/* one more, behind the [n] that are there */
static inline void rise(void *queue, size_t n, size_t size, const void *moved, order before) {
  char *all = queue;
  for (size_t above; n > 0 && before(moved, all + (above = (n - 1) / 2) * size); n = above) memcpy(all + n * size, all + above * size, size);
  memcpy(all + n * size, moved, size);
}

#endif
