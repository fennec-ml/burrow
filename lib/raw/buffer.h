/* Bytes that grow. */

#ifndef BURROW_BUFFER_H
#define BURROW_BUFFER_H

#include <stdint.h>
#include <string.h>

#include "held.h"

typedef struct { uint8_t *at; size_t size, room; } buffer;

/* n more at the end, or NULL without memory */
static inline uint8_t *more(buffer *b, size_t n) {
  if (b->size + n > b->room) {
    size_t room = 2 * (b->size + n) + 64;
    uint8_t *at = realloc(b->at, room);
    if (!at) return NULL;
    b->at = at;
    b->room = room;
  }
  b->size += n;
  return b->at + b->size - n;
}

static inline int put(buffer *b, const void *p, size_t n) {
  uint8_t *to = more(b, n);
  if (to && n > 0) memcpy(to, p, n);
  return to || n == 0;
}

#endif
