/* Documents that are made here, one field after the other, each from a slot. */

#ifndef BURROW_WRITE_H
#define BURROW_WRITE_H

#include "batch.h"

/* What stands in a document in place of nothing. */
static inline int written_type(int type) { return type == ABSENT || type == UNDEFINED ? NOTHING : type; }

/* the bytes of one without fields, and those of a field */
enum { NO_FIELDS = 5 };
static inline size_t size_with_name(size_t name, const slot *v) { return name + 2 + v->size; }

static inline uint8_t *write_field(uint8_t *to, const void *name, size_t size, const slot *v) {
  uint8_t room[8];
  const raw r = as_raw(v, room);
  *to++ = (uint8_t)written_type(r.type);
  memcpy(to, name, size);
  to[size] = 0;
  to += size + 1;
  if (r.size) memcpy(to, r.at, r.size);
  return to + r.size;
}

/* a document or an array, whose fields begin four bytes behind [at] and end here */
static inline slot written(uint8_t *at, uint8_t *end, int type) {
  *end++ = 0;
  const uint32_t size = (uint32_t)(end - at), first = little32(size);
  memcpy(at, &first, 4);
  return (slot){ .type = (uint8_t)type, .size = size, .at = at };
}

#endif
