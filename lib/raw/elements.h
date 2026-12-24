/* An array that grows. Each element is written as it comes, as BSON has it, for its name is how many were there before it. */

#ifndef BURROW_ELEMENTS_H
#define BURROW_ELEMENTS_H

#include "arena.h"
#include "write.h"

/* So many bytes of it, one after the other, in a piece of memory with room for so many. */
typedef struct stretch { struct stretch *next; bytes at; uint32_t size, room; } stretch;

typedef struct {
  stretch *first, *last;
  uint8_t *to;     /* where the next one goes, */
  uint32_t left;   /* and there is room for so many bytes */
  uint32_t size;   /* those of all elements */
  uint8_t name[8]; /* that of the next one, without an end, or nothing for the first */
} elements;

/* The room of the first stretch, and of the largest that is made before it is needed. A larger value than A_LARGE_ONE is only copied when the array is
   asked for, if it stays where it is. And so many bytes are written together with others, behind what is needed. */
enum { FEW_ELEMENTS = 40, MANY_ELEMENTS = 1 << 16, A_LARGE_ONE = 256, SPARE = 8 };

static inline uint32_t digits_in(const elements *e) { return 8 - (uint32_t)__builtin_clzll(load64(e->name)) / 8; }

static inline void count_on(elements *e, uint32_t digits) {
  uint32_t i = digits;
  while (i > 0 && e->name[i - 1] == '9') e->name[--i] = '0';
  if (i > 0) { e->name[i - 1]++; return; }
  e->name[0] = '1';
  e->name[digits] = '0';
}

static inline uint32_t written_in(const elements *e, const stretch *s) { return s->next ? s->size : (uint32_t)(e->to - s->at); }

static inline void go_on_with(elements *e, stretch *s) {
  if (e->last) { e->last->size = written_in(e, e->last); e->last->next = s; }
  else e->first = s;
  while (s->next) s = s->next;
  e->last = s;
}

static inline int new_stretch(elements *e, size_t need, arena **to) {
  size_t room = !e->last ? FEW_ELEMENTS : e->last->room < MANY_ELEMENTS / 2 ? 2 * e->last->room : MANY_ELEMENTS;
  if (room < need) room = need;
  stretch *s = allot(to, sizeof(stretch) + room);
  if (!s) return 0;
  *s = (stretch){ .at = (bytes)(s + 1), .room = (uint32_t)room };
  go_on_with(e, s);
  e->to = (uint8_t *)(s + 1);
  e->left = (uint32_t)room;
  return 1;
}

/* A value that lies where it is, and what is written comes behind it. */
static inline int put_large(elements *e, const slot *v, arena **to) {
  stretch *s = allot(to, 2 * sizeof(stretch));
  if (!s) return 0;
  s[0] = (stretch){ .next = &s[1], .at = v->at, .size = v->size };
  s[1] = (stretch){ .at = e->to, .room = e->last->room };
  go_on_with(e, s);
  return 1;
}

/* One more, of less than 2^30 bytes. False without memory. */
static inline int add_element(elements *e, const slot *v, int passing, arena **to) {
  if (!e->first) e->name[0] = '0';
  const int is_large = !passing && v->size > A_LARGE_ONE;
  const uint32_t digits = digits_in(e), before = digits + 2, size = is_large ? before : before + v->size;
  if (e->left < size + SPARE && !new_stretch(e, size + SPARE, to)) return 0;
  uint8_t *at = e->to;
  *at = (uint8_t)written_type(v->type);
  memcpy(at + 1, e->name, sizeof e->name);
  at[1 + digits] = 0;
  if (is_here(v->type)) {
    const uint64_t here = little64((uint64_t)v->whole);
    memcpy(at + before, &here, sizeof here);
  } else if (!is_large && v->size > 0) memcpy(at + before, v->at, v->size);
  e->to += size;
  e->left -= size;
  e->size += before + v->size;
  count_on(e, digits);
  return !is_large || put_large(e, v, to);
}

/* the bytes of the array, and the array where there is room for them */
static inline size_t size_of_array(const elements *e) { return NO_FIELDS + (size_t)e->size; }

static inline slot write_array(const elements *e, uint8_t *at) {
  uint8_t *to = at + 4;
  for (const stretch *s = e->first; s; s = s->next) {
    const uint32_t size = written_in(e, s);
    if (s->next) __builtin_prefetch(s->next->at);
    memcpy(to, s->at, size);
    to += size;
  }
  return written(at, to, ARRAY);
}

#endif
