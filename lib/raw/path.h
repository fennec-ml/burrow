/* Path.t, and what documents have there. A selector goes its own way along a path, in filter.c, for it stops where something fits. */

#ifndef BURROW_PATH_H
#define BURROW_PATH_H

#include "bson.h"
#include "raw.h"

/* a name, the number that it is or -1, and what follows, or 0 */
static inline value name_in(value path) { return Field(path, 0); }
static inline intnat number_in(value path) { return Long_val(Field(path, 1)); }
static inline value rest_of(value path) { return Is_some(Field(path, 2)) ? Some_val(Field(path, 2)) : 0; }

/* anywhere in it */
static inline int has_number(value path) {
  while (path && number_in(path) < 0) path = rest_of(path);
  return path != 0;
}

/* types of what is no value: there is nothing, or nothing but an empty array */
enum { ABSENT = 0x00, EMPTY = 0x80 };

/* Along a path through documents. That becomes 0 at its end, and where there is nothing; if there is an array on the way, it is what goes
   on in there. False if only OCaml knows: in a broken document or a DBPointer. The fields that it passes are counted, as in raw.h. */
static inline int follow_counting(value *path, raw *v, size_t *others) {
  while (*path && v->type != ARRAY) {
    int found = v->type == DOCUMENT ? lookup_counting(inside(*v), name_in(*path), v, others) : v->type == POINTER ? BROKEN : END;
    if (found == BROKEN) return 0;
    if (found == END) *v = (raw){ v->at, 0, ABSENT };
    *path = found == END ? 0 : rest_of(*path);
  }
  return 1;
}

static inline int follow(value *path, raw *v) { size_t others = 0; return follow_counting(path, v, &others); }

/* What an expression has there, or ABSENT. False also if there is an array on the way, which makes one of all that is in it. Not inline,
   so that [lookup] stays in one place of filter.c: in two it would be a call, which every document that is looked at would pay for. */
int value_at(value path, raw *v, size_t *others);

/* What an expression has if this array is on the way: an array of what its documents have at the path that is left, where there is something. It is written to
   [at], which has as much room as this one takes, and that is enough. How long it is, or 0 if only OCaml knows. */
uint32_t values_inside(value path, raw array, uint8_t *at);

/* All values at a path, as Path.keys has them: ABSENT is among them, and EMPTY for what is in an empty array. False if only OCaml knows,
   or if [visit] says so. */
int values_at(value path, raw v, int (*visit)(void *, raw), void *context);

/* The same, but no more than those in the next PART of the outermost array, behind the [*done] bytes of it. That is 0 again at the end. */
enum { PART = 1 << 17 };
int values_in_part(value path, raw v, size_t *done, int (*visit)(void *, raw), void *context);

/* And one after the other, for who has to stop now and then. Now and then there is none, but ABSENT. These are the arrays that are open, one more at most than the
   path has names. */
typedef struct { value path; rest in; } opened;
typedef struct { value path; raw at; int is_next, depth; opened arrays[]; } trail;

static inline size_t size_of_trail(value path) {
  size_t names = 0;
  for (; path; path = rest_of(path)) names++;
  return sizeof(trail) + (names + 1) * sizeof(opened);
}

static inline void trail_from(trail *t, value path, raw v) { t->path = path; t->at = v; t->is_next = 1; }
static inline void begin_trail(trail *t, value path, raw v) { trail_from(t, path, v); t->depth = 0; }

/* FOUND, END or BROKEN */
static inline int next_value(trail *t, raw *v) {
  field f;
  for (;;) {
    int found;
    if (t->is_next) {
      value path = t->path;
      t->is_next = 0;
      *v = t->at;
      if (!follow(&path, v)) return BROKEN;
      if (v->type != ARRAY) return FOUND;
      rest r = inside(*v);
      if (path && number_in(path) >= 0) {
        for (intnat left = number_in(path); (found = next(&r, &f)) == FOUND && left > 0; left--);
        if (found == FOUND) { trail_from(t, rest_of(path), f.value); continue; }
        *v = (raw){ v->at, 0, ABSENT };
        return found == END ? FOUND : BROKEN;
      }
      t->arrays[t->depth++] = (opened){ path, r };
    }
    if (t->depth == 0) return END;
    opened *a = &t->arrays[t->depth - 1];
    if ((found = next(&a->in, &f)) == BROKEN) return BROKEN;
    if (found == END) { t->depth--; *v = (raw){ a->in.at, 0, ABSENT }; return FOUND; }
    if (!a->path) { *v = f.value; return FOUND; }
    trail_from(t, a->path, f.value.type == ARRAY ? (raw){ f.value.at, 0, ABSENT } : f.value); /* only documents are looked into */
  }
}

#endif
