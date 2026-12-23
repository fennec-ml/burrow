/* Groups of documents by the values of fields, with a sum or the like of others: Query.Grouping, and the values of a distinct.
   A group is found by the key of its values, and shows those of the first document that had them. What C does not know makes
   it give up, and OCaml does all of it. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <math.h>
#include <stdlib.h>

#include "arena.h"
#include "compare.h"
#include "hash.h"
#include "heap.h"
#include "key.h"

typedef struct { double sum, lost, plain; int64_t ints, longs, doubles; } total; /* Query.Total */
typedef union { total total; struct { raw value; uint32_t room; }; } state; /* a value with no type is none yet */
typedef struct { const uint8_t *key; size_t key_size; uint32_t hash; } group; /* its values follow, and the states */
enum { COUNT, SUM, AVERAGE, MIN, MAX, FIRST, LAST };

typedef struct {
  uint32_t by, folds, count, room, given; /* given: so many were asked for already */
  int passing; /* the documents do not stay where they are */
  size_t size; /* of a group with all that follows */
  char *groups;
  uint32_t *slots, slots_room; /* by their hash, from 1 on */
  arena *keys;
  buffer key;
  uint8_t *kinds; /* of the folds */
  raw found[]; /* the values of the document at hand */
} table;

#define Table_val(v) ((table *)Nativeint_val(v))

enum outcome { DONE, GIVEN_UP, NO_MEMORY };

static group *group_at(table *t, uint32_t i) { return (group *)(t->groups + i * t->size); }
static raw *values_of(group *g) { return (raw *)(g + 1); }
static state *states_of(table *t, group *g) { return (state *)(values_of(g) + t->by); }

/* ---- sums: Query.Total does the same with the same numbers ------------------------------------------- */

static void add_double(total *t, double x) {
  double sum = t->sum, part = x + t->lost, taken = t->lost - (part - x), back;
  t->sum = sum + part;
  back = t->sum - sum;
  t->lost = taken + (sum - (t->sum - back) + (part - back));
  t->plain += x;
}

static void add_long(total *t, int64_t n) {
  int64_t high = n / (1ll << 32) * (1ll << 32);
  add_double(t, (double)(n - high));
  add_double(t, (double)high);
}

static enum outcome add_number(total *t, raw v) {
  switch (v.type) {
    case INT32: add_double(t, (int32_t)load32(v.at)); t->ints++; return DONE;
    case INT64: add_long(t, load64(v.at)); t->longs++; return DONE;
    case DOUBLE: add_double(t, load_double(v.at)); t->doubles++; return DONE;
    default: return v.type == DECIMAL ? GIVEN_UP : DONE;
  }
}

/* ---- one document --------------------------------------------------------------------------------------- */

/* As an expression has a path: through documents only, for an array on the way makes an array of values. */
static enum outcome at_path(value path, raw v, raw *found) {
  raw x;
  for (;;) {
    if (v.type == ARRAY || v.type == POINTER) return GIVEN_UP;
    int there = v.type == DOCUMENT ? lookup(inside(v), Field(path, 0), &x) : END;
    if (there == BROKEN) return GIVEN_UP;
    if (there == END) x = (raw){ v.at, 0, ABSENT };
    if (there == END || !Is_some(Field(path, 2))) {
      *found = x;
      return DONE;
    }
    path = Some_val(Field(path, 2));
    v = x;
  }
}

/* less than 0 if a comes first; the common types without a detour */
static enum outcome compare_raws(table *t, raw a, raw b, int *c) {
  if (a.type == b.type) switch (a.type) {
    case INT32: *c = compare_long((int32_t)load32(a.at), (int32_t)load32(b.at)); return DONE;
    case INT64: case DATE: *c = compare_long(load64(a.at), load64(b.at)); return DONE;
    case DOUBLE: *c = compare_double(load_double(a.at), load_double(b.at)); return DONE;
    case STRING: *c = compare_text(text(a), text_size(a), text(b), text_size(b)); return DONE;
  }
  t->key.size = 0;
  if (!encode(&t->key, a)) return GIVEN_UP;
  size_t middle = t->key.size;
  if (!encode(&t->key, b)) return GIVEN_UP;
  *c = compare_text(t->key.at, middle, t->key.at + middle, t->key.size - middle);
  return DONE;
}

/* Of a document that passes by only a copy can be kept, and the next one takes its place. */
static enum outcome remember(table *t, state *s, raw v) {
  if (t->passing) {
    uint8_t *to = (uint8_t *)s->value.at;
    if (v.size > s->room) {
      uint32_t room = v.size < 16 ? 16 : 2 * v.size;
      if (!(to = allot(&t->keys, room))) return NO_MEMORY;
      s->room = room;
    }
    if (v.size) memcpy(to, v.at, v.size);
    v.at = to;
  }
  s->value = v;
  return DONE;
}

static enum outcome step(table *t, state *s, value fold, raw doc) {
  raw v;
  enum outcome o;
  int kind = Tag_val(fold), c;
  if (kind == COUNT) { s->total.sum += Long_val(Field(fold, 0)); s->total.ints++; return DONE; }
  if ((o = at_path(Field(fold, 0), doc, &v)) != DONE) return o;
  if (v.type == ABSENT) v.type = NOTHING;
  switch (kind) {
    case SUM: case AVERAGE: return add_number(&s->total, v);
    case MIN: case MAX:
      if (v.type == NOTHING || v.type == UNDEFINED) return DONE;
      if (s->value.type) {
        if ((o = compare_raws(t, v, s->value, &c)) != DONE) return o;
        if (kind == MIN ? c >= 0 : c <= 0) return DONE;
      }
      return remember(t, s, v);
    case FIRST: return s->value.type ? DONE : remember(t, s, v);
    default: return remember(t, s, v);
  }
}

static int more_slots(table *t) {
  uint32_t room = t->slots_room ? 4 * t->slots_room : 256, *slots = calloc(room, sizeof(uint32_t));
  if (!slots) return 0;
  for (uint32_t i = 0; i < t->count; i++) {
    uint32_t at = group_at(t, i)->hash & (room - 1);
    while (slots[at]) at = (at + 1) & (room - 1);
    slots[at] = i + 1;
  }
  free(t->slots);
  t->slots = slots;
  t->slots_room = room;
  return 1;
}

/* the group with the key that was made, which can be a new one with the values that were found */
static group *place(table *t) {
  if (2 * t->count >= t->slots_room && !more_slots(t)) return NULL;
  uint32_t h = (uint32_t)hash(t->key.at, t->key.size), at = h & (t->slots_room - 1);
  for (; t->slots[at]; at = (at + 1) & (t->slots_room - 1)) {
    group *g = group_at(t, t->slots[at] - 1);
    if (g->hash == h && g->key_size == t->key.size && memcmp(g->key, t->key.at, t->key.size) == 0) return g;
  }
  if (t->count == t->room) {
    uint32_t room = t->room ? 4 * t->room : 32;
    char *groups = realloc(t->groups, room * t->size);
    if (!groups) return NULL;
    t->groups = groups;
    t->room = room;
  }
  group *g = group_at(t, t->count);
  memset(g, 0, t->size);
  *g = (group){ keep(&t->keys, t->key.at, t->key.size), t->key.size, h };
  if (!g->key) return NULL;
  raw *values = values_of(g);
  memcpy(values, t->found, t->by * sizeof(raw));
  for (uint32_t i = 0; t->passing && i < t->by; i++)
    if (!(values[i].at = keep(&t->keys, values[i].at, values[i].size))) return NULL;
  t->slots[at] = ++t->count;
  return g;
}

static enum outcome add(table *t, value by, value folds, raw doc) {
  enum outcome o;
  t->key.size = 0;
  for (raw *v = t->found; by != Val_emptylist; by = Field(by, 1), v++) {
    if ((o = at_path(Field(by, 0), doc, v)) != DONE) return o;
    raw key = *v;
    if (t->by > 1 && key.type == ABSENT) key.type = EMPTY; /* not the same as null: a key that no other value has */
    if (!encode(&t->key, key)) return GIVEN_UP;
  }
  group *g = place(t);
  if (!g) return NO_MEMORY;
  for (state *s = states_of(t, g); folds != Val_emptylist; folds = Field(folds, 1), s++)
    if ((o = step(t, s, Field(folds, 0), doc)) != DONE) return o;
  return DONE;
}

/* ---- for OCaml ------------------------------------------------------------------------------------------- */

static uint32_t length(value l) {
  uint32_t n = 0;
  for (; l != Val_emptylist; l = Field(l, 1)) n++;
  return n;
}

value burrow_group_create(value by, value folds, value passing) {
  uint32_t values = length(by), states = length(folds);
  table *t = calloc(1, sizeof(table) + values * sizeof(raw) + states);
  if (!t) caml_raise_out_of_memory();
  t->by = values;
  t->folds = states;
  t->passing = Bool_val(passing);
  t->size = sizeof(group) + values * sizeof(raw) + states * sizeof(state);
  t->kinds = (uint8_t *)(t->found + values);
  for (uint32_t i = 0; i < states; i++, folds = Field(folds, 1)) t->kinds[i] = Tag_val(Field(folds, 0));
  return caml_copy_nativeint((intnat)t);
}

value burrow_group_close(value v) {
  table *t = Table_val(v);
  free(t->groups);
  free(t->slots);
  free(t->key.at);
  forget(t->keys);
  free(t);
  return Val_unit;
}

static raw document_of(value r) { return (raw){ (bytes)Long_val(Field(r, 2)), (uint32_t)Long_val(Field(r, 3)), DOCUMENT }; }

/* Other domains may have to wait for this one, so a call goes through no more than about so many bytes. */
enum { WORK = 1 << 22 };

/* Those of a list of Raw.t that are not done yet; nothing if it gives up. */
value burrow_group_add(value v, value by, value folds, value raws) {
  table *t = Table_val(v);
  const size_t paths = (size_t)t->by + t->folds;
  for (size_t work = 0; raws != Val_emptylist && work < WORK; raws = Field(raws, 1)) {
    const raw doc = document_of(Field(raws, 0));
    const enum outcome o = add(t, by, folds, doc);
    if (o == NO_MEMORY) caml_raise_out_of_memory();
    if (o != DONE) return Val_none;
    work += doc.size * paths;
  }
  return caml_alloc_some(raws);
}

static int add_value(void *context, raw v) {
  table *t = context;
  if (v.type == ABSENT || v.type == EMPTY) return 1;
  t->key.size = 0;
  t->found[0] = v;
  return encode(&t->key, v) && place(t);
}

/* each value at the path is a group: a distinct */
value burrow_group_add_values(value v, value path, value raws) {
  for (size_t work = 0; raws != Val_emptylist && work < WORK; raws = Field(raws, 1)) {
    const raw doc = document_of(Field(raws, 0));
    if (!values_at(path, doc, add_value, Table_val(v))) return Val_none;
    work += doc.size;
  }
  return caml_alloc_some(raws);
}

value burrow_group_ended(value v) { return Val_bool(Table_val(v)->given == Table_val(v)->count); }

enum { AT_ONCE = 256, PLACE = 3, TOTAL = 4, FLOATS = 3, LINK = 3, PAIR = 3 };
enum { OF_VALUE = LINK + PLACE + 1, OF_STATE = LINK + TOTAL + 1 + FLOATS + 1, OF_GROUP = LINK + PAIR };

static value place_of(heap *h, raw v) {
  value p = block(h, PLACE, 0);
  Field(p, 0) = Val_long((intnat)v.at);
  Field(p, 1) = Val_long(v.size);
  Field(p, 2) = Val_long(v.type);
  return p;
}

static value total_of(heap *h, const total *t) {
  value floats = block(h, FLOATS, Double_array_tag), v = block(h, TOTAL, 1);
  Store_double_flat_field(floats, 0, t->sum);
  Store_double_flat_field(floats, 1, t->lost);
  Store_double_flat_field(floats, 2, t->plain);
  Field(v, 0) = floats;
  Field(v, 1) = Val_long(t->ints);
  Field(v, 2) = Val_long(t->longs);
  Field(v, 3) = Val_long(t->doubles);
  return v;
}

/* The next groups, each with the values that it is for, and its states. One can be larger than a piece, so there is room for
   one part after the other. */
value burrow_group_next(value v) {
  CAMLparam0();
  CAMLlocal3(list, values, states);
  table *t = Table_val(v);
  size_t words = OF_GROUP + (size_t)t->by * OF_VALUE + (size_t)t->folds * OF_STATE;
  uint32_t n = t->count - t->given < AT_ONCE ? t->count - t->given : AT_ONCE;
  size_t left = n * words;
  heap h = { NULL, NULL };
  list = Val_emptylist;
  for (uint32_t i = t->given + n; i-- > t->given; left -= OF_GROUP) {
    group *g = group_at(t, i);
    state *s = states_of(t, g);
    values = states = Val_emptylist;
    for (uint32_t f = t->folds; f-- > 0; left -= OF_STATE) {
      room(&h, OF_STATE, left);
      states = block2(&h, 0, t->kinds[f] <= AVERAGE ? total_of(&h, &s[f].total) : place_of(&h, s[f].value), states);
    }
    for (uint32_t b = t->by; b-- > 0; left -= OF_VALUE) {
      room(&h, OF_VALUE, left);
      values = block2(&h, 0, place_of(&h, values_of(g)[b]), values);
    }
    room(&h, OF_GROUP, left);
    list = block2(&h, 0, block2(&h, 0, values, states), list);
  }
  t->given += n;
  CAMLreturn(list);
}
