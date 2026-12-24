#include "shown.h"

#include <caml/alloc.h>

#include "filter.h"
#include "found.h"
#include "path.h"

/* ---- reading it ------------------------------------------------------------------------------------------------ */

/* Shown.t, Projection.t, its tree and its nodes, and what cuts an array */
enum { PROJECTION, PLACES };
enum { OTHERS, TREE, CUTS };
enum { NODES, SIZE };
#define Keep Val_int(0)
#define Drop Val_int(1)
enum { Compute, Tree, First };
#define Matched Val_int(0)
enum { SKIP, MOST };

/* the parts of a tree side by side, and what is inside of them behind these */
static int lay(shown *s, value tree, uint32_t *from) {
  const uintnat count = Long_val(Field(tree, SIZE));
  if (count > PARTS - s->used) return 0;
  part *p = s->parts + (*from = s->used);
  s->used += count;
  for (value l = Field(tree, NODES); l != Val_emptylist; l = Field(l, 1), p++) {
    const value name = Field(Field(l, 0), 0), node = Field(Field(l, 0), 1);
    const size_t size = string_size(name);
    *p = (part){ .name = name, .size = size, .mask = size < 8 ? (1ull << 8 * size) - 1 : ~0ull, .becomes = node == Drop ? GOES : STAYS };
    p->start = load64((bytes)String_val(name)) & p->mask;
    if (Is_long(node)) continue;
    if (Tag_val(node) == Compute) return 0;
    p->becomes = Tag_val(node) == Tree ? INSIDE : FIRST;
    if (p->becomes == FIRST) p->inner = Field(node, 0), s->firsts = 1;
    else {
      p->parts.count = Long_val(Field(Field(node, 0), SIZE));
      if (!lay(s, Field(node, 0), &p->parts.from)) return 0;
    }
  }
  return 1;
}

/* no array has so many elements */
static int32_t clamped(value n) { return Long_val(n) > INT32_MAX ? INT32_MAX : (int32_t)Long_val(n); }

/* The path of a cut leads to a field that stays. */
static void put_cut(shown *s, value path, value how) {
  part *parts = s->parts, *p = NULL;
  for (; path != Val_emptylist; path = Field(path, 1)) {
    const value name = Field(path, 0);
    for (p = parts; string_size(p->name) != string_size(name) || memcmp(String_val(p->name), String_val(name), p->size) != 0;) p++;
    if (how == Matched) p->cut = 1;
    if (p->becomes == INSIDE) parts = s->parts + p->parts.from;
  }
  if (how == Matched) return;
  p->becomes = SOME;
  p->some.skip = clamped(Field(how, SKIP));
  p->some.most = clamped(Field(how, MOST));
}

int read_shown(shown *s, value v) {
  const value projection = Field(v, PROJECTION), tree = Field(projection, TREE);
  uint32_t from;
  s->places = Field(v, PLACES);
  s->others = Bool_val(Field(projection, OTHERS));
  s->firsts = 0;
  s->used = 0;
  s->count = Long_val(Field(tree, SIZE));
  if (!lay(s, tree, &from)) return 0;
  s->cuts = Field(projection, CUTS) != Val_emptylist;
  for (value l = Field(projection, CUTS); l != Val_emptylist; l = Field(l, 1)) put_cut(s, Field(Field(l, 0), 0), Field(Field(l, 0), 1));
  return 1;
}

/* ---- writing ------------------------------------------------------------------------------------------------------ */

/* The most that is done for one document: about five milliseconds. A step is a field or an element that is looked at. */
enum { MOST_STEPS = 1 << 21 };

typedef struct { const shown *s; raw whole; uint8_t *at; const uint8_t *end; size_t steps; intnat why; } task;

static int fails(task *t, intnat why) { t->why = why; return 0; }

static inline int put(task *t, const void *from, size_t size) {
  if ((size_t)(t->end - t->at) < size) return fails(t, NO_ROOM);
  memcpy(t->at, from, size);
  t->at += size;
  return 1;
}

/* a document or an array: where its size will be */
static inline uint8_t *begins(task *t) {
  uint8_t *const at = t->at;
  static const uint8_t size[4];
  return put(t, size, 4) ? at : NULL;
}

static inline int ends(task *t, uint8_t *begun) {
  static const uint8_t zero;
  if (!put(t, &zero, 1)) return 0;
  const uint32_t size = little32((uint32_t)(t->at - begun));
  memcpy(begun, &size, 4);
  return 1;
}

/* the type of an element, and its number, which is its name there */
static inline int put_number(task *t, uint8_t type, uintnat n) {
  uint8_t name[24], *const end = name + sizeof name, *from;
  end[-1] = 0;
  from = digits(end - 1, n);
  *--from = type;
  return put(t, from, end - from);
}

static inline const part *part_of(const part *parts, uint32_t count, const field *f, bytes end) {
  uint64_t start = 0;
  if (end - f->name >= 8) start = load64(f->name);
  else { memcpy(&start, f->name, f->name_size); start = little64(start); }
  for (const part *p = parts; p < parts + count; p++)
    if (((start ^ p->start) & p->mask) == 0 && f->name_size == p->size && (p->size <= 8 || memcmp(f->name + 8, String_val(p->name) + 8, p->size - 8) == 0)) return p;
  return NULL;
}

/* what is still to be cut on the way down: the first array of the path of [a.b.$], and with a [$slice] all but those that lie directly in an array */
enum { TO_CUT = 1, TO_SLICE = 2 };

static int put_inside(task *t, raw v, const part *p, int state, int levels);

static inline int is_too_much(task *t, size_t steps) { return (t->steps += steps) > MOST_STEPS; }

/* the elements from this one on, so many of them if there are, and at least so many */
static int put_some(task *t, raw array, intnat skip, intnat most, intnat least) {
  uint8_t *const begun = begins(t);
  rest r = inside(array);
  field f;
  int found = FOUND;
  intnat n = 0;
  if (!begun) return 0;
  for (intnat i = 0; n < most && (found = next(&r, &f)) == FOUND; i++) {
    if (is_too_much(t, 1)) return fails(t, NOT_HERE);
    if (i >= skip && !(put_number(t, f.value.type, n++) && put(t, f.value.at, f.value.size))) return 0;
  }
  if (found == BROKEN || n < least) return fails(t, NOT_HERE);
  return ends(t, begun);
}

static intnat elements(raw array) {
  rest r = inside(array);
  field f;
  intnat n = 0;
  while (next(&r, &f) == FOUND) n++;
  return n;
}

/* the element that made the document match, and that is there */
static intnat matching_place(task *t) {
  size_t work = 0;
  const intnat place = place_that_matched(t->s->places, t->whole, &work);
  t->steps += work;
  return place;
}

static int put_slice(task *t, raw array, const part *p) {
  intnat skip = p->some.skip;
  if (skip < 0) {
    const intnat n = elements(array);
    t->steps += n;
    skip = n + skip < 0 ? 0 : n + skip;
  }
  return put_some(t, array, skip, p->some.most, 0);
}

static int put_matching(task *t, raw array) {
  const intnat place = matching_place(t);
  return place < 0 ? fails(t, NOT_HERE) : put_some(t, array, place, 1, 1);
}

/* Of the first array in the document with this name the first element that meets what is asked, if there are such ones. */
static int put_first(task *t, const part *p) {
  raw array, element;
  size_t work = 0;
  const int found = lookup(inside(t->whole), p->name, &array);
  if (found == BROKEN) return fails(t, NOT_HERE);
  if (found == END || array.type != ARRAY) return 1;
  const enum answer a = first_that_meets(array, p->inner, &element, &work);
  t->steps += work;
  if (a != YES) return a == NO ? 1 : fails(t, NOT_HERE);
  const uint8_t type = ARRAY;
  if (!put(t, &type, 1) || !put(t, String_val(p->name), p->size + 1)) return 0;
  uint8_t *const begun = begins(t);
  return begun && put_number(t, element.type, 0) && put(t, element.at, element.size) && ends(t, begun);
}

/* what becomes of a field, now that its value is known */
static inline int fate(const part *p, int type, int others, int state) {
  switch (p->becomes) {
    case INSIDE: return type == DOCUMENT || type == ARRAY || type == POINTER ? INSIDE : others ? STAYS : GOES;
    case SOME: return type == ARRAY && state & TO_SLICE ? SOME : STAYS;
    case FIRST: return others ? FIRST : GOES;
    default: return p->cut && type == ARRAY && state & TO_CUT ? INSIDE : p->becomes;
  }
}

/* Of fields with the same name one is cut: which one, OCaml knows if this is not the first. */
static int is_first(raw document, value name, bytes at) {
  raw first;
  return lookup(inside(document), name, &first) == FOUND && first.at == at;
}

/* What stays as it is, one field after the other, is copied at once, [kept] is where that begins. As in OCaml, no more fields are looked for than there are
   names. */
static int put_document(task *t, raw document, uint32_t from, uint32_t count, int state, int levels) {
  const part *const parts = t->s->parts + from;
  const int others = t->s->others;
  uint8_t *const begun = begins(t);
  rest r = inside(document);
  bytes kept = NULL;
  field f;
  int found = FOUND;
  if (!begun) return 0;
  if (levels == 0) return fails(t, NOT_HERE);
  for (uint32_t left = count; left > 0 && (found = next(&r, &f)) == FOUND;) {
    const part *const p = part_of(parts, count, &f, r.end);
    const int becomes = p ? fate(p, f.value.type, others, state) : others ? STAYS : GOES;
    if (p && t->s->cuts && !is_first(document, p->name, f.value.at)) return fails(t, NOT_HERE);
    left -= p != NULL;
    if (is_too_much(t, 1 + count / 8)) return fails(t, NOT_HERE);
    if (becomes == STAYS) { if (!kept) kept = f.name - 1; continue; }
    if (kept && !put(t, kept, f.name - 1 - kept)) return 0;
    kept = NULL;
    if (becomes == GOES) continue;
    if (becomes == FIRST) { if (!put_first(t, p)) return 0; continue; }
    if (!put(t, f.name - 1, f.value.at - (f.name - 1))) return 0;
    if (!(becomes == SOME ? put_slice(t, f.value, p) : p->becomes == STAYS ? put_matching(t, f.value) : put_inside(t, f.value, p, state, levels - 1))) return 0;
  }
  if (found == BROKEN || r.at > r.end) return fails(t, NOT_HERE);
  if (others && !kept) kept = r.at;
  if (kept && !put(t, kept, (others ? r.end : r.at) - kept)) return 0;
  if (t->s->firsts && !others && from == 0)
    for (const part *p = parts; p < parts + count; p++)
      if (p->becomes == FIRST && !put_first(t, p)) return 0;
  return ends(t, begun);
}

/* of an array the documents and arrays in it, and what else there is with the other fields */
static int put_inside(task *t, raw v, const part *p, int state, int levels) {
  if (v.type == DOCUMENT) return put_document(t, v, p->parts.from, p->parts.count, state, levels);
  if (v.type == POINTER || levels == 0) return fails(t, NOT_HERE);
  const int cut = p->cut && state & TO_CUT, others = t->s->others;
  const intnat only = cut ? matching_place(t) : 0;
  uint8_t *const begun = begins(t);
  rest r = inside(v);
  field f;
  int found = FOUND;
  intnat n = 0;
  if (!begun) return 0;
  if (only < 0) return fails(t, NOT_HERE);
  state &= ~TO_CUT;
  while (!(cut && n > only) && (found = next(&r, &f)) == FOUND) {
    const int type = f.value.type, goes_on = type == DOCUMENT || type == ARRAY || type == POINTER;
    if (is_too_much(t, 1)) return fails(t, NOT_HERE);
    if (!goes_on && !others) continue;
    if (n++ < only) continue;
    if (!put_number(t, type, n - 1 - only)) return 0;
    if (!(goes_on ? put_inside(t, f.value, p, type == ARRAY ? state & ~TO_SLICE : state, levels - 1) : put(t, f.value.at, f.value.size))) return 0;
  }
  if (found == BROKEN || (cut && n <= only)) return fails(t, NOT_HERE);
  return ends(t, begun);
}

intnat show(const shown *s, raw document, uint8_t *at, const uint8_t *end, size_t *work) {
  task t = { s, document, at, end, 0, 0 };
  const int done = put_document(&t, document, 0, s->count, TO_CUT | TO_SLICE, LEVELS);
  *work += t.steps;
  return done ? t.at - at : t.why;
}

/* ---- one document ---------------------------------------------------------------------------------------------------- */

/* What is shown is made here, or if it can be more than that, in memory of its own. */
enum { SMALL = 1 << 12 };

/* so many bytes at [*at], or NOT_HERE */
static intnat show_one(value v, value raw_, uint8_t *small, uint8_t **at) {
  const item found = item_of(raw_);
  const size_t size = found.document.mv_size;
  size_t work = 0;
  shown s;
  if (!read_shown(&s, v)) return NOT_HERE;
  *at = size <= SMALL ? small : malloc(size);
  return *at ? show(&s, document(&found), *at, *at + size, &work) : NOT_HERE;
}

/* its bytes, or none if that is for OCaml */
value burrow_shown_encode(value v, value raw) {
  uint8_t small[SMALL], *at = small;
  const intnat size = show_one(v, raw, small, &at);
  const value text = caml_alloc_initialized_string(size < 0 ? 0 : size, (const char *)at);
  if (at != small) free(at);
  return text;
}

value burrow_raw_decode(value names, value at, value size, value type, value wanted);

/* the same as OCaml's value, or Null */
value burrow_shown_decode(value names, value v, value raw) {
  uint8_t small[SMALL], *at = small;
  const intnat size = show_one(v, raw, small, &at);
  const value made = size < 0 ? Null : burrow_raw_decode(names, Val_long((intnat)at), Val_long(size), Val_long(DOCUMENT), Val_none);
  if (at != small) free(at);
  return made;
}
