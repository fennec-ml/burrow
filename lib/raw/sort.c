/* Sorting the documents of a scan. Of each only the key is kept, and where it lies. They are sorted in runs, and those are
   merged when they are asked for, so that no call takes long, however many there are. If only the first so many are wanted, a
   run is cut to them when it is full, and what comes after the last of them is not even added. Documents with equal keys come
   by their ids, so that one page after the other shows each of them once. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <stdlib.h>

#include "compare.h"
#include "key.h"
#include "scan.h"

typedef struct { uint64_t start; const uint8_t *key; size_t size; item found; } keyed; /* start: the first bytes of the key */
typedef struct chunk { struct chunk *next; size_t used, room; uint8_t at[]; } chunk;
typedef struct { keyed *all, *at, *end; size_t room; } run; /* those before [at] were given */

typedef struct {
  size_t skip, wanted, most; /* wanted: with those to skip; most: in a run */
  buffer key;
  chunk *keys;
  run *runs; /* the last one is being filled */
  size_t count, runs_room;
  int merging, bounded; /* bounded: nothing after [worst] counts */
  keyed worst;
} sort;

#define Sort_val(v) ((sort *)Nativeint_val(v))

enum { RUN = 4096, MOST_CUT = 32768, CHUNK = 1 << 16, AT_ONCE = 256 };

static int compare_entries(const void *a, const void *b) {
  const keyed *x = a, *y = b;
  if (x->start != y->start) return x->start < y->start ? -1 : 1;
  int c = compare_text(x->key, x->size, y->key, y->size);
  return c ? c : compare_text(x->found.key.mv_data, x->found.key.mv_size, y->found.key.mv_data, y->found.key.mv_size);
}

static const uint8_t *keep(sort *s, const uint8_t *key, size_t size) {
  if (!s->keys || s->keys->used + size > s->keys->room) {
    size_t room = !s->keys ? 1024 : s->keys->room < CHUNK ? 4 * s->keys->room : CHUNK;
    if (room < size) room = size;
    chunk *c = malloc(sizeof(chunk) + room);
    if (!c) return NULL;
    *c = (chunk){ s->keys, 0, room };
    s->keys = c;
  }
  uint8_t *to = s->keys->at + s->keys->used;
  memcpy(to, key, size);
  s->keys->used += size;
  return to;
}

static void forget(chunk *c) {
  while (c) { chunk *next = c->next; free(c); c = next; }
}

/* sorts the last run, and leaves the wanted ones if there are fewer: their keys move together */
static int finish_run(sort *s, int cut) {
  run *r = &s->runs[s->count - 1];
  qsort(r->at, r->end - r->at, sizeof(keyed), compare_entries);
  if ((size_t)(r->end - r->at) <= s->wanted) return 1;
  r->end = r->at + s->wanted;
  if (!cut) return 1;
  chunk *old = s->keys;
  s->keys = NULL;
  for (keyed *e = r->at; e < r->end; e++)
    if (!(e->key = keep(s, e->key, e->size))) { forget(old); return 0; }
  forget(old);
  s->bounded = 1;
  s->worst = r->end[-1];
  return 1;
}

static int new_run(sort *s) {
  if (s->count == s->runs_room) {
    size_t room = 2 * s->runs_room + 4;
    run *runs = realloc(s->runs, room * sizeof(run));
    if (!runs) return 0;
    s->runs = runs;
    s->runs_room = room;
  }
  s->runs[s->count++] = (run){ NULL, NULL, NULL, 0 };
  return 1;
}

/* a place at the end of the last run */
static keyed *place(sort *s) {
  run *r = s->count ? &s->runs[s->count - 1] : NULL;
  if (r && (size_t)(r->end - r->at) < r->room) return r->end++;
  if (r && r->room == s->most) {
    int cut = s->wanted <= MOST_CUT;
    if (!finish_run(s, cut)) return NULL;
    if (cut) return r->end++;
  }
  if (!r || r->room == s->most) {
    if (!new_run(s)) return NULL;
    r = &s->runs[s->count - 1];
  }
  size_t used = r->end - r->at, room = r->room ? 4 * r->room : 64;
  if (room > s->most) room = s->most;
  keyed *all = realloc(r->all, room * sizeof(keyed));
  if (!all) return NULL;
  *r = (run){ all, all, all + used + 1, room };
  return all + used;
}

/* false without memory */
static int add(sort *s, const uint8_t *key, size_t size, const item *found) {
  keyed e = { 0, key, size, *found };
  memcpy(&e.start, key, size < 8 ? size : 8);
  e.start = big64(e.start);
  if (s->bounded && compare_entries(&e, &s->worst) > 0) return 1;
  keyed *to = place(s);
  if (!to || !(e.key = keep(s, key, size))) return 0;
  *to = e;
  return 1;
}

value burrow_sort_create(value skip, value limit) {
  sort *s = calloc(1, sizeof(sort));
  if (!s) caml_raise_out_of_memory();
  s->skip = Long_val(skip);
  s->wanted = s->skip + Long_val(limit);
  s->most = s->wanted <= MOST_CUT && 2 * s->wanted > RUN ? 2 * s->wanted : RUN;
  return caml_copy_nativeint((intnat)s);
}

value burrow_sort_close(value v) {
  sort *s = Sort_val(v);
  for (size_t i = 0; i < s->count; i++) free(s->runs[i].all);
  free(s->runs);
  free(s->key.at);
  forget(s->keys);
  free(s);
  return Val_unit;
}

/* the batch of a scan; what is not decided stays in it, and so does what has a key that only OCaml can tell */
value burrow_sort_take(value v, value from, value order) {
  sort *s = Sort_val(v);
  batch *all = batch_of(from);
  uint32_t left = 0;
  for (uint32_t i = 0; i < all->count; i++) {
    item *found = &all->items[i];
    int known = found->sure;
    s->key.size = 0;
    for (value l = order; known && l != Val_emptylist; l = Field(l, 1))
      known = encode_for_sort(&s->key, Field(Field(l, 0), 1), Long_val(Field(Field(l, 0), 2)) < 0, document(found));
    if (!known) all->items[left++] = *found;
    else if (!add(s, s->key.at, s->key.size, found)) caml_raise_out_of_memory();
  }
  all->count = left;
  return Val_unit;
}

value burrow_sort_add(value v, value raw_, value key) {
  item found = { { Long_val(Field(raw_, 1)), (void *)Long_val(Field(raw_, 0)) }, { Long_val(Field(raw_, 3)), (void *)Long_val(Field(raw_, 2)) }, 1 };
  if (!add(Sort_val(v), (bytes)String_val(key), string_size(key), &found)) caml_raise_out_of_memory();
  return Val_unit;
}

/* ---- the result -------------------------------------------------------------------------------------- */

/* the run with the least keyed first */
static void sink(sort *s, size_t i) {
  run moved = s->runs[i];
  for (size_t child; (child = 2 * i + 1) < s->count; i = child) {
    if (child + 1 < s->count && compare_entries(s->runs[child + 1].at, s->runs[child].at) < 0) child++;
    if (compare_entries(s->runs[child].at, moved.at) > 0) break;
    s->runs[i] = s->runs[child];
  }
  s->runs[i] = moved;
}

value burrow_sort_ended(value v) { return Val_bool(Sort_val(v)->merging && (Sort_val(v)->count == 0 || Sort_val(v)->wanted == 0)); }

value burrow_sort_next(value v, value most) {
  sort *s = Sort_val(v);
  item found[AT_ONCE];
  uint32_t n = 0;
  if (!s->merging) {
    if (s->count && !finish_run(s, 0)) caml_raise_out_of_memory();
    for (size_t i = s->count / 2; i-- > 0;) sink(s, i);
    s->merging = 1;
  }
  for (int i = 0; i < 16 * AT_ONCE && n < AT_ONCE && n < Long_val(most) && s->count && s->wanted; i++) {
    run *r = s->runs;
    if (s->skip) s->skip--; else found[n++] = r->at->found;
    s->wanted--;
    if (++r->at == r->end) {
      free(r->all);
      *r = s->runs[--s->count];
    }
    if (s->count > 1) sink(s, 0);
  }
  return raw_list(found, n);
}
