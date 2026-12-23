/* Sorting the documents of a scan. Of each only the key is kept, and where it lies. They are sorted in piles, and those are
   merged when they are asked for, so that no call takes long, however many there are. If only the first so many are wanted, a
   pile is cut to them when it is full, and what comes after the last of them is not even added. Documents with equal keys come
   by their ids, so that one page after the other shows each of them once. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <stdlib.h>

#include "arena.h"
#include "collate.h"
#include "key.h"
#include "queue.h"
#include "scan.h"

typedef struct { uint64_t start; const uint8_t *key; size_t size; item found; } keyed; /* start: the first bytes of the key */
typedef struct { keyed *all, *at, *end; size_t room; } pile; /* those before [at] were given */

typedef struct {
  size_t skip, wanted, most, taken; /* wanted: with those to skip; most: in a pile */
  buffer key;
  arena *keys;
  pile *piles; /* the last one is being filled */
  size_t count, room;
  int merging, bounded; /* bounded: nothing after [worst] counts */
  keyed worst;
} sort;

#define Sort_val(v) ((sort *)Nativeint_val(v))

enum { PILE = 4096, MOST_CUT = 32768 };

static int compare_entries(const void *a, const void *b) {
  const keyed *x = a, *y = b;
  if (x->start != y->start) return x->start < y->start ? -1 : 1;
  int c = compare_text(x->key, x->size, y->key, y->size);
  return c ? c : compare_text(x->found.key.mv_data, x->found.key.mv_size, y->found.key.mv_data, y->found.key.mv_size);
}

/* sorts the last pile, and leaves the wanted ones if there are fewer: their keys move together */
static int finish(sort *s, int cut) {
  pile *p = &s->piles[s->count - 1];
  qsort(p->at, p->end - p->at, sizeof(keyed), compare_entries);
  if ((size_t)(p->end - p->at) <= s->wanted) return 1;
  p->end = p->at + s->wanted;
  if (!cut) return 1;
  arena *old = s->keys;
  s->keys = NULL;
  for (keyed *e = p->at; e < p->end; e++)
    if (!(e->key = keep(&s->keys, e->key, e->size))) { forget(old); return 0; }
  forget(old);
  s->bounded = 1;
  s->worst = p->end[-1];
  return 1;
}

static int new_pile(sort *s) {
  if (s->count == s->room) {
    size_t room = 2 * s->room + 4;
    pile *piles = realloc(s->piles, room * sizeof(pile));
    if (!piles) return 0;
    s->piles = piles;
    s->room = room;
  }
  s->piles[s->count++] = (pile){ NULL, NULL, NULL, 0 };
  return 1;
}

/* where the next one goes, at the end of the last pile */
static keyed *slot(sort *s) {
  pile *p = s->count ? &s->piles[s->count - 1] : NULL;
  if (p && (size_t)(p->end - p->at) < p->room) return p->end++;
  if (p && p->room == s->most) {
    int cut = s->wanted <= MOST_CUT;
    if (!finish(s, cut)) return NULL;
    if (cut) return p->end++;
  }
  if (!p || p->room == s->most) {
    if (!new_pile(s)) return NULL;
    p = &s->piles[s->count - 1];
  }
  size_t used = p->end - p->at, room = p->room ? 4 * p->room : 64;
  if (room > s->most) room = s->most;
  keyed *all = realloc(p->all, room * sizeof(keyed));
  if (!all) return NULL;
  *p = (pile){ all, all, all + used + 1, room };
  return all + used;
}

/* false without memory */
static int add(sort *s, const uint8_t *key, size_t size, const item *found) {
  keyed e = { first_eight(key, size), key, size, *found };
  s->taken++;
  if (s->bounded && compare_entries(&e, &s->worst) > 0) return 1;
  keyed *to = slot(s);
  if (!to || !(e.key = keep(&s->keys, key, size))) return 0;
  *to = e;
  return 1;
}

value burrow_sort_create(value skip, value limit) {
  sort *s = calloc(1, sizeof(sort));
  if (!s) caml_raise_out_of_memory();
  s->skip = Long_val(skip);
  s->wanted = s->skip + Long_val(limit);
  s->most = s->wanted <= MOST_CUT && 2 * s->wanted > PILE ? 2 * s->wanted : PILE;
  return caml_copy_nativeint((intnat)s);
}

value burrow_sort_close(value v) {
  sort *s = Sort_val(v);
  for (size_t i = 0; i < s->count; i++) free(s->piles[i].all);
  free(s->piles);
  free(s->key.at);
  forget(s->keys);
  free(s);
  return Val_unit;
}

/* Sorter.t */
enum { FIELDS = 0, COLLATION = 5 };

/* the batch of a scan; what is not decided stays in it, and so does what has a key that only OCaml can tell */
value burrow_sort_take(value v, value from, value order) {
  sort *s = Sort_val(v);
  batch *all = batch_of(from);
  uint32_t left = 0;
  s->key.plain = plain_of(Field(order, COLLATION));
  for (uint32_t i = 0; i < all->count; i++) {
    item *found = &all->items[i];
    s->key.size = 0;
    if (!found->sure || !encode_for_sort(&s->key, Field(order, FIELDS), document(found))) all->items[left++] = *found;
    else if (!add(s, s->key.at, s->key.size, found)) caml_raise_out_of_memory();
  }
  all->count = left;
  return Val_unit;
}

value burrow_sort_add(value v, value raw_, value key) {
  item found = item_of(raw_);
  if (!add(Sort_val(v), (bytes)String_val(key), string_size(key), &found)) caml_raise_out_of_memory();
  return Val_unit;
}

value burrow_sort_taken(value v) { return Val_long(Sort_val(v)->taken); }

/* ---- the result -------------------------------------------------------------------------------------- */

static int before(const void *a, const void *b) { return compare_entries(((const pile *)a)->at, ((const pile *)b)->at) < 0; }

value burrow_sort_ended(value v) { return Val_bool(Sort_val(v)->merging && (Sort_val(v)->count == 0 || Sort_val(v)->wanted == 0)); }

value burrow_sort_next(value v, value most) {
  sort *s = Sort_val(v);
  item found[GIVEN];
  uint32_t n = 0;
  if (!s->merging) {
    if (s->count && !finish(s, 0)) caml_raise_out_of_memory();
    for (size_t i = 1; i < s->count; i++) { pile p = s->piles[i]; rise(s->piles, i, sizeof p, &p, before); }
    s->merging = 1;
  }
  for (int i = 0; i < STEPS && n < GIVEN && n < Long_val(most) && s->count && s->wanted; i++) {
    pile p = s->piles[0];
    if (s->skip) s->skip--; else found[n++] = p.at->found;
    s->wanted--;
    if (++p.at == p.end) {
      free(p.all);
      p = s->piles[--s->count];
    }
    sink(s->piles, s->count, sizeof p, &p, before);
  }
  return raw_list(found, n);
}
