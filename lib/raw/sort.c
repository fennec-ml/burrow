/* Sorting the documents of a scan. Of each only the key is kept, and where it lies. They are sorted in piles, and those are
   merged when they are asked for, so that no call takes long, however many there are. If only the first so many are wanted, a
   pile is cut to them when it is full, and what comes after the last of them is not even added.

   A text is a key with the id of its document, so that those with equal keys come by their ids, and one page after the other shows each
   of them once. Behind it is its item. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>

#include "collate.h"
#include "held.h"
#include "key.h"
#include "lines.h"
#include "queue.h"
#include "scan.h"

typedef struct { buffer texts; line *lines, first; uint32_t count, room, at; } pile; /* first: of those that are left, from [at] on */

typedef struct {
  size_t skip, wanted, most, taken; /* wanted: with those to skip; most: in a pile */
  pile *piles; /* the last one is being filled */
  size_t count, room;
  int merging, bounded; /* bounded: nothing after [last] counts, which is in the last pile */
  line last;
  buffer other; /* where the texts of that go next */
} sort;

#define Sort_val(v) ((sort *)Nativeint_val(v))

enum { PILE = 4096, FEW = 256, MOST_CUT = 32768, MOST_BYTES = 1 << 26 };

static void drop(pile *p) { free(p->texts.at); free(p->lines); }

/* leaves the first ones, whose texts move together; false without memory, as all of these */
static int cut(sort *s, pile *p) {
  buffer *b = &s->other, old = p->texts;
  b->size = 0;
  p->count = s->wanted;
  for (line *l = p->lines; l < p->lines + p->count; l++) {
    if (!put(b, old.at + l->at, l->size + sizeof(item))) return 0;
    *l = line_of(b->at, b->size - l->size - sizeof(item), l->size);
  }
  p->texts = *b;
  s->other = old;
  s->bounded = 1;
  s->last = p->lines[p->count - 1];
  return 1;
}

/* where the next one goes: the last pile, or a new one */
static pile *with_room(sort *s) {
  pile *p = s->count ? &s->piles[s->count - 1] : NULL;
  if (p && (p->count == s->most || p->texts.size > MOST_BYTES)) {
    sort_lines(p->texts.at, p->lines, p->count);
    if (s->wanted > MOST_CUT || p->count < 2 * s->wanted) p = NULL;
    else if (!cut(s, p)) return NULL;
  }
  if (!p) {
    if (s->count == s->room) {
      pile *more = realloc(s->piles, (2 * s->room + 4) * sizeof(pile));
      if (!more) return NULL;
      s->piles = more;
      s->room = 2 * s->room + 4;
    }
    p = &s->piles[s->count++];
    *p = (pile){ .count = 0 };
    s->bounded = s->wanted == 0; /* by a text that has no bytes: nothing is before that */
  }
  if (p->count == p->room) {
    uint32_t room = p->room ? 4 * p->room : FEW;
    line *more = realloc(p->lines, room * sizeof(line));
    if (!more) return NULL;
    p->lines = more;
    p->room = room;
  }
  return p;
}

/* the key of a document is at the end of the texts, from there on */
static int add(sort *s, pile *p, size_t from, const item *found) {
  buffer *b = &p->texts;
  s->taken++;
  if (!s->bounded || first_eight(b->at + from, b->size - from) <= s->last.start) {
    if (!put(b, found->key.mv_data, found->key.mv_size)) return 0;
    line l = line_of(b->at, from, b->size - from);
    if (!s->bounded || is_before(b->at, &l, b->at, &s->last)) {
      p->lines[p->count++] = l;
      return put(b, found, sizeof(item)) && b->size <= UINT32_MAX;
    }
  }
  b->size = from;
  return 1;
}

value burrow_sort_create(value skip, value limit) {
  sort *s = calloc(1, sizeof(sort));
  if (!s) caml_raise_out_of_memory();
  s->skip = Long_val(skip);
  s->wanted = s->skip + Long_val(limit);
  s->most = s->wanted > MOST_CUT ? PILE : 2 * s->wanted > FEW ? 2 * s->wanted : FEW;
  return caml_copy_nativeint((intnat)s);
}

value burrow_sort_close(value v) {
  sort *s = Sort_val(v);
  for (size_t i = 0; i < s->count; i++) drop(&s->piles[i]);
  free(s->piles);
  free(s->other.at);
  free(s);
  return Val_unit;
}

/* Sorter.t */
enum { FIELDS = 0, COLLATION = 5 };

/* the items of a scan; what is not decided stays there, and so does what has a key that only OCaml can tell */
value burrow_sort_take(value v, value from, value order) {
  sort *s = Sort_val(v);
  items *all = items_of(from);
  uint32_t left = 0;
  const value fields = Field(order, FIELDS), letters = letters_of(Field(order, COLLATION));
  const uint32_t paths = length(fields);
  for (uint32_t i = 0; i < all->count; i++) {
    const item *found = &all->items[i];
    pile *p = with_room(s);
    if (!p) caml_raise_out_of_memory();
    size_t start = p->texts.size;
    if (found->sure && !is_too_large(found, paths) && encode_for_sort(&p->texts, fields, document(found), letters)) {
      if (!add(s, p, start, found)) caml_raise_out_of_memory();
    } else {
      p->texts.size = start;
      all->items[left++] = *found;
    }
  }
  all->count = left;
  return Val_unit;
}

value burrow_sort_add(value v, value raw_, value key) {
  item found = item_of(raw_);
  pile *p = with_room(Sort_val(v));
  size_t from = p ? p->texts.size : 0;
  if (!p || !put(&p->texts, String_val(key), string_size(key)) || !add(Sort_val(v), p, from, &found)) caml_raise_out_of_memory();
  return Val_unit;
}

value burrow_sort_taken(value v) { return Val_long(Sort_val(v)->taken); }

/* ---- the result -------------------------------------------------------------------------------------- */

static int before(const void *a, const void *b) {
  const pile *p = a, *q = b;
  return is_before(p->texts.at, &p->first, q->texts.at, &q->first);
}

/* false if there is no other, as in a pile whose documents were all left to OCaml */
static int go_on(pile *p) {
  if (p->at == p->count) return 0;
  p->first = line_of(p->texts.at, p->lines[p->at].at, p->lines[p->at].size);
  p->at++;
  return 1;
}

value burrow_sort_ended(value v) { return Val_bool(Sort_val(v)->merging && (Sort_val(v)->count == 0 || Sort_val(v)->wanted == 0)); }

/* the piles, of which the last one is not sorted yet, become a queue */
static void begin_to_merge(sort *s) {
  size_t piles = s->count;
  if (piles) sort_lines(s->piles[piles - 1].texts.at, s->piles[piles - 1].lines, s->piles[piles - 1].count);
  s->count = 0;
  for (size_t i = 0; i < piles; i++) {
    pile p = s->piles[i];
    if (go_on(&p)) rise(s->piles, s->count++, sizeof p, &p, before);
    else drop(&p);
  }
  s->merging = 1;
}

value burrow_sort_next(value v, value most) {
  sort *s = Sort_val(v);
  item found[GIVEN];
  uint32_t n = 0;
  if (!s->merging) begin_to_merge(s);
  for (int i = 0; i < STEPS && n < GIVEN && n < Long_val(most) && s->count && s->wanted; i++) {
    pile p = s->piles[0];
    if (s->skip) s->skip--;
    else memcpy(&found[n++], p.texts.at + p.first.at + p.first.size, sizeof(item));
    s->wanted--;
    if (!go_on(&p)) {
      drop(&p);
      p = s->piles[--s->count];
    }
    sink(s->piles, s->count, sizeof p, &p, before);
  }
  return raw_list(found, n);
}
