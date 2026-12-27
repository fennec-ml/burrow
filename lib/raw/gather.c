#include "gather.h"

#include "hash.h"

/* The names on the paths are a tree, and each level of it is for the documents at one place: first those of a batch, then what is at the first names in
   them, and so on.

   Nothing is expected of the names in a document. They can come in any order, some can be missing, and most are nobody's: there can be hundreds of those. So
   a step over a field has few branches, for a processor that has guessed wrong which way one goes loses the time of several steps. And as each step has to
   wait for the size that the last one has found, some documents are gone through in turns. */

typedef struct level level;

typedef struct {
  uint64_t start, last; /* the first eight bytes of its name, with zeros behind a shorter one, and the last eight of a longer one */
  bytes name;
  uint32_t size, next; /* another one with the same place, or 0 */
  int field;           /* of which it is the last name, or -1 */
  uint32_t under, end; /* the fields that are inside of it */
  level *inside;       /* or NULL */
  slot *found;         /* for each row, and ABSENT if there is nothing yet: only the first of two fields with one name counts */
} wanted;

typedef struct { bytes at, end; uint32_t row; } document_in;

struct level {
  wanted *wanted;       /* the first one is none */
  uint32_t count, shift;
  uint32_t *places;     /* by the start of a name: who it can be, or 0 */
  document_in *documents;
  int *plain;           /* that of the gathering */
};

typedef struct { level top; uint32_t *under; int planted; } tree;

/* Which of them are asked for in one go: those that decide, the others, or all. */
enum { DECIDING, OTHERS, ALL, PASSES };

struct gathering {
  arena **all;
  tree trees[PASSES];
  value paths;
  uint32_t fields, first; /* so many of them decide */
  int lazily;             /* the others come when that is done */
  int plain;              /* as in the batch */
  uint64_t batches, many;
  double costs[PASSES], chosen; /* of a document, and how many of them count: as it was the last time */
  vector *vectors;
  uint32_t room; /* for so many rows in the next one, and in all that the trees have */
  slot *slots;   /* one after the other for each field */
};

static const slot nothing = { .type = ABSENT, .at = (bytes) "" };

/* ---- the tree ------------------------------------------------------------------------------------------------ */

enum { FEWEST_PLACES = 8 /* bits */, PLACES = 16 /* for each name */ };

static inline uint64_t start_of(uint64_t eight, uint64_t zeros) { return eight & (zeros ^ (zeros - 1)); }
static inline uint32_t *place_of(const level *l, uint64_t start, uint64_t many) { return &l->places[start * many >> l->shift]; }

static inline int is_name(const wanted *w, uint64_t start, bytes name, uint32_t size) {
  if (w->start != start) return 0;
  return size < 8 || (w->size == size && w->last == load64(name + size - 8) && (size <= 16 || memcmp(w->name + 8, name + 8, size - 16) == 0));
}

static void put_in_place(level *l, uint32_t n, uint64_t many) {
  uint32_t *place = place_of(l, l->wanted[n].start, many);
  l->wanted[n].next = *place;
  *place = n;
}

static int make_room(gathering *g, level *l) {
  const uint32_t bits = l->places ? 64 - l->shift + 1 : FEWEST_PLACES;
  const size_t room = (size_t)1 << bits;
  uint32_t *places = allot(g->all, room * sizeof(uint32_t));
  wanted *more = allot(g->all, (room / PLACES + 1) * sizeof(wanted));
  if (!places || !more) return 0;
  memset(places, 0, room * sizeof(uint32_t));
  if (l->count > 0) memcpy(more, l->wanted, (l->count + 1) * sizeof(wanted));
  l->places = places;
  l->wanted = more;
  l->shift = 64 - bits;
  l->plain = &g->plain;
  for (uint32_t n = 1; n <= l->count; n++) put_in_place(l, n, g->many);
  return l->documents || (l->documents = allot(g->all, g->room * sizeof(document_in)));
}

static wanted *want(gathering *g, level *l, value of) {
  const bytes name = (bytes)String_val(of);
  const uint64_t eight = load64(name), start = start_of(eight, zeros(eight));
  const uint32_t size = (uint32_t)string_size(of);
  if (l->places) for (uint32_t n = *place_of(l, start, g->many); n; n = l->wanted[n].next) if (is_name(&l->wanted[n], start, name, size)) return &l->wanted[n];
  if ((!l->places || (l->count + 1) * PLACES > 1ull << (64 - l->shift)) && !make_room(g, l)) return NULL;
  l->wanted[++l->count] = (wanted){ .start = start, .last = size < 8 ? 0 : load64(name + size - 8), .name = name, .size = size, .field = -1 };
  put_in_place(l, l->count, g->many);
  return &l->wanted[l->count];
}

static int want_path(gathering *g, level *l, value path, int field) {
  for (;;) {
    wanted *w = want(g, l, name_in(path));
    if (!w) return 0;
    path = rest_of(path);
    if (!path) { w->field = field; return 1; }
    if (!w->inside) {
      if (!(w->inside = allot(g->all, sizeof(level)))) return 0;
      *w->inside = (level){ 0 };
    }
    l = w->inside;
  }
}

/* The fields of each level lie one after the other, with those that are further inside among them. */
static int number_fields(gathering *g, tree *t, level *l, uint32_t *n) {
  for (uint32_t i = 1; i <= l->count; i++) {
    wanted *w = &l->wanted[i];
    w->under = *n;
    if (w->inside && !number_fields(g, t, w->inside, n)) return 0;
    w->end = *n;
    if (w->field >= 0) t->under[(*n)++] = (uint32_t)w->field;
    w->found = w->field >= 0 ? g->slots + (size_t)w->field * g->room : allot(g->all, g->room * sizeof(slot));
    if (!w->found) return 0;
  }
  return 1;
}

static tree *plant(gathering *g, int which) {
  tree *t = &g->trees[which];
  const uint32_t from = which == OTHERS ? g->first : 0, to = which == DECIDING ? g->first : g->fields;
  uint32_t n = 0;
  if (t->planted) return t;
  if (!(t->under = allot(g->all, (size_t)(to - from) * sizeof(uint32_t)))) return NULL;
  for (uint32_t i = from; i < to; i++) if (!want_path(g, &t->top, Field(g->paths, i), (int)i)) return NULL;
  if (!number_fields(g, t, &t->top, &n)) return NULL;
  t->planted = 1;
  return t;
}

/* Room for more rows, and new trees with it. */
static int make_room_for(gathering *g, uint32_t rows) {
  g->room = room_for(rows);
  if (!(g->slots = allot(g->all, (size_t)g->fields * g->room * sizeof(slot)))) return 0;
  for (uint32_t i = 0; i < g->fields; i++) g->vectors[i] = (vector){ .form = SLOTS, .slots = g->slots + (size_t)i * g->room };
  memset(g->trees, 0, sizeof g->trees);
  return 1;
}

gathering *gathering_of(value paths, uint32_t deciding, arena **all) {
  const uint32_t fields = (uint32_t)Wosize_val(paths);
  gathering *g = allot(all, sizeof(gathering));
  if (!g) return NULL;
  *g = (gathering){ .all = all, .paths = paths, .fields = fields, .first = deciding, .many = burrow_seed | 1, .vectors = allot(all, fields * sizeof(vector)) };
  return g->vectors ? g : NULL;
}

/* ---- one level --------------------------------------------------------------------------------------------------- */

/* So many documents at once, of which each has so many fields [left] to be found. */
enum { TURNS = 4 };
typedef struct { bytes at, end; uint32_t row, left; } turn;

/* A step reads some bytes behind the end of its document, for that is quicker than to ask whether they belong to it. They are there if they are in the same
   page of memory. */
enum { PAGE = 4096, BEHIND = 32 };
#if defined(__has_feature) /* gcc says it by a name, and clang only when it is asked */
#if __has_feature(address_sanitizer) && !defined(__SANITIZE_ADDRESS__)
#define __SANITIZE_ADDRESS__ 1
#endif
#endif
static inline int has_room_behind(bytes end) {
#if defined(__SANITIZE_ADDRESS__)
  /* a check of all that is read (test/sanitized.sh) lets nobody read what is not his: there they do have to belong to it */
  void *__asan_region_is_poisoned(void *, size_t);
  if (__asan_region_is_poisoned((void *)end, BEHIND)) return 0;
#endif
  return ((uintptr_t)end & (PAGE - 1)) <= PAGE - BEHIND;
}

/* So many bits a value has that is all in its slot. A table and no branch, for one field can have values of many types. */
static const uint8_t bits_here[256] = { [DOUBLE] = 64, [INT64] = 64, [DATE] = 64, [INT32] = 32, [BOOL] = 8 };

/* [first] are the first eight bytes from there on. */
static inline void put_slot(const wanted *w, turn *d, int type, uint32_t size, bytes at, uint64_t first) {
  slot *to = &w->found[d->row], s = { .type = (uint8_t)type, .size = size, .at = at };
  if (to->type != ABSENT) return;
  const int bits = bits_here[type], others = -bits & 63;
  const int64_t whole = (int64_t)(first << others) >> others;
  s.whole = bits ? whole : s.whole;
  *to = s;
  if (--d->left == 0) d->end = d->at;
}

/* Who it is, if not the first one that it can be. */
static __attribute__((noinline)) void put_to_other(const wanted *all, uint32_t n, turn *d, uint64_t start, bytes name, uint32_t name_size, uint32_t size,
                                                   bytes at) {
  while (n && !is_name(&all[n], start, name, name_size)) n = all[n].next;
  if (n) put_slot(&all[n], d, name[-1], size, at, load64(at));
}

static __attribute__((noinline)) uint32_t size_of_long_name(bytes name, bytes end) { return (uint32_t)(zero(name + 16, end) - name); }

static inline uint32_t size_of_name(bytes name, bytes end, uint64_t zeros_in_start) {
  if (zeros_in_start) return (uint32_t)__builtin_ctzll(zeros_in_start) >> 3;
  const uint64_t z = zeros(load64(name + 8));
  return z ? 8 + ((uint32_t)__builtin_ctzll(z) >> 3) : size_of_long_name(name, end);
}

static void only_ocaml_knows(const level *l, uint32_t row) {
  *l->plain = 0;
  for (uint32_t n = 1; n <= l->count; n++) if (l->wanted[n].found[row].type == ABSENT) l->wanted[n].found[row].type = ODD;
}

/* Over one field, with all care. 0 if the document is broken. */
static __attribute__((noinline)) int step_with_care(const level *l, turn *d, uint64_t many) {
  rest r = { d->at, d->end };
  field f;
  uint8_t eight[8] = { 0 }, first[8] = { 0 };
  if (next(&r, &f) != FOUND) return 0;
  d->at = r.at;
  memcpy(eight, f.name, f.name_size < 8 ? f.name_size : 8);
  const uint64_t start = load64(eight);
  uint32_t n = *place_of(l, start, many);
  while (n && !is_name(&l->wanted[n], start, f.name, f.name_size)) n = l->wanted[n].next;
  if (!n) return 1;
  if (is_here(f.value.type)) memcpy(first, f.value.at, f.value.size);
  put_slot(&l->wanted[n], d, f.value.type, f.value.size, f.value.at, load64(first));
  return 1;
}

/* the whole document, or the rest of it */
static __attribute__((noinline)) void go_with_care(const level *l, turn *d, uint64_t many) {
  while (d->at < d->end) if (!step_with_care(l, d, many)) { only_ocaml_knows(l, d->row); return; }
  if (d->left > 0 && *d->end != 0) only_ocaml_knows(l, d->row);
}

/* The next document that takes more than one step; 0 if there is none. */
static inline int begin(const level *l, turn *d, uint32_t *next, uint32_t n, uint64_t many) {
  while (*next < n) {
    const document_in *in = &l->documents[(*next)++];
    *d = (turn){ in->at, in->end, in->row, l->count };
    if (__builtin_expect(has_room_behind(in->end), 1)) return 1;
    go_with_care(l, d, many);
  }
  return 0;
}

/* All that it wants from the first [n] of its documents. How many steps that took. */
static __attribute__((noinline)) uint64_t go_through(const level *l, uint32_t n, uint64_t many) {
  const wanted *all = l->wanted;
  const uint32_t *places = l->places, shift = l->shift;
  const uint8_t *how_long = lengths;
  turn turns[TURNS];
  uint32_t next = 0, open = 0;
  uint64_t steps = 0;
  while (open < TURNS && begin(l, &turns[open], &next, n, many)) open++;
  for (; open > 0; steps += open)
    for (uint32_t i = 0; i < open; i++) {
      turn *d = &turns[i];
      const bytes end = d->end;
      if (__builtin_expect(d->at < end, 1)) {
        const int type = *d->at;
        const bytes name = d->at + 1;
        const uint64_t eight = load64(name), z = zeros(eight), start = start_of(eight, z);
        const uint32_t name_size = size_of_name(name, end, z);
        const bytes at = name + name_size + 1;
        const int64_t left = end - at;
        /* as measure does it; what is said counts if there is room for that */
        const uint32_t length = how_long[type], said = -(length >> 6);
        const uint64_t size = (uint64_t)(length & (MEASURED - 1)) - 1 + (load32(at) & said);
        if (__builtin_expect(size <= (uint64_t)left && left >= (int64_t)(said & 4), 1)) {
          d->at = at + size;
          const uint32_t w = places[start * many >> shift];
          if (w == 0) continue;
          if (__builtin_expect(is_name(&all[w], start, name, name_size), 1)) put_slot(&all[w], d, type, (uint32_t)size, at, load64(at));
          else put_to_other(all, all[w].next, d, start, name, name_size, (uint32_t)size, at);
          continue;
        }
        if (step_with_care(l, d, many)) continue;
        only_ocaml_knows(l, d->row);
      } else if (d->left > 0 && *end != 0) only_ocaml_knows(l, d->row);
      if (!begin(l, d, &next, n, many)) *d = turns[--open];
    }
  return steps;
}

/* ---- the others ------------------------------------------------------------------------------------------------------- */

static void clear(const level *l, const document_in *documents, uint32_t n) {
  for (const wanted *w = l->wanted + 1; w <= l->wanted + l->count; w++) {
    for (uint32_t i = 0; i < n; i++) w->found[documents[i].row] = nothing;
    if (w->inside) clear(w->inside, documents, n);
  }
}

static void put_under(gathering *g, const tree *t, const wanted *w, uint32_t row, slot s) {
  g->plain = 0;
  for (uint32_t i = w->under; i < w->end; i++) g->slots[(size_t)t->under[i] * g->room + row] = s;
}

/* a document that is as long as it says */
static inline int is_whole_document(bytes at, uint32_t size) { return size >= 5 && load32(at) == size; }

static uint64_t gather_level(gathering *g, tree *t, level *l, uint32_t n, uint8_t names) {
  uint64_t steps = go_through(l, n, g->many);
  for (const wanted *w = l->wanted + 1; w <= l->wanted + l->count; w++) {
    uint32_t inside = 0;
    for (uint32_t i = 0; w->inside && i < n; i++) {
      const uint32_t row = l->documents[i].row;
      const slot *s = &w->found[row];
      switch (s->type) {
        case DOCUMENT:
          if (is_whole_document(s->at, s->size)) w->inside->documents[inside++] = (document_in){ s->at + 4, s->at + s->size - 1, row };
          else put_under(g, t, w, row, (slot){ .type = ODD, .at = nothing.at });
          break;
        case ARRAY: put_under(g, t, w, row, (slot){ .type = INSIDE, .names = names, .size = s->size, .at = s->at }); break;
        case POINTER: case ODD: put_under(g, t, w, row, (slot){ .type = ODD, .at = nothing.at });
      }
    }
    if (inside > 0) steps += gather_level(g, t, w->inside, inside, names + 1);
  }
  return steps;
}

/* ---- all of them ------------------------------------------------------------------------------------------------------- */

/* What a document costs, beside the steps through it: about as much as so many. A value that is taken costs one more. */
enum { TO_BEGIN = 3 };

/* Those of the rows. */
static int gather(gathering *g, int which, const item *documents, const uint64_t *rows, uint32_t n) {
  tree *t = plant(g, which);
  if (!t) return 0;
  if (t->top.count == 0) return 1;
  document_in *in = t->top.documents;
  uint32_t whole = 0;
  for_each_row(row, rows, n) {
    const raw doc = document(&documents[row]);
    if (is_whole_document(doc.at, doc.size)) { in[whole++] = (document_in){ doc.at + 4, doc.at + doc.size - 1, row }; continue; }
    g->plain = 0;
    for (uint32_t f = 0; f < g->fields; f++) g->slots[(size_t)f * g->room + row] = (slot){ .type = ODD, .at = nothing.at };
  }
  if (whole == 0) return 1;
  clear(&t->top, in, whole);
  g->costs[which] = (double)gather_level(g, t, &t->top, whole, 1) / whole + (which == DECIDING ? g->first : which == OTHERS ? g->fields - g->first : g->fields) + TO_BEGIN;
  return 1;
}

/* To go through a document twice pays if few of them count, or if it is short what decides it. What either costs is counted now and then. */
enum { NOW_AND_THEN = 64 };

int gather_rows(gathering *g, const item *documents, uint32_t rows, batch *b) {
  uint64_t all[WORDS], turn;
  b->rows = rows;
  b->size = 0;
  for (uint32_t i = 0; i < rows; i++) b->size += documents[i].document.mv_size;
  b->fields = g->vectors;
  b->documents = documents;
  b->plain = g->plain = 1;
  g->lazily = 0;
  if (rows == 0) return 1;
  turn = g->batches++ % NOW_AND_THEN;
  g->lazily = g->first > 0 && g->first < g->fields && turn != 1 && (turn == 0 || g->costs[DECIDING] + g->chosen * g->costs[OTHERS] < g->costs[ALL]);
  set_all(all, rows);
  if ((rows > g->room && !make_room_for(g, rows)) || !gather(g, g->lazily ? DECIDING : ALL, documents, all, rows)) return 0;
  b->plain = g->plain;
  return 1;
}

int gather_others(gathering *g, batch *b) {
  if (g->first > 0 && b->rows > 0) g->chosen = (double)count_bits(b->chosen, b->rows) / b->rows;
  if (g->lazily && !gather(g, OTHERS, b->documents, b->chosen, b->rows)) return 0;
  b->plain = g->plain;
  return 1;
}
