#include "gather.h"

#include "hash.h"
#include "held.h"

/* The names on the paths are a tree, and each level of it is for the documents at one place. In those of a collection the same names come in the same
   order. So of each name is known whether anybody wants it, and which one came behind it the last time. Mostly that is there again, and nothing has to
   be looked for. */

typedef struct level level;

typedef struct {
  int field;           /* of which it is the last name, or -1 */
  uint32_t under, end; /* the fields that are inside of it */
  level *inside;       /* or NULL */
  uint64_t seen;       /* the last document that had it: only the first of two fields with one name counts */
} wanted;

typedef struct {
  uint64_t start, mask, last; /* the first eight bytes with the zero behind it, which of them are the name's, and the last eight of a longer one */
  bytes name;
  uint32_t size, next;
  int wanted; /* or -1 */
} name;

struct level {
  wanted *wanted;
  name *names;       /* the first one is none: what is next to that comes first in a document */
  uint32_t *places;  /* by the hash of a name its number, or 0 */
  uint32_t count, count_room, known, room;
};

/* Of names that nobody wants so many are known, and none that is very long. There can be another one in each document. */
enum { OTHERS = 256, LONG_NAME = 256, NOBODY = 0 };

typedef struct { level top; uint32_t *under; } tree;

struct gathering {
  tree deciding, all;
  uint32_t fields, first; /* so many of them decide */
  int lazily;             /* the others come when that is done, for few documents had counted */
  uint64_t now;
  vector *vectors;
  slot *slots; /* GATHERED for each field */
};

/* ---- names ------------------------------------------------------------------------------------------------- */

static uint32_t *place_of(const level *l, bytes at, uint32_t size) {
  const uint32_t mask = 2 * l->room - 1;
  uint32_t i = (uint32_t)hash(at, size) & mask;
  for (; l->places[i]; i = (i + 1) & mask) {
    const name *n = &l->names[l->places[i]];
    if (n->size == size && memcmp(n->name, at, size) == 0) break;
  }
  return &l->places[i];
}

static int make_room(level *l) {
  const uint32_t room = l->room ? 2 * l->room : 16;
  name *names = realloc(l->names, room * sizeof(name));
  if (!names) return 0;
  l->names = names;
  uint32_t *places = calloc(2 * room, sizeof(uint32_t));
  if (!places) return 0;
  free(l->places);
  l->places = places;
  l->room = room;
  if (l->known == 0) names[l->known++] = (name){ .size = UINT32_MAX, .wanted = -1 };
  for (uint32_t i = 1; i < l->known; i++) *place_of(l, names[i].name, names[i].size) = i;
  return 1;
}

/* its number, which it can get now, or NOBODY */
static uint32_t number_of(level *l, bytes at, uint32_t size, int is_wanted) {
  const uint32_t there = *place_of(l, at, size);
  if (there || (!is_wanted && (size > LONG_NAME || l->known > l->count + OTHERS))) return there;
  if (l->known == l->room && !make_room(l)) return NOBODY;
  uint8_t *kept = malloc((size_t)size + 8);
  if (!kept) return NOBODY;
  memcpy(kept, at, size);
  memset(kept + size, 0, 8);
  l->names[l->known] = (name){ load64(kept), size < 7 ? (1ull << 8 * (size + 1)) - 1 : ~0ull, size < 8 ? 0 : load64(kept + size - 7), kept, size, 0, -1 };
  return *place_of(l, at, size) = l->known++;
}

/* whether it is at p, with a zero behind it */
static inline int is_at(const name *n, bytes p, bytes end) {
  if (end - p < 8 || ((load64(p) ^ n->start) & n->mask)) return 0;
  if (n->size < 8) return 1;
  return (size_t)(end - p) > n->size && load64(p + n->size - 7) == n->last && (n->size < 16 || memcmp(p + 8, n->name + 8, n->size - 15) == 0);
}

/* ---- the tree ------------------------------------------------------------------------------------------------ */

static wanted *want(level *l, value of) {
  if (!l->room && !make_room(l)) return NULL;
  const uint32_t n = number_of(l, (bytes)String_val(of), (uint32_t)string_size(of), 1);
  if (n == NOBODY) return NULL;
  if (l->names[n].wanted < 0) {
    if (l->count == l->count_room) {
      wanted *more = realloc(l->wanted, (2 * l->count + 4) * sizeof(wanted));
      if (!more) return NULL;
      l->wanted = more;
      l->count_room = 2 * l->count + 4;
    }
    l->names[n].wanted = (int)l->count;
    l->wanted[l->count++] = (wanted){ .field = -1 };
  }
  return &l->wanted[l->names[n].wanted];
}

static int want_path(level *l, value path, int field) {
  for (;;) {
    wanted *w = want(l, name_in(path));
    if (!w) return 0;
    path = rest_of(path);
    if (!path) { w->field = field; return 1; }
    if (!w->inside && !(w->inside = calloc(1, sizeof(level)))) return 0;
    l = w->inside;
  }
}

/* The fields of each level lie one after the other, with those that are further inside among them. */
static uint32_t number_fields(tree *t, level *l, uint32_t n) {
  for (wanted *w = l->wanted; w < l->wanted + l->count; w++) {
    w->under = n;
    if (w->inside) n = number_fields(t, w->inside, n);
    w->end = n;
    if (w->field >= 0) t->under[n++] = (uint32_t)w->field;
  }
  return n;
}

static int plant(tree *t, value paths, uint32_t fields) {
  if (!(t->under = malloc((size_t)fields * sizeof(uint32_t) + 1))) return 0;
  for (uint32_t i = 0; i < fields; i++) if (!want_path(&t->top, Field(paths, i), (int)i)) return 0;
  number_fields(t, &t->top, 0);
  return 1;
}

static void forget_level(level *l) {
  for (uint32_t i = 0; i < l->count; i++)
    if (l->wanted[i].inside) { forget_level(l->wanted[i].inside); free(l->wanted[i].inside); }
  for (uint32_t i = 1; i < l->known; i++) free((void *)l->names[i].name);
  free(l->wanted);
  free(l->names);
  free(l->places);
}

void forget_gathering(gathering *g) {
  if (!g) return;
  for (tree *t = &g->deciding; t <= &g->all; t++) { forget_level(&t->top); free(t->under); }
  free(g->vectors);
  free(g->slots);
  free(g);
}

gathering *gathering_of(value paths, uint32_t deciding) {
  const uint32_t fields = (uint32_t)Wosize_val(paths);
  gathering *g = calloc(1, sizeof(gathering));
  if (!g) return NULL;
  g->fields = fields;
  g->first = deciding;
  g->vectors = calloc(fields + 1, sizeof(vector));
  g->slots = malloc((size_t)fields * GATHERED * sizeof(slot) + 1);
  if (!g->vectors || !g->slots || !plant(&g->deciding, paths, deciding) || !plant(&g->all, paths, fields)) { forget_gathering(g); return NULL; }
  for (uint32_t i = 0; i < fields; i++) g->vectors[i] = (vector){ .form = SLOTS, .slots = g->slots + (size_t)i * GATHERED };
  return g;
}

/* ---- one document --------------------------------------------------------------------------------------------- */

/* Its slots are [row], and those of the next field are so many further on. */
static inline void put_slot(slot *row, uint32_t field, slot s) { row[(size_t)field * GATHERED] = s; }
static inline void put_under(const tree *t, const wanted *w, slot *row, slot s) { for (uint32_t i = w->under; i < w->end; i++) put_slot(row, t->under[i], s); }

static void in_document(const tree *t, level *l, raw doc, slot *row, uint8_t names, uint64_t now);

/* [names] lead to this value, which is not the end of the path */
static __attribute__((noinline)) void inside_of(const tree *t, const wanted *w, raw v, slot *row, uint8_t names, uint64_t now) {
  if (v.type == DOCUMENT) in_document(t, w->inside, v, row, names, now);
  else if (v.type == ARRAY) put_under(t, w, row, (slot){ .type = INSIDE, .names = names, .size = v.size, .at = v.at });
  else put_under(t, w, row, (slot){ .type = v.type == POINTER ? ODD : ABSENT, .at = v.at });
}

static void in_document(const tree *t, level *l, raw doc, slot *row, uint8_t names, uint64_t now) {
  rest r = inside(doc);
  uint32_t left = l->count, last = 0;
  uint8_t others = ABSENT;
  while (left > 0) {
    if (r.at >= r.end) { if (r.at > r.end) others = ODD; break; }
    const uint8_t type = *r.at++;
    uint32_t n = l->names[last].next, size;
    if (is_at(&l->names[n], r.at, r.end)) r.at += l->names[n].size + 1;
    else {
      const bytes e = zero(r.at, r.end);
      if (e >= r.end) { others = ODD; break; }
      n = number_of(l, r.at, (uint32_t)(e - r.at), 0);
      if (n != NOBODY) l->names[last].next = n;
      r.at = e + 1;
    }
    if (!measure(type, r.at, r.end, &size)) { others = ODD; break; }
    const raw v = { r.at, size, type };
    r.at += size;
    if (n == NOBODY) continue;
    last = n;
    if (l->names[n].wanted < 0) continue;
    wanted *w = &l->wanted[l->names[n].wanted];
    if (w->seen == now) continue;
    w->seen = now;
    left--;
    if (w->field >= 0) put_slot(row, (uint32_t)w->field, as_slot(v));
    if (w->inside) inside_of(t, w, v, row, names + 1, now);
  }
  if (left == 0) return;
  for (wanted *w = l->wanted; w < l->wanted + l->count; w++)
    if (w->seen != now) {
      const slot s = { .type = others, .at = doc.at };
      if (w->field >= 0) put_slot(row, (uint32_t)w->field, s);
      put_under(t, w, row, s);
    }
}

/* ---- all of them ------------------------------------------------------------------------------------------------- */

/* the next document is on its way while this one is read */
enum { AHEAD = 2 };

void gather_rows(gathering *g, const item *documents, uint32_t rows, batch *b) {
  tree *t = g->lazily ? &g->deciding : &g->all;
  size_t size = 0;
  for (uint32_t i = 0; i < rows; i++) {
    if (i + AHEAD < rows) __builtin_prefetch(documents[i + AHEAD].document.mv_data);
    in_document(t, &t->top, document(&documents[i]), g->slots + i, 0, ++g->now);
    size += documents[i].document.mv_size;
  }
  b->rows = rows;
  b->size = size;
  b->fields = g->vectors;
  b->documents = documents;
}

/* To go through a document twice pays if few of them count. */
void gather_others(gathering *g, batch *b) {
  uint32_t chosen = 0;
  for_each_row(row, b->chosen, b->rows) {
    if (g->lazily) in_document(&g->all, &g->all.top, document(&b->documents[row]), g->slots + row, 0, ++g->now);
    chosen++;
  }
  g->lazily = g->first < g->fields && chosen < b->rows / 4;
}
