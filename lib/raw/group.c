#include "group.h"

#include <caml/alloc.h>
#include <caml/memory.h>

#include "alike.h"
#include "arena.h"
#include "heap.h"
#include "held.h"
#include "key.h"
#include "total.h"

/* A group is a record: how many documents it has, its keys, the states of its folds, and behind them the bytes of its keys if they are few. So there is
   one place in memory to go to for each row, and it is on its way while others are looked for. The records lie in chunks, in the order in which they
   were made, and a table says where that with a hash is: so many eight bytes from the beginning of a chunk. */

typedef struct { int64_t documents; uint32_t size, unused; slot keys[]; } record;
typedef union { total total; struct { slot value; uint8_t *own; uint32_t room; }; } state; /* a value whose type is ABSENT is none yet */
typedef struct { uint32_t hash, place; } entry_of;
typedef struct { uint8_t *at; size_t used, room; } chunk;

enum { IN_CHUNK = 17 /* bits of a place */, LARGEST_CHUNK = 1 << 20, MOST_CHUNKS = 1 << (32 - IN_CHUNK), FEW_BYTES = 256 /* of a key that lies in its record */ };

struct groups {
  const int *by;
  const fold *folds;
  uint32_t n_by, n_folds;
  size_t states, size; /* where the states are in a record, and where they end */
  entry_of *all, *before; /* the first [left] of the table before are still to be moved */
  uint32_t room, room_before, left, count;
  chunk *chunks;
  uint32_t n_chunks;
  arena *kept;
  buffer written; /* the keys of this batch that had to be */
  buffer compared;
  uint32_t rows;    /* of so many there is room for the hashes, and behind them for the keys of one field after the other */
  uint64_t *hashes;
  slot *keys;
  uint32_t given_chunk; /* what OCaml gets next */
  size_t given;
};

/* No document has so much for its _id, and [by] can name the same large value many times, or folds can compare it. */
enum { LARGE = 1 << 24 };

static inline record *record_at(const groups *g, uint32_t place) {
  return (record *)(g->chunks[place >> IN_CHUNK].at + 8 * (size_t)(place & ((1u << IN_CHUNK) - 1)));
}
static inline state *states_of(const groups *g, record *r) { return (state *)((uint8_t *)r + g->states); }

groups *groups_of(const int *by, uint32_t n_by, const fold *folds, uint32_t n_folds) {
  groups *g = calloc(1, sizeof(groups));
  if (!g) return NULL;
  g->by = by;
  g->n_by = n_by;
  g->folds = folds;
  g->n_folds = n_folds;
  g->states = sizeof(record) + n_by * sizeof(slot);
  g->size = g->states + n_folds * sizeof(state);
  return g;
}

static int room_for_keys(groups *g, uint32_t rows) {
  if (rows <= g->rows) return 1;
  free(g->hashes);
  g->rows = 0;
  g->hashes = malloc(rows * (sizeof(uint64_t) + g->n_by * sizeof(slot)));
  if (!g->hashes) return 0;
  g->keys = (slot *)(g->hashes + rows);
  g->rows = rows;
  return 1;
}

void forget_groups(groups *g) {
  if (!g) return;
  for (uint32_t i = 0; i < g->n_chunks; i++) free(g->chunks[i].at);
  free(g->chunks);
  free(g->all);
  free(g->before);
  free(g->written.at);
  free(g->compared.at);
  free(g->hashes);
  forget(g->kept);
  free(g);
}

/* ---- the table ------------------------------------------------------------------------------------------------ */

static void move_some(groups *g, uint32_t some) {
  for (; g->left > 0 && some > 0; some--) {
    const entry_of e = g->before[--g->left];
    if (!e.place) continue;
    uint32_t i = e.hash & (g->room - 1);
    while (g->all[i].place) i = (i + 1) & (g->room - 1);
    g->all[i] = e;
  }
  if (g->left > 0 || !g->before) return;
  free(g->before);
  g->before = NULL;
}

/* For so many more, which makes it no more than half full. All of a large one at once would take milliseconds, for which other domains may have to
   wait: it is followed by one of at least twice the size, into which each batch moves some. */
static int make_room(groups *g, uint32_t more) {
  move_some(g, 8 * more);
  if (2 * ((uint64_t)g->count + more) <= g->room) return 1;
  uint32_t room = g->room ? 2 * g->room : 64;
  while (room < 2 * ((uint64_t)g->count + more)) if (!(room *= 2)) return 0;
  move_some(g, UINT32_MAX);
  entry_of *all = calloc(room, sizeof(entry_of));
  if (!all) return 0;
  g->before = g->all;
  g->left = g->room_before = g->room;
  g->all = all;
  g->room = room;
  return 1;
}

static record *new_record(groups *g, size_t bytes, uint32_t *place) {
  const size_t size = (g->size + bytes + 7) & ~(size_t)7;
  chunk *c = g->n_chunks ? &g->chunks[g->n_chunks - 1] : NULL;
  /* one that is larger than others has no places behind them */
  if (!c || c->used >= LARGEST_CHUNK || c->room - c->used < size) {
    if (g->n_chunks == MOST_CHUNKS) return NULL;
    if ((g->n_chunks & (g->n_chunks - 1)) == 0) {
      chunk *more = realloc(g->chunks, (g->n_chunks ? 2 * g->n_chunks : 1) * sizeof(chunk));
      if (!more) return NULL;
      g->chunks = more;
    }
    size_t room = g->n_chunks == 0 ? 1 << 12 : g->n_chunks == 1 ? 1 << 16 : LARGEST_CHUNK;
    while (room < size + 8) room *= 2;
    c = &g->chunks[g->n_chunks];
    /* a place of 0 is none */
    *c = (chunk){ malloc(room), 8, room };
    if (!c->at) return NULL;
    g->n_chunks++;
  }
  record *r = (record *)(c->at + c->used);
  *place = (g->n_chunks - 1) << IN_CHUNK | (uint32_t)(c->used / 8);
  c->used += size;
  memset(r, 0, g->size);
  r->size = (uint32_t)size;
  return r;
}

/* ---- keys ------------------------------------------------------------------------------------------------------- */

/* A written key has the value before it that it was made of. Until all of a batch are written they can move: so it says where it begins in there. */
static int write_key(groups *g, slot *s, slot was, value letters) {
  if (was.type == DECIMAL) return 0; /* a double can be as much, and its key is not written */
  uint8_t room[8];
  const size_t at = g->written.size;
  if (!put(&g->written, &was, sizeof(slot)) || !encode(&g->written, as_raw(&was, room), letters)) return 0;
  s->type = WRITTEN;
  s->size = (uint32_t)(g->written.size - at - sizeof(slot));
  s->whole = (int64_t)(at + sizeof(slot));
  return 1;
}

static inline bytes written_at(const groups *g, const slot *s) { return g->written.at + s->whole; }

/* of one field alone, null and nothing are the same */
static inline int key_of(groups *g, slot *s, uint64_t *h, value letters) {
  const slot was = *s;
  if (!as_key(s, letters)) {
    if (!write_key(g, s, was, letters)) return 0;
    *h = hash(written_at(g, s), s->size);
    return 1;
  }
  if (s->type == ABSENT && g->n_by == 1) s->type = NOTHING;
  *h = hash_of(s);
  return 1;
}

/* the keys of these rows, and one hash for all that a row has */
static enum outcome keys_of(groups *g, const batch *b, const uint64_t *rows, value letters) {
  size_t all = 0;
  g->written.size = 0;
  for (uint32_t k = 0; k < g->n_by; k++) {
    const vector *v = &b->fields[g->by[k]];
    const int again = v->form == SAME || v->form == CODES; /* the same slots, of which each is made a key once */
    slot *to = g->keys + (size_t)k * g->rows, made[256];
    uint64_t made_hash[256], is_made[4] = { 0 };
    for_each_row(row, rows, b->rows) {
      uint64_t h;
      if (again) {
        const uint8_t code = v->form == CODES ? v->codes[row] : 0;
        if (!has_bit(is_made, code)) {
          made[code] = v->slots[code];
          if (!key_of(g, &made[code], &made_hash[code], letters)) return NOT_KNOWN;
          set_bit(is_made, code);
        }
        to[row] = made[code];
        h = made_hash[code];
      } else {
        to[row] = slot_at(v, row);
        if (!key_of(g, &to[row], &h, letters)) return NOT_KNOWN;
      }
      g->hashes[row] = k == 0 ? h : mix(g->hashes[row] ^ h, 0x9e3779b97f4a7c15ull);
      if (!is_short(to[row].type) && (all += to[row].size) > 2 * LARGE) return NOT_KNOWN;
    }
  }
  if (g->written.size > 0)
    for (uint32_t k = 0; k < g->n_by; k++)
      for_each_row(row, rows, b->rows) {
        slot *s = &g->keys[(size_t)k * g->rows + row];
        if (s->type == WRITTEN) s->at = written_at(g, s);
      }
  return DONE;
}

/* Its own bytes, or those of the document if that stays, and with a written key the value that it stands for. */
static int keep_key(groups *g, slot *s, uint8_t **behind, int passing) {
  if (is_short(s->type)) return 1;
  const size_t before = s->type == WRITTEN ? sizeof(slot) : 0, size = before + s->size;
  if (before && passing) {
    slot was;
    memcpy(&was, s->at - before, before);
    if (!is_here(was.type) && !(was.at = keep(&g->kept, was.at, was.size))) return 0;
    memcpy((void *)(s->at - before), &was, before);
  }
  uint8_t *to = *behind;
  if (size <= FEW_BYTES) *behind += (size + 7) & ~(size_t)7;
  else if (!before && !passing) return 1;
  else if (!(to = allot(&g->kept, size))) return 0;
  s->at = (bytes)memcpy(to, s->at - before, size) + before;
  return 1;
}

static record *make_group(groups *g, const slot *keys, size_t next_key, int passing, uint32_t *place) {
  size_t bytes = 0;
  for (uint32_t k = 0; k < g->n_by; k++) {
    const slot *s = &keys[k * next_key];
    const size_t size = is_short(s->type) ? 0 : s->size + (s->type == WRITTEN ? sizeof(slot) : 0);
    if (size <= FEW_BYTES) bytes += (size + 7) & ~(size_t)7;
  }
  record *r = new_record(g, bytes, place);
  if (!r) return NULL;
  uint8_t *behind = (uint8_t *)r + g->size;
  for (uint32_t k = 0; k < g->n_by; k++) {
    r->keys[k] = keys[k * next_key];
    if (!keep_key(g, &r->keys[k], &behind, passing)) return NULL;
  }
  g->count++;
  return r;
}

static inline int has_keys(const groups *g, const record *r, const slot *keys, size_t next_key) {
  for (uint32_t k = 0; k < g->n_by; k++) if (!is_same_key(&r->keys[k], &keys[k * next_key])) return 0;
  return 1;
}

static inline uint32_t in_table(const groups *g, const entry_of *all, uint32_t room, uint32_t h, const slot *keys, size_t next_key) {
  uint32_t i = h & (room - 1);
  while (all[i].place && !(all[i].hash == h && has_keys(g, record_at(g, all[i].place), keys, next_key))) i = (i + 1) & (room - 1);
  return i;
}

/* The group with these keys, which can be a new one. There is room for it in the table. */
static inline record *group_with(groups *g, uint64_t hash, const slot *keys, size_t next_key, int passing) {
  const uint32_t h = (uint32_t)(hash ^ hash >> 32), i = in_table(g, g->all, g->room, h, keys, next_key);
  if (g->all[i].place) return record_at(g, g->all[i].place);
  if (g->left) {
    const uint32_t j = in_table(g, g->before, g->room_before, h, keys, next_key);
    if (g->before[j].place) return record_at(g, g->before[j].place);
  }
  uint32_t place;
  record *r = make_group(g, keys, next_key, passing, &place);
  if (r) g->all[i] = (entry_of){ h, place };
  return r;
}

/* in a table that is larger than the caches near the processor a row waits for its group, unless that has been sent for */
enum { MANY = 1 << 12 };

static inline uint32_t first_of(const uint64_t *rows, uint32_t n) { for_each_row(row, rows, n) return row; return 0; }

/* Where documents came one after the other, all of a batch are of the same day. */
static record *only_one(record **of, const uint64_t *rows, uint32_t n) {
  record *one = of[first_of(rows, n)];
  for_each_row(row, rows, n) if (of[row] != one) return NULL;
  return one;
}

/* The group of each row; or [one], if they have the same. */
static enum outcome find_groups(groups *g, const batch *b, const uint64_t *rows, value letters, record **of, record **one) {
  const uint32_t first = first_of(rows, b->rows);
  int all_same = 1;
  for (uint32_t k = 0; k < g->n_by; k++) all_same &= b->fields[g->by[k]].form == SAME;
  *one = NULL;
  if (!room_for_keys(g, b->rows) || !make_room(g, all_same ? 1 : count_bits(rows, b->rows))) return NO_MEMORY;
  if (all_same) {
    uint64_t this_one[WORDS] = { 0 };
    set_bit(this_one, first);
    const enum outcome o = keys_of(g, b, this_one, letters);
    if (o != DONE) return o;
    *one = group_with(g, g->n_by ? g->hashes[first] : 1, g->keys + first, g->rows, b->passing);
    return *one ? DONE : NO_MEMORY;
  }
  const enum outcome o = keys_of(g, b, rows, letters);
  if (o != DONE) return o;
  if (g->n_by == 1 && b->fields[g->by[0]].form == CODES) {
    const uint8_t *codes = b->fields[g->by[0]].codes;
    record *of_code[256] = { NULL };
    for_each_row(row, rows, b->rows) {
      record **r = &of_code[codes[row]];
      if (!*r && !(*r = group_with(g, g->hashes[row], g->keys + row, g->rows, b->passing))) return NO_MEMORY;
      of[row] = *r;
    }
    return DONE;
  }
  if (g->room > MANY) {
    for_each_row(row, rows, b->rows) __builtin_prefetch(&g->all[(uint32_t)(g->hashes[row] ^ g->hashes[row] >> 32) & (g->room - 1)]);
    for_each_row(row, rows, b->rows) {
      const uint32_t place = g->all[(uint32_t)(g->hashes[row] ^ g->hashes[row] >> 32) & (g->room - 1)].place;
      if (place) __builtin_prefetch(record_at(g, place));
    }
  }
  for_each_row(row, rows, b->rows)
    if (!(of[row] = group_with(g, g->hashes[row], g->keys + row, g->rows, b->passing))) return NO_MEMORY;
  *one = only_one(of, rows, b->rows);
  return DONE;
}

/* ---- folds ------------------------------------------------------------------------------------------------------------ */

#define INLINE static inline __attribute__((always_inline))

/* what a double is, and what is more, or may be */
#define REALS (ONE_TYPE(DOUBLE) | ONE_TYPE(INT32))
#define OTHERS (ONE_TYPE(INT64) | ONE_TYPE(DECIMAL) | ONE_TYPE(ODD))

/* Where there are only those that a double is, none is asked for its type. All go in their order: that counts, see total.h. */
static int add_slots(const slot *s, uint64_t rows, uint32_t n, record **of, size_t at) {
  const uint64_t types = types_of(s, n);
  if (types & OTHERS && rows & of_types(OTHERS, s, n)) {
    for_each_bit(i, rows) if (!add_slot((total *)((uint8_t *)of[i] + at), &s[i])) return 0;
    return 1;
  }
  if (types & ~REALS) rows &= of_types(REALS, s, n);
  for_each_bit(i, rows) {
    total *t = (total *)((uint8_t *)of[i] + at);
    add_double(t, real_in(&s[i]));
    t->numbers++;
    t->doubles |= s[i].type == DOUBLE;
  }
  return 1;
}

/* One loop for each form. */
INLINE int add_as(enum form form, const vector *v, const uint64_t *rows, uint32_t n, record **of, size_t at) {
  for_each_row(row, rows, n) {
    total *t = (total *)((uint8_t *)of[row] + at);
    if ((form != DOUBLES && form != LONGS) || (v->others && has_bit(v->others, row))) {
      const slot s = slot_at(v, row);
      if (!add_slot(t, &s)) return 0;
    } else if (form == DOUBLES) {
      add_double(t, v->doubles[row]);
      t->numbers++;
      if (!v->ints || !has_bit(v->ints, row)) t->doubles = 1;
    } else {
      const slot s = { .type = v->type, .whole = v->longs[row] };
      add_slot(t, &s);
    }
  }
  return 1;
}

static int add_up(const vector *v, const uint64_t *rows, uint32_t n, record **of, size_t at) {
  switch (v->form) {
    case DOUBLES: return add_as(DOUBLES, v, rows, n, of, at);
    case LONGS: return add_as(LONGS, v, rows, n, of, at);
    case SLOTS:
      for (uint32_t w = 0; w < words(n); w++) if (!add_slots(v->slots + 64 * w, rows[w], rows_in(w, n), of + 64 * w, at)) return 0;
      return 1;
    default: return add_as(v->form, v, rows, n, of, at);
  }
}

/* All numbers of one word for the same total: they come to [x], in their order, and are counted. NULL if there is one that only OCaml can add. */
static double *numbers_of(const slot *s, uint64_t rows, uint32_t n, double *x, total *t) {
  const uint64_t types = types_of(s, n), others = types & OTHERS ? rows & of_types(OTHERS, s, n) : 0;
  if (types & ~(REALS | OTHERS)) rows &= of_types(REALS | OTHERS, s, n);
  if (types & ONE_TYPE(DOUBLE) && !t->doubles) t->doubles = (rows & of_types(ONE_TYPE(DOUBLE), s, n)) != 0;
  t->numbers += (uint64_t)__builtin_popcountll(rows);
  if (!others) {
    for_each_bit(i, rows) *x++ = real_in(&s[i]);
    return x;
  }
  if (types & (OTHERS & ~ONE_TYPE(INT64)) && rows & of_types(OTHERS & ~ONE_TYPE(INT64), s, n)) return NULL;
  t->longs = 1;
  for_each_bit(i, rows) {
    if (s[i].type == INT64) { *x++ = low_half(s[i].whole); *x++ = high_half(s[i].whole); }
    else *x++ = real_in(&s[i]);
  }
  return x;
}

static int add_to_one(const vector *v, const uint64_t *rows, uint32_t n, total *t) {
  double numbers[AT_ONCE], *x = numbers;
  for (uint32_t w = 0; w < words(n); w++) {
    slot made[64];
    const slot *s = made;
    if (!rows[w]) continue;
    if (v->form == SLOTS) s = v->slots + 64 * w;
    else for (uint32_t i = 0; i < rows_in(w, n); i++) made[i] = slot_at(v, 64 * w + i);
    if (!(x = numbers_of(s, rows[w], rows_in(w, n), x, t))) return 0;
    /* the next ones can be 128 */
    if (x - numbers > AT_ONCE - 128) { add_doubles(t, numbers, (uint32_t)(x - numbers)); x = numbers; }
  }
  add_doubles(t, numbers, (uint32_t)(x - numbers));
  return 1;
}

#define NUMBERS (ONE_TYPE(DOUBLE) | ONE_TYPE(INT32) | ONE_TYPE(INT64))

static inline int compare_numbers(const slot *a, const slot *b) {
  if (a->type == DOUBLE) return b->type == DOUBLE ? compare_double(a->real, b->real) : -compare_long_double(b->whole, a->real);
  return b->type == DOUBLE ? compare_long_double(a->whole, b->real) : compare_long(a->whole, b->whole);
}

/* less than 0 if a comes first; the common types without a detour */
static int compare_slots(groups *g, const slot *a, const slot *b, value letters, int *c) {
  if (NUMBERS & ONE_TYPE(a->type) && NUMBERS & ONE_TYPE(b->type)) { *c = compare_numbers(a, b); return 1; }
  if ((*c = raw_rank(a->type) - raw_rank(b->type))) return 1;
  if (a->type == DATE) { *c = compare_long(a->whole, b->whole); return 1; }
  uint8_t rooms[2][8];
  const raw x = as_raw(a, rooms[0]), y = as_raw(b, rooms[1]);
  if (x.type == STRING && y.type == STRING && !letters) {
    *c = compare_text(text(x), text_size(x), text(y), text_size(y));
    return 1;
  }
  g->compared.size = 0;
  if ((size_t)x.size + y.size > 2 * LARGE || !encode(&g->compared, x, letters)) return 0;
  const size_t middle = g->compared.size;
  if (!encode(&g->compared, y, letters)) return 0;
  *c = compare_text(g->compared.at, middle, g->compared.at + middle, g->compared.size - middle);
  return 1;
}

/* Of a value that passes by only a copy can be kept, and the next one takes its place. */
static enum outcome keep_value(groups *g, state *s, slot v, int passing) {
  if (passing && !is_here(v.type) && v.size > 0) {
    if (v.size > s->room) {
      const uint32_t room = v.size < 16 ? 16 : v.size < UINT32_MAX / 2 ? 2 * v.size : v.size;
      if (!(s->own = allot(&g->kept, room))) return NO_MEMORY;
      s->room = room;
    }
    v.at = memcpy(s->own, v.at, v.size);
  }
  s->value = v;
  return DONE;
}

static inline slot whole_document(const batch *b, uint32_t row) { return as_slot(document(&b->documents[row])); }

static enum outcome take(groups *g, const batch *b, const uint64_t *rows, record **of, record *one, const fold *f, size_t at, value letters) {
  const vector *v = f->field == WHOLE ? NULL : &b->fields[f->field];
  const int is_end = f->kind == LEAST || f->kind == GREATEST;
  uint64_t values[WORDS];
  if (is_end && v && v->form == SLOTS) {
    for (uint32_t w = 0; w < words(b->rows); w++) values[w] = rows[w] ? rows[w] & ~of_types(NOTHINGS, v->slots + 64 * w, rows_in(w, b->rows)) : 0;
    rows = values;
  }
  for_each_row(row, rows, b->rows) {
    state *s = (state *)((uint8_t *)(one ? one : of[row]) + at);
    if (f->kind == FIRST && s->value.type != ABSENT) continue;
    slot x = v ? slot_at(v, row) : whole_document(b, row);
    if (x.type == ODD || x.type == INSIDE) return NOT_KNOWN;
    if (x.type == ABSENT) x.type = NOTHING;
    if (is_end) {
      int c;
      if (x.type == NOTHING || x.type == UNDEFINED) continue;
      if (s->value.type != ABSENT) {
        if (!compare_slots(g, &x, &s->value, letters, &c)) return NOT_KNOWN;
        if (f->kind == LEAST ? c >= 0 : c <= 0) continue;
      }
    }
    const enum outcome o = keep_value(g, s, x, b->passing);
    if (o != DONE) return o;
  }
  return DONE;
}

enum outcome group_rows(groups *g, const batch *b, const uint64_t *rows, int64_t times, value letters) {
  record *of[ROWS], *one;
  const uint32_t n = count_bits(rows, b->rows);
  if (n == 0) return DONE;
  enum outcome o = find_groups(g, b, rows, letters, of, &one);
  if (o != DONE) return o;
  if (one) one->documents += times * n;
  else for_each_row(row, rows, b->rows) of[row]->documents += times;
  size_t at = g->states;
  for (const fold *f = g->folds; f < g->folds + g->n_folds; f++, at += sizeof(state)) {
    if (f->kind != TOTAL) o = take(g, b, rows, of, one, f, at, letters);
    else {
      const vector *v = &b->fields[f->field];
      if (!(one ? add_to_one(v, rows, b->rows, (total *)((uint8_t *)one + at)) : add_up(v, rows, b->rows, of, at))) o = NOT_KNOWN;
    }
    if (o != DONE) return o;
  }
  return DONE;
}

enum outcome group_value(groups *g, raw v, int passing, value letters) {
  uint64_t h;
  if (!room_for_keys(g, 1) || !make_room(g, 1)) return NO_MEMORY;
  g->written.size = 0;
  g->keys[0] = as_slot(v);
  if (!key_of(g, &g->keys[0], &h, letters)) return NOT_KNOWN;
  if (g->keys[0].type == WRITTEN) g->keys[0].at = written_at(g, &g->keys[0]);
  record *r = group_with(g, h, g->keys, g->rows, passing);
  if (!r) return NO_MEMORY;
  r->documents++;
  return DONE;
}

/* ---- for OCaml ------------------------------------------------------------------------------------------------------------ */

/* Calculate.state and Calculate.group */
enum { PLACE = 3, SUM = 4, FLOATS = 3, GROUP = 3, LINK = 3 };
enum { OF_VALUE = LINK + PLACE + 1, OF_STATE = LINK + SUM + 1 + FLOATS + 1, OF_GROUP = LINK + GROUP + 1 };

static value place_of(heap *h, raw v) {
  value p = block(h, PLACE, 0);
  Field(p, 0) = Val_long((intnat)v.at);
  Field(p, 1) = Val_long(v.size);
  Field(p, 2) = Val_long(v.type);
  return p;
}

static value sum_of(heap *h, const total *t) {
  value floats = block(h, FLOATS, Double_array_tag), v = block(h, SUM, 1);
  Store_double_flat_field(floats, 0, t->sum);
  Store_double_flat_field(floats, 1, t->lost);
  Store_double_flat_field(floats, 2, t->plain);
  /* of the kinds it matters only whether there are any */
  Field(v, 0) = floats;
  Field(v, 1) = Val_long(t->numbers - t->longs - t->doubles);
  Field(v, 2) = Val_long(t->longs);
  Field(v, 3) = Val_long(t->doubles);
  return v;
}

static raw shown_key(slot *key) {
  if (key->type != WRITTEN) return shown(key);
  memcpy(key, key->at - sizeof(slot), sizeof(slot));
  return in_place(key);
}

static record *next_group(groups *g) {
  for (; g->given_chunk < g->n_chunks; g->given_chunk++, g->given = 0) {
    const chunk *c = &g->chunks[g->given_chunk];
    if (g->given == 0) g->given = 8;
    if (g->given >= c->used) continue;
    record *r = (record *)(c->at + g->given);
    g->given += r->size;
    return r;
  }
  return NULL;
}

/* One can be larger than a piece of the heap, so there is room for one part after the other. */
value next_groups(groups *g) {
  CAMLparam0();
  CAMLlocal3(list, keys, states);
  record *next[GIVEN];
  uint32_t n = 0;
  while (n < GIVEN && (next[n] = next_group(g))) n++;
  size_t left = n * (OF_GROUP + (size_t)g->n_by * OF_VALUE + (size_t)g->n_folds * OF_STATE);
  heap h = { NULL, NULL, NULL };
  list = Val_emptylist;
  for (; n > 0; left -= OF_GROUP) {
    record *r = next[--n];
    state *s = states_of(g, r);
    keys = states = Val_emptylist;
    for (uint32_t f = g->n_folds; f-- > 0; left -= OF_STATE) {
      room(&h, OF_STATE, left);
      states = block2(&h, 0, g->folds[f].kind == TOTAL ? sum_of(&h, &s[f].total) : place_of(&h, in_place(&s[f].value)), states);
    }
    for (uint32_t k = g->n_by; k-- > 0; left -= OF_VALUE) {
      room(&h, OF_VALUE, left);
      keys = block2(&h, 0, place_of(&h, shown_key(&r->keys[k])), keys);
    }
    room(&h, OF_GROUP, left);
    value one = block(&h, GROUP, 0);
    Field(one, 0) = Val_long(r->documents);
    Field(one, 1) = keys;
    Field(one, 2) = states;
    list = block2(&h, 0, one, list);
  }
  CAMLreturn(list);
}
