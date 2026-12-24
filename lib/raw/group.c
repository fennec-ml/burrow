#include "group.h"

#include <caml/fail.h>

#include "arena.h"
#include "order.h"
#include "state.h"
#include "told.h"
#include "total.h"

/* A group is a record: how many documents it has, its keys, the states of its folds, and behind them the bytes of its keys if they are few. So there is
   one place in memory to go to for each row, and it is on its way while others are looked for. The records lie in chunks, in the order in which they
   were made, and a table says where that with a hash is: so many eight bytes from the beginning of a chunk. */

typedef struct { int64_t documents; uint32_t size, unused; slot keys[]; } record;
typedef union { total total; struct { slot value; uint8_t *own; uint32_t room; }; } state; /* a value whose type is ABSENT is none yet */
typedef struct { uint32_t hash, place; } entry_of;
typedef struct { uint8_t *at; size_t used, room; } chunk;
typedef struct { uint32_t groups, chunk; size_t at; } stand; /* how far somebody is who goes from group to group */
typedef struct { state *of; uint32_t fold, document; } waits;  /* for what this fold makes of a document, one of those that OCaml has got */

enum { IN_CHUNK = 17 /* bits of a place */, LARGEST_CHUNK = 1 << 20, MOST_CHUNKS = 1 << (32 - IN_CHUNK), FEW_BYTES = 256 /* of a key that lies in its record */ };
enum { FEW_ROWS = 32 /* a small question has no more in a batch */ };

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
  buffer compared;
  uint32_t rows;     /* there is room for the groups of so many, */
  record *few[FEW_ROWS], **of, *one; /* the group of each row, or that of all */
  int is_found;      /* the groups are, and then this fold is the next one, from this row on */
  uint32_t fold, row;
  unwritten unwritten; /* values to be compared */
  int others;        /* have some of the groups, */
  buffer firsts;     /* and then this is where the first row of each of them was */
  int is_waiting;    /* one of them at least, for its first value */
  stand asked, given; /* so many are asked for those, and OCaml has got so many */
  buffer waiting;    /* the waits that OCaml has not ended yet, of all parts in the first one */
};

static inline record *record_at(const groups *g, uint32_t place) {
  return (record *)(g->chunks[place >> IN_CHUNK].at + 8 * (size_t)(place & ((1u << IN_CHUNK) - 1)));
}
static inline state *states_of(const groups *g, record *r) { return (state *)((uint8_t *)r + g->states); }

groups *groups_of(const int *by, uint32_t n_by, const fold *folds, uint32_t n_folds, int others) {
  groups *g = calloc(1, sizeof(groups));
  if (!g) return NULL;
  g->by = by;
  g->n_by = n_by;
  g->folds = folds;
  g->n_folds = n_folds;
  g->others = others;
  g->states = sizeof(record) + n_by * sizeof(slot);
  g->size = g->states + n_folds * sizeof(state);
  g->of = g->few;
  g->rows = FEW_ROWS;
  return g;
}

void forget_groups(groups *g) {
  if (!g) return;
  for (uint32_t i = 0; i < g->n_chunks; i++) free(g->chunks[i].at);
  free(g->chunks);
  free(g->all);
  free(g->before);
  free(g->compared.at);
  free(g->firsts.at);
  free(g->waiting.at);
  if (g->of != g->few) free(g->of);
  forget_unwritten(&g->unwritten);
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

/* ---- a group ------------------------------------------------------------------------------------------------------- */

/* of a decimal, whose digits say more than how much it is */
enum { ITS_BYTES = 16 };

/* so many bytes of it lie in its record */
static inline size_t in_record(const slot *s) {
  const size_t size = is_short(s->type) ? (s->names == DECIMAL ? ITS_BYTES : 0) : s->size + (s->type == WRITTEN ? sizeof(slot) : 0);
  return size <= FEW_BYTES ? (size + 7) & ~(size_t)7 : 0;
}

/* Its own bytes, or those of the document if that stays, and with a written key the value that it stands for. A short key that was a decimal, which the row still
   has in this vector, says where that is in its record. */
static int keep_key(groups *g, record *r, slot *s, const vector *of, uint32_t row, uint8_t **behind, int passing) {
  if (is_short(s->type)) {
    if (s->names != DECIMAL) return 1;
    s->size = (uint32_t)(*behind - (uint8_t *)r);
    memcpy(*behind, slot_at(of, row).at, ITS_BYTES);
    *behind += ITS_BYTES;
    return 1;
  }
  const size_t before = s->type == WRITTEN ? sizeof(slot) : 0, size = before + s->size;
  uint8_t *to = *behind;
  if (size <= FEW_BYTES) *behind += (size + 7) & ~(size_t)7;
  else if (!before && !passing) return 1;
  else if (!(to = allot(&g->kept, size))) return 0;
  memcpy(to, s->at - before, size);
  s->at = to + before;
  if (before && passing) {
    slot of;
    memcpy(&of, to, before);
    if (!is_here(of.type) && !(of.at = keep(&g->kept, of.at, of.size))) return 0;
    memcpy(to, &of, before);
  }
  return 1;
}

static record *make_group(groups *g, const batch *b, const keys *made, uint32_t row, uint32_t *place) {
  size_t bytes = 0;
  for (uint32_t k = 0; k < g->n_by; k++) bytes += in_record(key_of(made, k, row));
  record *r = new_record(g, bytes, place);
  if (!r) return NULL;
  uint8_t *behind = (uint8_t *)r + g->size;
  for (uint32_t k = 0; k < g->n_by; k++) {
    const vector *of = &b->fields[g->by[k]];
    r->keys[k] = *key_of(made, k, row);
    if (!keep_key(g, r, &r->keys[k], of, row, &behind, goes_by(b, of))) return NULL;
  }
  if (g->others) {
    const uint64_t at = b->first + (b->places ? b->places[row] : row);
    if (!put(&g->firsts, &at, sizeof at)) return NULL;
  }
  g->count++;
  return r;
}

static inline int has_keys(const record *r, const keys *made, uint32_t row) {
  for (uint32_t k = 0; k < made->n_by; k++) if (!is_same_key(&r->keys[k], key_of(made, k, row))) return 0;
  return 1;
}

static inline uint32_t in_table(const groups *g, const entry_of *all, uint32_t room, uint32_t h, const keys *made, uint32_t row) {
  uint32_t i = h & (room - 1);
  while (all[i].place && !(all[i].hash == h && has_keys(record_at(g, all[i].place), made, row))) i = (i + 1) & (room - 1);
  return i;
}

static inline uint32_t short_hash(const keys *made, uint32_t row) { return (uint32_t)(made->hashes[row] ^ made->hashes[row] >> 32); }

/* The group of a row, which can be a new one. There is room for it in the table. */
static inline record *group_with(groups *g, const batch *b, const keys *made, uint32_t row) {
  const uint32_t h = short_hash(made, row), i = in_table(g, g->all, g->room, h, made, row);
  if (g->all[i].place) return record_at(g, g->all[i].place);
  if (g->left) {
    const uint32_t j = in_table(g, g->before, g->room_before, h, made, row);
    if (g->before[j].place) return record_at(g, g->before[j].place);
  }
  uint32_t place;
  record *r = make_group(g, b, made, row, &place);
  if (r) g->all[i] = (entry_of){ h, place };
  return r;
}

/* in a table that is larger than the caches near the processor a row waits for its group, unless that has been sent for */
enum { MANY = 1 << 12 };

/* Where documents came one after the other, all of a batch are of the same day. */
static record *only_one(record **of, const uint64_t *rows, uint32_t n) {
  record *one = of[first_of(rows, n)];
  for_each_row(row, rows, n) if (of[row] != one) return NULL;
  return one;
}

static int room_for_rows(groups *g, uint32_t rows) {
  if (rows <= g->rows) return 1;
  if (g->of != g->few) free(g->of);
  g->of = malloc(rows * sizeof(record *));
  g->rows = g->of ? rows : 0;
  return g->of != NULL;
}

/* The group of each row; or that of all, if they have the same. False without memory. */
static int find_groups(groups *g, const batch *b, const keys *made, const uint64_t *rows, uint32_t n) {
  g->one = NULL;
  if (!make_room(g, made->is_one ? 1 : n)) return 0;
  if (made->is_one) return (g->one = group_with(g, b, made, first_of(rows, b->rows))) != NULL;
  if (!room_for_rows(g, b->rows)) return 0;
  record **of = g->of;
  if (g->n_by == 1 && b->fields[g->by[0]].form == CODES) {
    const uint8_t *codes = b->fields[g->by[0]].codes;
    record *of_code[256] = { NULL };
    for_each_row(row, rows, b->rows) {
      record **r = &of_code[codes[row]];
      if (!*r && !(*r = group_with(g, b, made, row))) return 0;
      of[row] = *r;
    }
    return 1;
  }
  if (g->room > MANY) {
    for_each_row(row, rows, b->rows) __builtin_prefetch(&g->all[short_hash(made, row) & (g->room - 1)]);
    for_each_row(row, rows, b->rows) {
      const uint32_t place = g->all[short_hash(made, row) & (g->room - 1)].place;
      if (place) __builtin_prefetch(record_at(g, place));
    }
  }
  for_each_row(row, rows, b->rows) if (!(of[row] = group_with(g, b, made, row))) return 0;
  g->one = only_one(of, rows, b->rows);
  return 1;
}

/* ---- folds ------------------------------------------------------------------------------------------------------------ */

/* Decimals have a sum of their own, so that those of a word can go before its other numbers. */
static int take_decimals(groups *g, const slot *s, uint64_t rows, uint32_t n, record **of, record *one, size_t at) {
  rows &= of_types(ONE_TYPE(DECIMAL), s, n);
  for_each_bit(i, rows) {
    total *t = (total *)((uint8_t *)(one ? one : of[i]) + at);
    if (!t->decimals) {
      if (!(t->decimals = allot(&g->kept, sizeof(decimals)))) return 0;
      memset(t->decimals, 0, sizeof(decimals));
    }
    t->decimals->sum = add_decimals(t->decimals->sum, decimal_at(s[i].at));
    t->decimals->numbers++;
  }
  return 1;
}

/* Where there are only those that a double is, none is asked for its type. All go in their order: that counts, see total.h. */
static int add_slots(groups *g, const slot *s, uint64_t rows, uint32_t n, record **of, size_t at) {
  const uint64_t types = types_of(s, n);
  if (types & ONE_TYPE(DECIMAL) && !take_decimals(g, s, rows, n, of, NULL, at)) return 0;
  if (types & ONE_TYPE(INT64) && rows & of_types(ONE_TYPE(INT64), s, n)) {
    for_each_bit(i, rows) add_number((total *)((uint8_t *)of[i] + at), &s[i]);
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

static int add_up(groups *g, const vector *v, const uint64_t *rows, uint32_t n, record **of, size_t at) {
  slot made[64];
  for (uint32_t w = 0; w < words(n); w++)
    if (rows[w] && !add_slots(g, word_of(v, w, rows[w], made), rows[w], rows_in(w, n), of + 64 * w, at)) return 0;
  return 1;
}

/* The numbers of one word for the same total, but for decimals: they come to [x], in their order, and are counted. */
static double *numbers_of(const slot *s, uint64_t rows, uint32_t n, uint64_t types, double *x, total *t) {
  if (types & ~NUMBERS) rows &= of_types(NUMBERS, s, n);
  if (types & ONE_TYPE(DOUBLE) && !t->doubles) t->doubles = (rows & of_types(ONE_TYPE(DOUBLE), s, n)) != 0;
  t->numbers += (uint64_t)__builtin_popcountll(rows);
  if (!(types & ONE_TYPE(INT64)) || !(rows & of_types(ONE_TYPE(INT64), s, n))) {
    for_each_bit(i, rows) *x++ = real_in(&s[i]);
    return x;
  }
  t->longs = 1;
  for_each_bit(i, rows) {
    if (s[i].type == INT64) { *x++ = low_half(s[i].whole); *x++ = high_half(s[i].whole); }
    else *x++ = real_in(&s[i]);
  }
  return x;
}

static int add_to_one(groups *g, const vector *v, const uint64_t *rows, uint32_t n, record *one, size_t at) {
  total *t = (total *)((uint8_t *)one + at);
  double numbers[AT_ONCE], *x = numbers;
  slot made[64];
  for (uint32_t w = 0; w < words(n); w++) {
    if (!rows[w]) continue;
    const slot *s = word_of(v, w, rows[w], made);
    const uint64_t types = types_of(s, rows_in(w, n));
    if (types & ONE_TYPE(DECIMAL) && !take_decimals(g, s, rows[w], rows_in(w, n), NULL, one, at)) return 0;
    x = numbers_of(s, rows[w], rows_in(w, n), types, x, t);
    /* the next ones can be 128 */
    if (x - numbers > AT_ONCE - 128) { add_doubles(t, numbers, (uint32_t)(x - numbers)); x = numbers; }
  }
  add_doubles(t, numbers, (uint32_t)(x - numbers));
  return 1;
}

/* Of a value that passes by only a copy can be kept, and the next one takes its place. */
static int keep_value(groups *g, state *s, slot v, int passing) {
  if (passing && !is_here(v.type) && v.size > 0) {
    if (v.size > s->room) {
      const uint32_t room = v.size < 16 ? 16 : v.size < UINT32_MAX / 2 ? 2 * v.size : v.size;
      if (!(s->own = allot(&g->kept, room))) return 0;
      s->room = room;
    }
    v.at = memcpy(s->own, v.at, v.size);
  }
  s->value = v;
  return 1;
}

static inline slot whole_document(const batch *b, uint32_t row) { return as_slot(document(&b->documents[row])); }

/* Less than 0 if the first of the two comes before the other. */
static int compare_answers(const groups *g) {
  const wanted_key *w = wanted_keys(&g->unwritten);
  const uint8_t *at = g->unwritten.answers.at;
  return compare_text(at + w[0].at, w[0].size, at + w[1].at, w[1].size);
}

/* The rows from g->row on. If only OCaml can compare one, or they had many bytes to look at, all goes on there the next time. */
static enum outcome take(groups *g, const batch *b, const uint64_t *rows, const fold *f, size_t at, value letters) {
  const vector *v = f->field == WHOLE ? NULL : &b->fields[f->field];
  const int is_end = f->kind == LEAST || f->kind == GREATEST, passing = v ? goes_by(b, v) : b->passing;
  uint8_t *const one = g->one ? (uint8_t *)g->one + at : NULL;
  size_t looked_at = 0;
  uint64_t left[WORDS];
  for (uint32_t w = 0; w < words(b->rows); w++) {
    left[w] = 64 * w + 64 <= g->row ? 0 : rows[w];
    if (is_end && v && v->form == SLOTS && left[w]) left[w] &= ~of_types(NOTHINGS, v->slots + 64 * w, rows_in(w, b->rows));
  }
  left[g->row / 64] &= ~0ull << g->row % 64;
  for_each_row(row, left, b->rows) {
    if (looked_at > BYTES) { g->row = row; return PAUSE; }
    state *s = (state *)(one ? one : (uint8_t *)g->of[row] + at);
    if (f->kind == FIRST && s->value.type != ABSENT) continue;
    slot x = v ? slot_at(v, row) : whole_document(b, row);
    if (x.type == ABSENT) x.type = NOTHING;
    if (x.type == ODD) {
      /* it is the document, and that can stay where the values computed of it do not */
      g->is_waiting = 1;
      if (b->passing) looked_at += x.size;
      if (!keep_value(g, s, x, b->passing)) return NO_MEMORY;
      continue;
    }
    if (is_end) {
      int c = 0;
      if (x.type == NOTHING || x.type == UNDEFINED) continue;
      if (s->value.type != ABSENT) {
        if (are_numbers(&x, &s->value)) c = compare_numbers(&x, &s->value);
        else {
          looked_at += (size_t)x.size + s->value.size;
          if (!compare_others(&x, &s->value, letters, &g->compared, &c)) {
            if (!g->unwritten.answered) { g->row = row; return ask(&g->unwritten, &x) && ask(&g->unwritten, &s->value) ? ASKS : NO_MEMORY; }
            c = compare_answers(g);
          }
          if (g->unwritten.answered) forget_answers(&g->unwritten);
        }
        if (f->kind == LEAST ? c >= 0 : c <= 0) continue;
      }
    }
    if (passing) looked_at += x.size;
    if (!keep_value(g, s, x, passing)) return NO_MEMORY;
  }
  g->row = 0;
  return DONE;
}

enum outcome group_rows(groups *g, const batch *b, const keys *made, const uint64_t *rows, int64_t times, value letters) {
  if (!g->is_found) {
    const uint32_t n = count_bits(rows, b->rows);
    if (!find_groups(g, b, made, rows, n)) return NO_MEMORY;
    if (g->one) g->one->documents += times * n;
    else for_each_row(row, rows, b->rows) g->of[row]->documents += times;
    g->is_found = 1;
    g->fold = 0;
  }
  for (; g->fold < g->n_folds; g->fold++) {
    const fold *f = &g->folds[g->fold];
    const size_t at = g->states + g->fold * sizeof(state);
    if (f->kind != TOTAL) {
      const enum outcome o = take(g, b, rows, f, at, letters);
      if (o != DONE) return o;
    } else if (g->one ? !add_to_one(g, &b->fields[f->field], rows, b->rows, g->one, at) : !add_up(g, &b->fields[f->field], rows, b->rows, g->of, at)) return NO_MEMORY;
  }
  g->is_found = 0;
  return DONE;
}

/* ---- for OCaml ------------------------------------------------------------------------------------------------------------ */

/* Calculate.state and Calculate.group */
enum { SUM = 6, FLOATS = 3, GROUP = 3 };
enum { OF_STATE = LINK + SUM + 1 + FLOATS + 1, OF_GROUP = LINK + GROUP + 1 };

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
  Field(v, 4) = Val_long(t->decimals ? t->decimals->numbers : 0);
  if (t->decimals) put_decimal(t->decimals->shown, &t->decimals->sum);
  Field(v, 5) = t->decimals ? Val_long((intnat)t->decimals->shown) : Val_long(0);
  return v;
}

static raw shown_key(record *r, slot *key) {
  if (key->type == WRITTEN) memcpy(key, key->at - sizeof(slot), sizeof(slot));
  else if (is_short(key->type) && key->names == DECIMAL) return (raw){ (bytes)r + key->size, ITS_BYTES, DECIMAL };
  else return shown(key);
  return in_place(key);
}

unwritten *unwritten_in(groups *g) { return &g->unwritten; }

static record *next_group(const groups *g, stand *s) {
  for (;; s->chunk++, s->at = 0) {
    const chunk *c = &g->chunks[s->chunk];
    if (s->at == 0) s->at = 8;
    if (s->at >= c->used) continue;
    record *r = (record *)(c->at + s->at);
    s->at += r->size;
    s->groups++;
    return r;
  }
}

/* Of all that have one left, those whose next group came before the others; or NULL. It is one that OCaml has not got, or if [that_wait] one that it was not asked
   for, where there are any that wait. */
static groups *earliest(groups *const *all, uint32_t n, int that_wait) {
  groups *found = NULL;
  uint64_t first = 0;
  for (uint32_t i = 0; i < n; i++) {
    groups *g = all[i];
    const uint32_t before = that_wait ? g->asked.groups : g->given.groups;
    if (before == g->count || (that_wait && !g->is_waiting)) continue;
    const uint64_t at = g->others ? ((const uint64_t *)g->firsts.at)[before] : 0;
    if (!found || at < first) { found = g; first = at; }
  }
  return found;
}

int are_waiting(groups *const *all, uint32_t n) { return earliest(all, n, 1) != NULL; }

/* None at all if many come one after the other that do not wait: then the next call goes on. */
value list_waiting(groups *const *all, uint32_t n_all, const fold *folds) {
  CAMLparam0();
  CAMLlocal3(documents, fields, of_one);
  buffer *asked = &all[0]->waiting;
  item found[GIVEN];
  uint32_t n = 0, steps = 0;
  size_t size = 0;
  asked->size = 0;
  for (groups *g; n < GIVEN && size < BYTES && steps < STEPS && (g = earliest(all, n_all, 1)); steps++) {
    const size_t before = asked->size;
    state *s = states_of(g, next_group(g, &g->asked));
    for (uint32_t f = 0; f < g->n_folds; f++) {
      if (g->folds[f].kind != FIRST || s[f].value.type != ODD) continue;
      const waits w = { &s[f], f, n };
      if (!put(asked, &w, sizeof w)) caml_raise_out_of_memory();
      found[n] = (item){ .document = { s[f].value.size, (void *)s[f].value.at } };
    }
    if (asked->size > before) size += found[n++].document.mv_size;
  }
  documents = raw_list(found, n);
  fields = Val_emptylist;
  heap h;
  begin(&h, 6 * (size_t)n + 3);
  const waits *w = (const waits *)asked->at + asked->size / sizeof(waits);
  while (n-- > 0) {
    of_one = Val_emptylist;
    for (; w > (const waits *)asked->at && w[-1].document == n; w--) of_one = cell(&h, Val_long(folds[w[-1].fold].field), of_one, 2 * n);
    fields = cell(&h, of_one, fields, 2 * n);
  }
  CAMLreturn(cell(&h, documents, fields, 0));
}

int take_firsts(groups *first, value written) {
  told t = { written, &first->kept };
  const waits *w = (const waits *)first->waiting.at, *end = w + first->waiting.size / sizeof(waits);
  for (; w < end; w++) {
    if (!next_told(&t, &w->of->value)) return 0;
    if (w->of->value.type == ABSENT) w->of->value.type = NOTHING;
  }
  return 1;
}

/* One can be larger than a piece of the heap, so there is room for one part after the other. */
value next_groups(groups *const *all, uint32_t n_all) {
  CAMLparam0();
  CAMLlocal3(list, keys, states);
  const groups *g = all[0]; /* in all of them a record is made alike */
  record *next[GIVEN];
  uint32_t n = 0;
  for (groups *from; n < GIVEN && (from = earliest(all, n_all, 0)); n++) next[n] = next_group(from, &from->given);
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
      keys = block2(&h, 0, place_of(&h, shown_key(r, &r->keys[k])), keys);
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
