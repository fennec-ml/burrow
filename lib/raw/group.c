#include "group.h"

#include <caml/fail.h>
#include <errno.h>

#include "heap.h"
#include "key.h"
#include "order.h"
#include "queue.h"
#include "told.h"

/* A group is a record, and behind its states are the bytes of its keys if they are few. So there is one place in memory to go to for each row, and it is
   on its way while others are looked for. The records lie in chunks, in the order in which they were made, and a table says where that with a hash is: so
   many eight bytes from the beginning of a chunk. */

typedef struct { uint32_t hash, place; } entry_of;
typedef struct { uint8_t *at; size_t used, room; } chunk;
typedef struct { fold_state *of; uint32_t fold, document; } waits; /* for what this fold makes of a document, one of those that OCaml has got */

enum { IN_CHUNK = 17 /* bits of a place */, LARGEST_CHUNK = 1 << 20, MOST_CHUNKS = 1 << (32 - IN_CHUNK), FEW_BYTES = 256 /* of a key that lies in its record */ };
enum { FEW_PLACES = 64 /* of the first table */, FIRST_CHUNK = 1 << 10, BEFORE_RECORDS = 8 /* in each chunk, for a place of 0 is none */ };

/* What an EACH_ONCE knows of its values: pairs of a group and a value are grouped themselves, and with the first row of such a pair comes one that its
   group has not had. */
typedef struct {
  groups *pairs;
  keys keys;
  uint32_t from, at_once; /* of a batch it takes so many rows together, and all before this one are done */
  int is_paired;          /* of the next ones it is known which of them are new */
  uint64_t begun[WORDS];
  slot *documents;        /* those of all rows, if they are the values */
} set;

struct groups {
  const int *by;
  const fold *folds;
  uint32_t n_by, n_folds;
  size_t states, size; /* where the states are in a record, and where they end */
  entry_of *all, *before; /* the first [left] of the table before are still to be moved */
  uint32_t room, room_before, left, count;
  chunk *chunks;
  uint32_t n_chunks;
  arena **kept; /* has the first table and the first chunk, too */
  buffer compared;
  uint32_t rows;     /* there is room for the groups of so many, */
  record **of, *one; /* the group of each row, or that of all */
  int is_found;      /* the groups are, and then this fold is the next one, from this row on */
  uint32_t fold, row;
  size_t looked_at;  /* so many bytes, or copied, since this call has begun: for all of its folds together */
  unwritten unwritten, *asking; /* values to be compared; and of these or those of a set it has asked last */
  set *sets;         /* one for each fold, if one of them needs it, or NULL */
  uint64_t *begun;   /* somebody wants a bit here for each row with which a group begins, or NULL */
  int others;        /* have some of the groups, */
  buffer firsts;     /* and then this is where the first row of each of them was */
  int is_waiting;    /* one of them at least, for its first value: none of those before the place up to which it was [asked] */
  stand asked;
  buffer waiting;    /* the waits that OCaml has not ended yet, of all parts in the first one */
};

static inline record *record_at(const groups *g, uint32_t place) {
  return (record *)(g->chunks[place >> IN_CHUNK].at + 8 * (size_t)(place & ((1u << IN_CHUNK) - 1)));
}

static const int both[] = { 0, 1 };

static int make_set(groups *g, uint32_t fold) {
  if (!g->sets) {
    if (!(g->sets = allot(g->kept, g->n_folds * sizeof(set)))) return 0;
    memset(g->sets, 0, g->n_folds * sizeof(set));
  }
  set *s = &g->sets[fold];
  s->keys = (keys){ .by = both, .n_by = 2, .all = g->kept };
  s->at_once = ROWS;
  if (!(s->pairs = groups_of(both, 2, NULL, 0, 0, g->kept))) return 0;
  s->pairs->begun = s->begun;
  return 1;
}

groups *groups_of(const int *by, uint32_t n_by, const fold *folds, uint32_t n_folds, int others, arena **kept) {
  groups *g = allot(kept, sizeof(groups));
  const size_t states = sizeof(record) + n_by * sizeof(slot);
  if (!g) return NULL;
  *g = (groups){ .by = by, .n_by = n_by, .folds = folds, .n_folds = n_folds, .others = others, .kept = kept, .states = states, .size = states + n_folds * sizeof(fold_state) };
  for (uint32_t i = 0; i < n_folds; i++) if (folds[i].kind == EACH_ONCE && !make_set(g, i)) return NULL;
  return g;
}

static void forget_table(entry_of *table, uint32_t room) { if (room > FEW_PLACES) free(table); }

void forget_groups(groups *g) {
  if (!g) return;
  for (uint32_t i = 1; i < g->n_chunks; i++) free(g->chunks[i].at);
  forget_table(g->all, g->room);
  forget_table(g->before, g->room_before);
  free(g->compared.at);
  free(g->firsts.at);
  free(g->waiting.at);
  forget_unwritten(&g->unwritten);
  for (uint32_t i = 0; g->sets && i < g->n_folds; i++) {
    forget_groups(g->sets[i].pairs);
    forget_made_keys(&g->sets[i].keys);
  }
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
  forget_table(g->before, g->room_before);
  g->before = NULL;
}

/* For so many more, which makes it no more than half full. All of a large one at once would take milliseconds, for which other domains may have to
   wait: it is followed by one of at least twice the size, into which each batch moves some. */
static int make_room(groups *g, uint32_t more) {
  move_some(g, 8 * more);
  if (2 * ((uint64_t)g->count + more) <= g->room) return 1;
  uint32_t room = g->room ? 2 * g->room : FEW_PLACES;
  while (room < 2 * ((uint64_t)g->count + more)) if (!(room *= 2)) return 0;
  move_some(g, UINT32_MAX);
  const size_t size = room * sizeof(entry_of);
  entry_of *all = room > FEW_PLACES ? calloc(1, size) : allot(g->kept, size);
  if (!all) return 0;
  if (room == FEW_PLACES) memset(all, 0, size);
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
      chunk *more = allot(g->kept, (g->n_chunks ? 2 * g->n_chunks : 1) * sizeof(chunk));
      if (!more) return NULL;
      if (g->n_chunks) memcpy(more, g->chunks, g->n_chunks * sizeof(chunk));
      g->chunks = more;
    }
    size_t room = g->n_chunks > 2 ? LARGEST_CHUNK : (size_t)FIRST_CHUNK << 4 * g->n_chunks;
    while (room < size + BEFORE_RECORDS) room *= 2;
    c = &g->chunks[g->n_chunks];
    *c = (chunk){ g->n_chunks > 0 ? malloc(room) : allot(g->kept, room), BEFORE_RECORDS, room };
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
  else if (!(to = allot(g->kept, size))) return 0;
  memcpy(to, s->at - before, size);
  s->at = to + before;
  if (before && passing) {
    slot of;
    memcpy(&of, to, before);
    if (!is_here(of.type) && !(of.at = keep(g->kept, of.at, of.size))) return 0;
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
  if (g->begun) set_bit(g->begun, row);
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
  record **of = allot(g->kept, room_for(rows) * sizeof(record *));
  if (!of) return 0;
  g->of = of;
  g->rows = room_for(rows);
  return 1;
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
      if (!(t->decimals = allot(g->kept, sizeof(decimals)))) return 0;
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

static void add_moments(const groups *g, const vector *v, const uint64_t *rows, uint32_t n, size_t at) {
  slot made[64];
  for (uint32_t w = 0; w < words(n); w++) {
    if (!rows[w]) continue;
    const slot *s = word_of(v, w, rows[w], made);
    for_each_bit(i, rows[w]) add_any_moment((moments *)((uint8_t *)(g->one ? g->one : g->of[64 * w + i]) + at), &s[i]);
  }
}

/* Of a value that passes by only a copy can be kept, and the next one takes its place. */
static int keep_value(groups *g, fold_state *s, slot v, int passing) {
  if (passing && !is_here(v.type) && v.size > 0) {
    if (v.size > s->room) {
      const uint32_t room = v.size < 16 ? 16 : v.size < UINT32_MAX / 2 ? 2 * v.size : v.size;
      if (!(s->own = allot(g->kept, room))) return 0;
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
  uint64_t left[WORDS];
  for (uint32_t w = 0; w < words(b->rows); w++) {
    left[w] = 64 * w + 64 <= g->row ? 0 : rows[w];
    if (is_end && v && v->form == SLOTS && left[w]) left[w] &= ~of_types(NOTHINGS, v->slots + 64 * w, rows_in(w, b->rows));
  }
  left[g->row / 64] &= ~0ull << g->row % 64;
  for_each_row(row, left, b->rows) {
    if (g->looked_at > BYTES) { g->row = row; return PAUSE; }
    fold_state *s = (fold_state *)(one ? one : (uint8_t *)g->of[row] + at);
    if (f->kind == FIRST && s->value.type != ABSENT) continue;
    slot x = v ? slot_at(v, row) : whole_document(b, row);
    if (x.type == ABSENT) x.type = NOTHING;
    if (x.type == ODD) {
      /* it is the document, and that can stay where the values computed of it do not */
      g->is_waiting = 1;
      if (b->passing) g->looked_at += x.size;
      if (!keep_value(g, s, x, b->passing)) return NO_MEMORY;
      continue;
    }
    if (is_end) {
      int c = 0;
      if (x.type == NOTHING || x.type == UNDEFINED) continue;
      if (s->value.type != ABSENT) {
        if (are_numbers(&x, &s->value)) c = compare_numbers(&x, &s->value);
        else {
          g->looked_at += (size_t)x.size + s->value.size;
          if (!compare_others(&x, &s->value, letters, &g->compared, &c)) {
            g->asking = &g->unwritten;
            if (!g->unwritten.answered) { g->row = row; return ask(&g->unwritten, &x) && ask(&g->unwritten, &s->value) ? ASKS : NO_MEMORY; }
            c = compare_answers(g);
          }
          if (g->unwritten.answered) forget_answers(&g->unwritten);
        }
        if (f->kind == LEAST ? c >= 0 : c <= 0) continue;
      }
    }
    if (passing) g->looked_at += x.size;
    if (!keep_value(g, s, x, passing)) return NO_MEMORY;
  }
  g->row = 0;
  return DONE;
}

/* MongoDB has room for so many bytes in one such array. */
enum { MOST_ELEMENTS = 100 << 20 };

/* One more for the group of each of these rows, from g->row on. */
static enum outcome add_elements(groups *g, const batch *b, const vector *v, const uint64_t *rows, size_t at) {
  const int passing = v ? goes_by(b, v) : b->passing;
  for_each_row(row, rows, b->rows) {
    const slot x = v ? slot_at(v, row) : whole_document(b, row);
    if (x.type == ABSENT || row < g->row) continue;
    if (g->looked_at > BYTES) { g->row = row; return PAUSE; }
    elements *e = (elements *)((uint8_t *)(g->one ? g->one : g->of[row]) + at);
    if (!add_element(e, &x, passing, g->kept)) return NO_MEMORY;
    if (e->size > MOST_ELEMENTS) return TOO_LARGE;
    if (passing) g->looked_at += x.size;
  }
  g->row = 0;
  return DONE;
}

/* What a row is ranked by, in [compared]. BEYOND_LAST if it is not among those that are wanted, whatever is still to come of it; and NOT_ENCODED if only OCaml can
   say what one of the values is ranked by, which is asked for then. */
static int write_rank(groups *g, const batch *b, const fold *f, uint32_t row, const ranking *r, value letters, int *rc) {
  buffer *text = &g->compared;
  int are_asked = 0;
  text->size = 0;
  for (uint32_t k = 0; k < f->rank.n_parts; k++) {
    const rank_part *part = &f->rank.parts[k];
    const size_t start = text->size;
    const slot x = part->field == WHOLE ? whole_document(b, row) : slot_at(&b->fields[part->field], row);
    uint8_t room[8];
    if (!encode(text, as_raw(&x, room), letters)) {
      text->size = start;
      const wanted_key *w = answer_to(&g->unwritten, &x, f->kind == FIRST_ONES || f->kind == LAST_ONES);
      if (!w) { are_asked = 1; continue; }
      if (!put(text, g->unwritten.answers.at + w->at, w->size)) { *rc = ENOMEM; return NOT_ENCODED; }
    }
    if (part->is_down) turn_around(text, start);
    if (!are_asked && is_full(r, &f->rank) && is_hopeless(r, text->at, (uint32_t)text->size)) return BEYOND_LAST;
  }
  return are_asked ? NOT_ENCODED : ENCODED;
}

/* The rows from g->row on. */
static enum outcome add_to_rankings(groups *g, const batch *b, const uint64_t *rows, const fold *f, size_t at, value letters) {
  const vector *v = f->field == WHOLE ? NULL : &b->fields[f->field];
  const int passing = v ? goes_by(b, v) : b->passing, is_by_value = f->kind == LEAST_ONES || f->kind == GREATEST_ONES;
  for_each_row(row, rows, b->rows) {
    if (row < g->row) continue;
    if (g->looked_at > BYTES) { g->row = row; return PAUSE; }
    ranking *r = &((fold_state *)((uint8_t *)(g->one ? g->one : g->of[row]) + at))->ranking;
    if (f->kind == FIRST_ONES && f->rank.n_parts == 0 && is_full(r, &f->rank)) continue;
    const slot x = v ? slot_at(v, row) : whole_document(b, row);
    if (is_by_value && NOTHINGS & ONE_TYPE(x.type)) continue;
    int rc = 0, is_in;
    const int written = write_rank(g, b, f, row, r, letters, &rc);
    if (rc) return NO_MEMORY;
    if (written == NOT_ENCODED) { g->asking = &g->unwritten; g->row = row; return ASKS; }
    if (g->unwritten.answered) forget_answers(&g->unwritten);
    g->looked_at += g->compared.size;
    if (written == BEYOND_LAST) continue;
    if (g->compared.size > UINT32_MAX) return NO_MEMORY;
    if (!add_ranked(r, &f->rank, ranking_of(f->kind), g->compared.at, (uint32_t)g->compared.size, &x, passing, g->kept, &is_in)) return NO_MEMORY;
    if (is_in && passing) g->looked_at += x.size;
  }
  g->row = 0;
  return DONE;
}

static int add_numbers(groups *g, const vector *v, const uint64_t *rows, uint32_t n, size_t at) {
  slot made[64];
  for (uint32_t w = 0; w < words(n); w++) {
    if (!rows[w]) continue;
    const slot *s = word_of(v, w, rows[w], made);
    for_each_bit(i, rows[w] & of_types(NUMBERS | ONE_TYPE(DECIMAL), s, rows_in(w, n))) {
      numbers *l = &((fold_state *)((uint8_t *)(g->one ? g->one : g->of[64 * w + i]) + at))->numbers;
      if (!add_number_to(l, double_in_slot(&s[i]), g->kept)) return 0;
    }
  }
  return 1;
}

/* The values of the rows, which are documents if they are of no field. NULL without memory. */
static const vector *values_for(groups *g, set *s, const batch *b, const fold *f, const uint64_t *rows, vector *room) {
  if (f->field != WHOLE) return &b->fields[f->field];
  if (!s->documents && !(s->documents = allot(g->kept, ROWS * sizeof(slot)))) return NULL;
  for_each_row(row, rows, b->rows) s->documents[row] = whole_document(b, row);
  *room = (vector){ .form = SLOTS, .slots = s->documents };
  return room;
}

/* Finds out which of these rows have a value that their group has not had. */
static enum outcome find_new(groups *g, set *s, const batch *b, const vector *v, const uint64_t *rows, value letters) {
  int64_t numbers[ROWS];
  slot one;
  vector of[] = { { .form = LONGS, .type = INT64, .longs = numbers }, *v };
  const batch pairs = { .rows = b->rows, .passing = b->passing, .fields = of };
  if (g->one) {
    one = (slot){ .type = INT64, .size = 8, .whole = (int64_t)(uintptr_t)g->one };
    of[0] = (vector){ .form = SAME, .slots = &one };
  } else for_each_row(row, rows, b->rows) numbers[row] = (int64_t)(uintptr_t)g->of[row];
  const enum outcome o = make_keys(&s->keys, &pairs, rows, letters);
  return o == DONE ? group_rows(s->pairs, &pairs, &s->keys, rows, 1, 0) : o;
}

static enum outcome add_to_sets(groups *g, const batch *b, const uint64_t *rows, const fold *f, size_t at, value letters) {
  set *s = &g->sets[g->fold];
  vector room;
  const vector *v = values_for(g, s, b, f, rows, &room);
  if (!v) return NO_MEMORY;
  while (s->from < b->rows) {
    const uint32_t left = b->rows - s->from, some = s->at_once < left ? s->at_once : left;
    if (!s->is_paired) {
      uint64_t next[WORDS];
      slot made[64];
      some_rows(s->from, some, b->rows, rows, next);
      for (uint32_t w = 0; w < words(b->rows); w++) if (next[w]) next[w] &= ~of_types(ONE_TYPE(ABSENT), word_of(v, w, next[w], made), rows_in(w, b->rows));
      memset(s->begun, 0, sizeof s->begun);
      const enum outcome o = count_bits(next, b->rows) > 0 ? find_new(g, s, b, v, next, letters) : DONE;
      if (o == TOO_LARGE && some > 1) { s->at_once = some / 2; continue; }
      if (o == ASKS) g->asking = &s->keys.unwritten;
      if (o != DONE) return o;
      s->is_paired = 1;
    }
    const enum outcome o = add_elements(g, b, f->field == WHOLE ? NULL : v, s->begun, at);
    if (o != DONE) return o;
    s->is_paired = 0;
    s->from += some;
  }
  if (s->at_once < ROWS) s->at_once *= 2;
  s->from = 0;
  return DONE;
}

static enum outcome fold_rows(groups *g, const batch *b, const fold *f, const uint64_t *rows, size_t at, value letters) {
  const vector *v = f->field == WHOLE ? NULL : &b->fields[f->field];
  switch (f->kind) {
    case TOTAL: return (g->one ? add_to_one(g, v, rows, b->rows, g->one, at) : add_up(g, v, rows, b->rows, g->of, at)) ? DONE : NO_MEMORY;
    case MOMENTS: add_moments(g, v, rows, b->rows, at); return DONE;
    case EACH: return add_elements(g, b, v, rows, at);
    case EACH_ONCE: return add_to_sets(g, b, rows, f, at, letters);
    case FIRST_ONES: case LAST_ONES: case LEAST_ONES: case GREATEST_ONES: return add_to_rankings(g, b, rows, f, at, letters);
    case ALL_NUMBERS: return add_numbers(g, v, rows, b->rows, at) ? DONE : NO_MEMORY;
    default: return take(g, b, rows, f, at, letters);
  }
}

enum outcome group_rows(groups *g, const batch *b, const keys *made, const uint64_t *rows, int64_t times, value letters) {
  g->looked_at = 0;
  if (!g->is_found) {
    const uint32_t n = count_bits(rows, b->rows);
    if (!find_groups(g, b, made, rows, n)) return NO_MEMORY;
    if (g->one) g->one->documents += times * n;
    else for_each_row(row, rows, b->rows) g->of[row]->documents += times;
    g->is_found = 1;
    g->fold = 0;
  }
  for (; g->fold < g->n_folds; g->fold++) {
    const enum outcome o = fold_rows(g, b, &g->folds[g->fold], rows, g->states + g->fold * sizeof(fold_state), letters);
    if (o != DONE) return o;
  }
  g->is_found = 0;
  return DONE;
}

/* ---- when all rows are there ------------------------------------------------------------------------------------------------ */

unwritten *unwritten_in(groups *g) { return g->asking; }

slot value_of_key(const record *r, uint32_t k) {
  const slot *key = &r->keys[k];
  slot s;
  if (key->type == WRITTEN) memcpy(&s, key->at - sizeof(slot), sizeof(slot));
  else if (is_short(key->type) && key->names == DECIMAL) s = (slot){ .type = DECIMAL, .size = ITS_BYTES, .at = (bytes)r + key->size };
  else s = shown(key);
  return s;
}

uint32_t so_many_groups(const groups *g) { return g->count; }

/* Only one of several knows. */
static uint64_t first_row(const stand *s) { return ((const uint64_t *)s->of->firsts.at)[s->passed]; }
static int is_earlier(const void *a, const void *b) { return first_row(a) < first_row(b); }

static const record *next_group(sequence *of) {
  tour *t = (tour *)of;
  if (t->left == 0) return NULL;
  stand s = t->all[0];
  const chunk *c = &s.of->chunks[s.chunk];
  if (s.at == c->used) { c = &s.of->chunks[++s.chunk]; s.at = 0; }
  if (s.at == 0) s.at = BEFORE_RECORDS;
  const record *r = (const record *)(c->at + s.at);
  s.at += r->size;
  s.passed++;
  if (s.passed == s.of->count) s = t->all[--t->left];
  if (t->left > 1) sink(t->all, t->left, sizeof s, &s, is_earlier);
  else t->all[0] = s;
  return r;
}

int begin_tour(tour *t, groups *const *all, uint32_t n, int for_firsts, arena **to) {
  *t = (tour){ .groups = { next_group } };
  if (!(t->all = allot(to, n * sizeof(stand)))) return 0;
  for (uint32_t i = 0; i < n; i++) {
    groups *g = all[i];
    stand s = { .of = g };
    if (for_firsts) {
      s = g->asked;
      if (g->n_chunks > 0) g->asked = (stand){ g, g->count, g->n_chunks - 1, g->chunks[g->n_chunks - 1].used };
      if (!g->is_waiting) continue;
      s.of = g;
      g->is_waiting = 0;
    }
    if (g->count > s.passed) rise(t->all, t->left++, sizeof s, &s, is_earlier);
  }
  return 1;
}

/* It can be none, and there are more nevertheless: then the next call goes on. */
value list_waiting(tour *t, groups *first, const fold *folds) {
  CAMLparam0();
  CAMLlocal3(documents, fields, of_one);
  buffer *asked = &first->waiting;
  item found[GIVEN];
  uint32_t n = 0, steps = 0;
  size_t size = 0;
  asked->size = 0;
  for (const record *r; n < GIVEN && size < BYTES && steps < STEPS && (r = next_group(&t->groups)); steps++) {
    const size_t before = asked->size;
    fold_state *s = states_of(r, first->n_by);
    for (uint32_t f = 0; f < first->n_folds; f++) {
      if (first->folds[f].kind != FIRST || s[f].value.type != ODD) continue;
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
  told t = { written, first->kept };
  const waits *w = (const waits *)first->waiting.at, *end = w + first->waiting.size / sizeof(waits);
  for (; w < end; w++) {
    if (!next_told(&t, &w->of->value)) return 0;
    if (w->of->value.type == ABSENT) w->of->value.type = NOTHING;
  }
  return 1;
}
