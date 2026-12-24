#include "group.h"

#include <caml/alloc.h>
#include <caml/memory.h>

#include "alike.h"
#include "arena.h"
#include "heap.h"
#include "held.h"
#include "key.h"
#include "order.h"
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
  uint32_t rows;    /* of so many there is room for the hashes, their groups, and behind them for the keys of one field after the other */
  uint64_t *hashes;
  record **of, *one; /* the group of each row, or that of all */
  slot *keys;
  int is_found;     /* the groups are, and then this fold is the next one, from this row on */
  uint32_t fold, row;
  buffer asked, answers; /* the values that OCaml is asked for, and the keys that it has written of them */
  uint32_t answered, turn; /* so many have one, and here is the next one that is wanted */
  uint32_t given_chunk; /* what OCaml gets next */
  size_t given;
};

/* A value whose key only OCaml can write, and where that is among the answers. */
typedef struct { slot value; size_t at, size; } question;

/* The keys of some rows have at most so many bytes, for they are made in one call, and those of one row alone as many as MongoDB has room for: [by] can name the
   same large value many times. */
enum { LARGE = 1 << 22, LARGEST = 125 << 20 };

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
  g->hashes = malloc(rows * (sizeof(uint64_t) + sizeof(record *) + g->n_by * sizeof(slot)));
  if (!g->hashes) return 0;
  g->of = (record **)(g->hashes + rows);
  g->keys = (slot *)(g->of + rows);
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
  free(g->asked.at);
  free(g->answers.at);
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

/* ---- what OCaml writes ------------------------------------------------------------------------------------------- */

/* Code with a scope, a very long text under a collation, or a letter there that C has not seen yet: hardly any value is one of these. So all goes on as if there
   were none, and then once more with the keys that OCaml has written. */

static inline uint32_t n_asked(const groups *g) { return (uint32_t)(g->asked.size / sizeof(question)); }
static inline const question *questions(const groups *g) { return (const question *)g->asked.at; }
static void forget_answers(groups *g) { g->asked.size = g->answers.size = g->answered = g->turn = 0; }
static int ask(groups *g, const slot *v) { return put(&g->asked, &(question){ .value = *v }, sizeof(question)); }

/* where something was not known, or there was no memory to ask for it */
static inline enum outcome wait_for_ocaml(const groups *g) { return n_asked(g) > g->answered ? ASKS : NO_MEMORY; }

/* The answer for this value; or NULL, and it is asked for. They come in the order in which they were asked for, but for some that C knows by now. */
static const question *answer_to(groups *g, const slot *v) {
  while (g->turn < g->answered) {
    const question *q = &questions(g)[g->turn++];
    if (q->value.at == v->at && q->value.size == v->size && q->value.type == v->type) return q;
  }
  ask(g, v);
  return NULL;
}

int write_them(groups *g, value keys) {
  for (; g->answered < n_asked(g); g->answered++, keys = Field(keys, 1)) {
    question *q = (question *)g->asked.at + g->answered;
    q->at = g->answers.size;
    q->size = caml_string_length(Field(keys, 0));
    if (!put(&g->answers, String_val(Field(keys, 0)), q->size)) return 0;
  }
  return 1;
}

/* ---- keys ------------------------------------------------------------------------------------------------------- */

/* of a decimal, whose digits say more than how much it is */
enum { ITS_BYTES = 16 };

/* A written key has the value before it that it was made of. Until all of a batch are written they can move: so it says where it begins in there. */
static int write_key(groups *g, slot *s, slot was, value letters) {
  uint8_t room[8];
  const size_t at = g->written.size;
  if (!put(&g->written, &was, sizeof(slot))) return 0;
  if (!encode(&g->written, as_raw(&was, room), letters)) {
    const question *q = answer_to(g, &was);
    g->written.size = at + sizeof(slot);
    if (!q || !put(&g->written, g->answers.at + q->at, q->size)) return 0;
  }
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
  const size_t most = count_bits(rows, b->rows) > 1 ? LARGE : LARGEST;
  size_t all = 0;
  int known = 1;
  g->written.size = 0;
  g->turn = 0;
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
          known &= key_of(g, &made[code], &made_hash[code], letters);
          set_bit(is_made, code);
        }
        to[row] = made[code];
        h = made_hash[code];
      } else {
        to[row] = slot_at(v, row);
        known &= key_of(g, &to[row], &h, letters);
      }
      g->hashes[row] = k == 0 ? h : mix(g->hashes[row] ^ h, 0x9e3779b97f4a7c15ull);
      if (!is_short(to[row].type) && (all += to[row].size) > most) return TOO_LARGE;
    }
  }
  if (!known) return wait_for_ocaml(g);
  if (g->written.size > 0)
    for (uint32_t k = 0; k < g->n_by; k++)
      for_each_row(row, rows, b->rows) {
        slot *s = &g->keys[(size_t)k * g->rows + row];
        if (s->type == WRITTEN) s->at = written_at(g, s);
      }
  return DONE;
}

/* so many bytes of it lie in its record */
static inline size_t in_record(const slot *s) {
  const size_t size = is_short(s->type) ? (s->names == DECIMAL ? ITS_BYTES : 0) : s->size + (s->type == WRITTEN ? sizeof(slot) : 0);
  return size <= FEW_BYTES ? (size + 7) & ~(size_t)7 : 0;
}

/* Its own bytes, or those of the document if that stays, and with a written key the value that it stands for. A short key that [was] a decimal says where that
   is in its record. */
static int keep_key(groups *g, record *r, slot *s, const slot *was, uint8_t **behind, int passing) {
  if (is_short(s->type)) {
    if (s->names != DECIMAL) return 1;
    s->size = (uint32_t)(*behind - (uint8_t *)r);
    memcpy(*behind, was->at, ITS_BYTES);
    *behind += ITS_BYTES;
    return 1;
  }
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

static record *make_group(groups *g, const batch *b, uint32_t row, uint32_t *place) {
  size_t bytes = 0;
  for (uint32_t k = 0; k < g->n_by; k++) bytes += in_record(&g->keys[(size_t)k * g->rows + row]);
  record *r = new_record(g, bytes, place);
  if (!r) return NULL;
  uint8_t *behind = (uint8_t *)r + g->size;
  for (uint32_t k = 0; k < g->n_by; k++) {
    const slot was = slot_at(&b->fields[g->by[k]], row);
    r->keys[k] = g->keys[(size_t)k * g->rows + row];
    if (!keep_key(g, r, &r->keys[k], &was, &behind, goes_by(b, &b->fields[g->by[k]]))) return NULL;
  }
  g->count++;
  return r;
}

static inline int has_keys(const groups *g, const record *r, uint32_t row) {
  for (uint32_t k = 0; k < g->n_by; k++) if (!is_same_key(&r->keys[k], &g->keys[(size_t)k * g->rows + row])) return 0;
  return 1;
}

static inline uint32_t in_table(const groups *g, const entry_of *all, uint32_t room, uint32_t h, uint32_t row) {
  uint32_t i = h & (room - 1);
  while (all[i].place && !(all[i].hash == h && has_keys(g, record_at(g, all[i].place), row))) i = (i + 1) & (room - 1);
  return i;
}

/* The group of a row whose keys have this hash, which can be a new one. There is room for it in the table. */
static inline record *group_with(groups *g, uint64_t hash, const batch *b, uint32_t row) {
  const uint32_t h = (uint32_t)(hash ^ hash >> 32), i = in_table(g, g->all, g->room, h, row);
  if (g->all[i].place) return record_at(g, g->all[i].place);
  if (g->left) {
    const uint32_t j = in_table(g, g->before, g->room_before, h, row);
    if (g->before[j].place) return record_at(g, g->before[j].place);
  }
  uint32_t place;
  record *r = make_group(g, b, row, &place);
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

/* The group of each row; or that of all, if they have the same. */
static enum outcome find_groups(groups *g, const batch *b, const uint64_t *rows, value letters) {
  const uint32_t first = first_of(rows, b->rows);
  int all_same = 1;
  for (uint32_t k = 0; k < g->n_by; k++) all_same &= b->fields[g->by[k]].form == SAME;
  g->one = NULL;
  if (!room_for_keys(g, b->rows) || !make_room(g, all_same ? 1 : count_bits(rows, b->rows))) return NO_MEMORY;
  if (all_same) {
    uint64_t this_one[WORDS] = { 0 };
    set_bit(this_one, first);
    const enum outcome o = keys_of(g, b, this_one, letters);
    if (o != DONE) return o;
    g->one = group_with(g, g->n_by ? g->hashes[first] : 1, b, first);
    return g->one ? DONE : NO_MEMORY;
  }
  const enum outcome o = keys_of(g, b, rows, letters);
  if (o != DONE) return o;
  record **of = g->of;
  if (g->n_by == 1 && b->fields[g->by[0]].form == CODES) {
    const uint8_t *codes = b->fields[g->by[0]].codes;
    record *of_code[256] = { NULL };
    for_each_row(row, rows, b->rows) {
      record **r = &of_code[codes[row]];
      if (!*r && !(*r = group_with(g, g->hashes[row], b, row))) return NO_MEMORY;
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
    if (!(of[row] = group_with(g, g->hashes[row], b, row))) return NO_MEMORY;
  g->one = only_one(of, rows, b->rows);
  return DONE;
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
  const question *q = questions(g);
  return compare_text(g->answers.at + q[0].at, q[0].size, g->answers.at + q[1].at, q[1].size);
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
    if (is_end) {
      int c = 0;
      if (x.type == NOTHING || x.type == UNDEFINED) continue;
      if (s->value.type != ABSENT) {
        if (are_numbers(&x, &s->value)) c = compare_numbers(&x, &s->value);
        else {
          looked_at += (size_t)x.size + s->value.size;
          if (!compare_others(&x, &s->value, letters, &g->compared, &c)) {
            if (!g->answered) { g->row = row; return ask(g, &x) && ask(g, &s->value) ? ASKS : NO_MEMORY; }
            c = compare_answers(g);
          }
          if (g->answered) forget_answers(g);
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

enum outcome group_rows(groups *g, const batch *b, const uint64_t *rows, int64_t times, value letters) {
  const uint32_t n = count_bits(rows, b->rows);
  if (n == 0) return DONE;
  if (!g->is_found) {
    const enum outcome o = find_groups(g, b, rows, letters);
    if (o != DONE) return o;
    if (g->one) g->one->documents += times * n;
    else for_each_row(row, rows, b->rows) g->of[row]->documents += times;
    forget_answers(g);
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
enum { PLACE = 3, SUM = 6, FLOATS = 3, GROUP = 3, LINK = 3 };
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

value unwritten(groups *g) {
  CAMLparam0();
  CAMLlocal1(list);
  heap h = { NULL, NULL, NULL };
  list = Val_emptylist;
  for (uint32_t i = n_asked(g); i-- > g->answered;) {
    room(&h, OF_VALUE, (size_t)(i - g->answered + 1) * OF_VALUE);
    list = block2(&h, 0, place_of(&h, in_place((slot *)&questions(g)[i].value)), list);
  }
  CAMLreturn(list);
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
