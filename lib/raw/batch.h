/* Many rows at once, and of each field that is asked for a vector with their values. This is how those who find something, in documents, in the
   columns of a time series or in an index, give it to those who calculate with it, and neither knows the other. */

#ifndef BURROW_BATCH_H
#define BURROW_BATCH_H

#include "buffer.h"
#include "found.h"
#include "path.h"

/* at most so many rows in one, and so many words for a bit of each */
enum { ROWS = 1024, WORDS = ROWS / 64 };

/* Most questions are about few documents, and what is only for many costs them more than the documents do. So whoever has something for each row begins with room
   for a few, and if there are more once, with room for that many. */
static inline uint32_t room_for(uint32_t rows) { return rows <= 16 ? 16 : rows <= 64 ? 64 : rows <= 256 ? 256 : ROWS; }

/* ---- one value ------------------------------------------------------------------------------------------ */

/* Types of what is no value, beside ABSENT. INSIDE: there is an array on the way, and more of the path to go in it. ODD: only OCaml can say, from the
   document, for that is broken or has a DBPointer on the way. Their last six bits are those of no other type, as ONE_TYPE needs it. */
enum { INSIDE = 0xa0, ODD };

/* What it is of numbers, dates and bools, and of all others where it lies, as in a raw. */
typedef struct slot {
  uint8_t type;
  uint8_t names; /* INSIDE: so many of the path lead to the array */
  uint32_t size; /* as in a raw, also of a number */
  union { double real; int64_t whole; bytes at; };
} slot;

/* whether it is all in the slot: a double, or a whole number, date or bool */
static inline int is_whole(int type) { return type == INT32 || type == INT64 || type == DATE || type == BOOL; }
static inline int is_here(int type) { return type == DOUBLE || is_whole(type); }

/* A double that was computed. What is no number has many forms, of which a computer gives one and OCaml another: here it has always the same bits. To a
   compiler all of them are one, so that it leaves this out if it sees which bits they are to be. */
static inline slot double_slot(double x) {
  slot s = { .type = DOUBLE, .size = 8, .real = x };
  if (__builtin_expect(x != x, 0)) { volatile int64_t bits = 0x7ff8ll << 48; s.whole = bits; }
  return s;
}

/* of a double or an int32, without a branch */
static inline double real_in(const slot *s) { return s->type == DOUBLE ? s->real : (double)s->whole; }

static inline slot as_slot(raw v) {
  slot s = { .type = v.type, .size = v.size };
  switch (v.type) {
    case DOUBLE: s.real = load_double(v.at); break;
    case INT32: s.whole = (int32_t)load32(v.at); break;
    case INT64: case DATE: s.whole = (int64_t)load64(v.at); break;
    case BOOL: s.whole = *v.at; break;
    default: s.at = v.at;
  }
  return s;
}

/* the same as a raw, which lies in the [room] if it lay nowhere */
static inline raw as_raw(const slot *s, uint8_t room[8]) {
  if (!is_here(s->type)) return (raw){ s->at, s->size, s->type };
  const uint64_t n = little64((uint64_t)s->whole);
  memcpy(room, &n, 8);
  return (raw){ room, s->size, s->type };
}

/* ---- a bit for each row, and none behind the last one --------------------------------------------------- */

static inline uint32_t words(uint32_t rows) { return (rows + 63) / 64; }
static inline int has_bit(const uint64_t *bits, uint32_t row) { return bits[row / 64] >> row % 64 & 1; }
static inline void set_bit(uint64_t *bits, uint32_t row) { bits[row / 64] |= 1ull << row % 64; }

/* The rows that have one, from the first to the last. A break only leaves the word that it is in. */
#define for_each_row(row, bits, rows) \
  for (uint32_t w_##row = 0, row; w_##row < words(rows); w_##row++) \
    for (uint64_t l_##row = (bits)[w_##row]; l_##row && (row = 64 * w_##row + (uint32_t)__builtin_ctzll(l_##row), 1); l_##row &= l_##row - 1)

static inline uint32_t count_bits(const uint64_t *bits, uint32_t rows) {
  uint32_t n = 0;
  for (uint32_t w = 0; w < words(rows); w++) n += (uint32_t)__builtin_popcountll(bits[w]);
  return n;
}

/* of those of [n] rows only the ones that so many rows from this one on have */
static inline void some_rows(uint32_t from, uint32_t some, uint32_t n, const uint64_t *of, uint64_t *rows) {
  const uint32_t to = from + some;
  for (uint32_t w = 0; w < words(n); w++) {
    const uint32_t first = 64 * w;
    uint64_t in = to <= first || from >= first + 64 ? 0 : ~0ull;
    if (in && from > first) in &= ~0ull << (from - first);
    if (in && to < first + 64) in &= (1ull << (to - first)) - 1;
    rows[w] = of[w] & in;
  }
}

/* those of all rows */
static inline void set_all(uint64_t *bits, uint32_t rows) {
  memset(bits, 255, rows / 64 * 8);
  if (rows % 64) bits[rows / 64] = (1ull << rows % 64) - 1;
}

/* ---- the types of values ----------------------------------------------------------------------------------- */

/* A field can have values of several types in any order, and to guess the next one wrongly costs a processor more time than a value takes. So 64 rows at
   once are parted by types first, and then each loop does the same with all that it gets. A set of types has a bit for each; the least and the greatest
   key of all share one. */
#define ONE_TYPE(type) (1ull << ((type) & 63))
#define NOTHINGS (ONE_TYPE(ABSENT) | ONE_TYPE(NOTHING) | ONE_TYPE(UNDEFINED))

/* those of these slots, 64 at most */
static inline uint64_t types_of(const slot *s, uint32_t n) {
  uint64_t types = 0;
  for (uint32_t i = 0; i < n; i++) types |= ONE_TYPE(s[i].type);
  return types;
}

/* a bit for each of them whose type is one of the [types] */
static inline uint64_t of_types(uint64_t types, const slot *s, uint32_t n) {
  uint64_t bits = 0;
  for (uint32_t i = 0; i < n; i++) bits |= (types >> (s[i].type & 63) & 1) << i;
  return bits;
}

/* the rows of one word, from the first to the last */
#define for_each_bit(i, bits) for (uint64_t left_##i = (bits), i; left_##i && (i = (uint64_t)__builtin_ctzll(left_##i), 1); left_##i &= left_##i - 1)

/* so many rows are in the word with this number */
static inline uint32_t rows_in(uint32_t w, uint32_t rows) { return rows - 64 * w < 64 ? rows - 64 * w : 64; }

/* ---- the values of one field ------------------------------------------------------------------------------- */

/* In the form in which its source has them. Everybody takes every form, if need be by [slots_of], and is faster with some. */
typedef struct {
  enum form {
    SAME,    /* all rows have the only one of the slots */
    SLOTS,   /* each row has its own */
    CODES,   /* each row has the one that its code says */
    DOUBLES, /* doubles, and int32 among them */
    LONGS    /* whole numbers or dates, all of one type */
  } form;
  uint8_t type;       /* LONGS: that one */
  uint8_t passing;    /* what the slots point to goes with the batch, though its documents stay */
  uint32_t count;     /* CODES: so many slots, 256 at most, which can be equal */
  const slot *slots;
  const uint8_t *codes;
  const double *doubles;
  const int64_t *longs;
  const uint64_t *ints;   /* DOUBLES: whose number is an int32; or NULL, if none is */
  const uint64_t *others; /* DOUBLES, LONGS: who has no such number, but what is in the slot of the row; or NULL */
} vector;

/* that of one row */
static inline slot slot_at(const vector *v, uint32_t row) {
  switch (v->form) {
    case SAME: return v->slots[0];
    case SLOTS: return v->slots[row];
    case CODES: return v->slots[v->codes[row]];
    default:
      if (v->others && has_bit(v->others, row)) return v->slots[row];
      if (v->form == LONGS) return (slot){ .type = v->type, .size = v->type == INT32 ? 4 : 8, .whole = v->longs[row] };
      if (v->ints && has_bit(v->ints, row)) return (slot){ .type = INT32, .size = 4, .whole = (int64_t)v->doubles[row] };
      return (slot){ .type = DOUBLE, .size = 8, .real = v->doubles[row] };
  }
}

/* Any of them as slots, one for each row: its own, or made in this room for as many. */
static inline const slot *slots_of(const vector *v, uint32_t rows, slot *room) {
  if (v->form == SLOTS) return v->slots;
  for (uint32_t i = 0; i < rows; i++) room[i] = slot_at(v, i);
  return room;
}

/* The same for these rows of one word, in this room if it is none of its own. What the others are is not said. */
static inline const slot *word_of(const vector *v, uint32_t w, uint64_t rows, slot made[64]) {
  if (v->form == SLOTS) return v->slots + 64 * w;
  memset(made, 0, 64 * sizeof(slot));
  for_each_bit(i, rows) made[i] = slot_at(v, 64 * w + (uint32_t)i);
  return made;
}

/* A bit for each type that these rows have, and maybe for others. */
static inline uint64_t types_in(const vector *v, const uint64_t *rows, uint32_t n) {
  uint64_t types = 0;
  if (v->form == SAME) return ONE_TYPE(v->slots[0].type);
  if (v->form == CODES) {
    for (uint32_t i = 0; i < v->count; i++) types |= ONE_TYPE(v->slots[i].type);
    return types;
  }
  for (uint32_t w = 0; w < words(n); w++) {
    uint64_t left = rows[w];
    if (v->form == LONGS) types |= ONE_TYPE(v->type);
    else if (v->form == DOUBLES) types |= ONE_TYPE(DOUBLE) | ONE_TYPE(INT32);
    if (v->form != SLOTS) left &= v->others ? v->others[w] : 0;
    if (left == ~0ull) types |= types_of(v->slots + 64 * w, 64);
    else for_each_bit(i, left) types |= ONE_TYPE(v->slots[64 * w + i].type);
  }
  return types;
}

/* Adds a bit for each of these rows whose type is one of the [types]. Is there any? */
static inline int find_types(uint64_t types, const vector *v, const uint64_t *rows, uint32_t n, uint64_t *found) {
  uint64_t any = 0;
  for (uint32_t w = 0; w < words(n); w++) {
    slot made[64];
    const uint64_t some = rows[w] ? rows[w] & of_types(types, word_of(v, w, rows[w], made), rows_in(w, n)) : 0;
    found[w] |= some;
    any |= some;
  }
  return any != 0;
}

/* ---- all of it ------------------------------------------------------------------------------------------------ */

/* The vectors are good until the next one comes. What their slots point to, and the documents, stay until the transaction ends, unless they are
   [passing]: then they go with it. */
typedef struct {
  uint32_t rows;
  int passing;
  int plain;              /* none of the values is INSIDE or ODD, so nobody has to look for them */
  size_t size;            /* about how many bytes all values have together at most, for a call should not take long */
  uint64_t first;         /* The place of the first row among all, and the others follow it. So they come in one order, in which numbers are added. */
  const uint16_t *places; /* how far behind it each of them is, if there are others between them; or NULL */
  const uint64_t *chosen; /* a bit for each row that counts, or NULL for all */
  const uint64_t *sure;   /* and for each that nobody has to ask whether it does, or NULL for none */
  const vector *fields;   /* in the order in which they are asked for */
  const item *documents;  /* of each row; or NULL, and then its source finds one that is wanted */
} batch;

/* whether what this field points to has to be copied, if it is kept for longer */
static inline int goes_by(const batch *b, const vector *v) { return b->passing || v->passing; }

/* Who gives them, one after the other. No call takes long, for other domains wait: so there can be no rows in one before the end. What these answer is
   0, MDB_NOTFOUND at the end, or what went wrong. They raise nothing and touch no value of OCaml, so that a thread of C can call them. */
typedef struct source source;
struct source {
  /* The next rows, with the fields that decide which of them count. Those are asked for before the others. */
  int (*next)(source *, batch *);
  /* The other fields as well, for the rows that are still chosen, and for the others there can be anything; or NULL, if they always come at once. */
  int (*fill)(source *, batch *);
  /* the document of a row of the last batch */
  int (*document)(source *, uint32_t row, item *);
  /* What stands for such a row once the batch is gone, behind these bytes: [kept] ones, or if that is 0 so many as the first four of them say, themselves among
     them. NULL if its rows are put in no order. */
  int (*keep)(source *, uint32_t row, buffer *to);
  uint32_t kept;
};

/* a Source.t */
#define Source_val(v) ((source *)Nativeint_val(v))

#endif
