/* What a formula works with while it computes, and what the files with its operators have in common.

   It computes for the 64 rows of a word at a time. What is known of a node by then stays: so whoever needs it once more finds it, and whoever has had to stop
   in the middle of something begins again at the top and soon is where that was. */

#ifndef BURROW_DESK_H
#define BURROW_DESK_H

#include "node.h"
#include "total.h"

/* Of a node for the rows of the word that is being computed. */
typedef struct {
  const slot *at;       /* the values of the rows that are [known] */
  slot *own;            /* 64, if they lie nowhere else; or NULL */
  const uint64_t *now;  /* the turn of its level: in another one nothing is known yet */
  uint64_t turn, known;
  uint64_t types;       /* of those values, and maybe more */
  uint64_t decided, yes, unsure; /* whether it is true, which can be known without its value; and of whom only OCaml knows that */
} state;

/* The rows of a level. */
typedef struct {
  const vector *fields;
  const slot *elements;  /* the rows themselves, but for documents */
  uint32_t rows, word;
  uint64_t turn;         /* another one for each word */
  arena *made;           /* values that somebody has made for these rows */
  size_t size;           /* so many bytes */
} rows_of_level;

struct desk {
  const formula *formula;
  arena **all;
  state *states;         /* of each node */
  rows_of_level *levels;
  value letters;
  size_t work, size;     /* since this call has begun, in steps of about four cycles; and the bytes of all that is made */
  enum outcome why;      /* it has to stop, unless this is DONE */
  size_t much_work, much_made, too_much_made; /* what these are below, but for tests */
  buffer room;           /* for a moment */
  uint64_t never;        /* the turn of what is constant */
  const batch *batch;
  const vector *fields;  /* as its source has them, for conditions */
  uint32_t asked_at_once; /* so many rows, by one of those */
  const uint64_t *chosen;
  arena **kept;          /* what was made for them goes there, or NULL */
  uint32_t from, until;  /* the rows whose values are there */
  uint64_t finished;     /* rows of the word */
  uint32_t at_once;      /* no more of them than that */
  int is_full;           /* those values have to go before there are others */
  vector *vectors;       /* of the results */
  uint32_t n_slots;      /* so many in each */
};

/* No call takes long. And if so many bytes are made, all goes on with what there is before there are more: or, with so many, there have to be fewer rows. */
enum { MUCH_WORK = 1 << 18, MUCH_MADE = 1 << 24, TOO_MUCH_MADE = 1 << 26 };

/* ---- what the operators ask for ------------------------------------------------------------------------------- */

/* The values of a node for these rows of the word, and maybe for others; or NULL, and it has to stop. */
const slot *values_of(desk *f, uint32_t which, uint64_t rows);

/* For which of these rows it is true, and of whom only OCaml knows that. False if it has to stop. */
int decide_by(desk *f, uint32_t which, uint64_t rows, uint64_t *yes, uint64_t *unsure);

static inline const node *node_at(const desk *f, uint32_t which) { return &f->formula->nodes[which]; }
/* what is known of it by now, and of which types that is */
static inline const slot *known_at(const desk *f, uint32_t which) { return f->states[which].at; }
static inline uint64_t types_at(const desk *f, uint32_t which) { return f->states[which].types; }

static inline int stop(desk *f, enum outcome why) { f->why = why; return 0; }

/* ---- what they do with it ---------------------------------------------------------------------------------------- */

static inline uint32_t lanes(uint64_t rows) { return rows ? 64 - (uint32_t)__builtin_clzll(rows) : 0; }

/* the first so many of them */
static inline uint64_t first_ones(uint64_t rows, uint32_t n) {
  uint64_t some = 0;
  if (n >= 64) return rows;
  for_each_bit(i, rows) { if (n-- == 0) break; some |= 1ull << i; }
  return some;
}

/* Room for the values of a node, with those that are known by now. NULL if it has to stop. */
static inline slot *room_of(desk *f, state *s) {
  if (!s->own) {
    if (!(s->own = allot(f->all, 64 * sizeof(slot)))) { stop(f, NO_MEMORY); return NULL; }
    memset(s->own, 0, 64 * sizeof(slot));
  }
  if (s->at != s->own) {
    if (s->at) for_each_bit(i, s->known) s->own[i] = s->at[i];
    s->at = s->own;
  }
  return s->own;
}

/* Now these rows have their values, of these types. */
static inline int settle(state *s, uint64_t rows, uint64_t types) {
  s->known |= rows;
  s->types |= types;
  return 1;
}

/* and here it is known whether that is true */
static inline int settle_truth(state *s, uint64_t rows, uint64_t yes, uint64_t unsure) {
  s->decided |= rows;
  s->unsure |= unsure & rows;
  s->yes |= yes & ~unsure & rows;
  return 1;
}

/* They have those of another node. */
static inline int take_from(desk *f, state *s, uint64_t rows, const slot *from, uint64_t types) {
  if (s->known) {
    slot *to = room_of(f, s);
    if (!to) return 0;
    for_each_bit(i, rows) to[i] = from[i];
  } else s->at = from;
  return settle(s, rows, types);
}

/* Something for each of the rows. If they are most, and nothing is there that could be lost, it is done for those between them too, whatever they have: a
   processor does several at once then. */
#define FOR_ROWS(i, rows, together, ...) \
  do { \
    if (together) for (uint32_t i = 0, n_##i = lanes(rows); i < n_##i; i++) __VA_ARGS__ \
    else for_each_bit(i, rows) __VA_ARGS__ \
  } while (0)

static inline int is_dense(uint64_t rows) { return 4 * (uint32_t)__builtin_popcountll(rows) > lanes(rows); }
static inline int all_together(const state *s, uint64_t rows) { return s->known == 0 && is_dense(rows); }

/* those of the rows that have one of these types */
static inline uint64_t rows_with(uint64_t types, const slot *v, uint64_t rows) {
  uint64_t bits = 0;
  if (is_dense(rows)) return of_types(types, v, lanes(rows)) & rows;
  for_each_bit(i, rows) bits |= (types >> (v[i].type & 63) & 1) << i;
  return bits;
}

/* a bit for each type that these rows have */
static inline uint64_t types_among(const slot *v, uint64_t rows) {
  uint64_t types = 0;
  if (rows == ~0ull) return types_of(v, 64);
  for_each_bit(i, rows) types |= ONE_TYPE(v[i].type);
  return types;
}

#define ANY_NUMBER (NUMBERS | ONE_TYPE(DECIMAL))

static const slot no_value = { .type = ABSENT, .at = (bytes) "" }, null_value = { .type = NOTHING, .at = (bytes) "" }, odd_value = { .type = ODD, .at = (bytes) "" };

static inline slot truth(int is_true) { return (slot){ .type = BOOL, .size = 1, .whole = is_true }; }
static inline slot small_number(int32_t n) { return (slot){ .type = INT32, .size = 4, .whole = n }; }
static inline slot real_number(double x) { return (slot){ .type = DOUBLE, .size = 8, .real = x }; }

/* The rows of whom nothing is there but this. */
static inline uint64_t put_for(slot *to, uint64_t rows, slot v) {
  for_each_bit(i, rows) to[i] = v;
  return rows ? ONE_TYPE(v.type) : 0;
}

/* So many bytes for a value of this level, which are there for as long as its rows. NULL if it has to stop. */
uint8_t *make_room_at(desk *f, int level, size_t size);

/* A decimal as a value of this level; if that is ODD it has to stop, or a decimal is not known. */
slot decimal_number(desk *f, int level, const decimal *d);

/* What a total comes to, or its mean. */
slot total_number(desk *f, int level, const total *t, int is_mean);

/* What the arguments of a node are to the rows: one is null or missing, only OCaml knows one, or neither, and then there can be some that are not [usual] among
   them. And all types that there are. */
typedef struct { uint64_t nulls, odd, usual, others, types; } arguments;

/* Computes them. [until_null]: from the first one that is null on nobody asks for the others, and also not whether they fail. Whether one before it does is to be
   asked, so if that is not usual the row is among the others. False if it has to stop. */
int have_arguments(desk *f, const node *n, uint64_t rows, uint64_t usual, int until_null, arguments *a);

/* ---- the operators, by their files ----------------------------------------------------------------------------------- */

/* These compute the values of a node for rows that have none yet. False if they have to stop. */
int compute_number(desk *f, const node *n, state *s, uint64_t rows);
int compute_choice(desk *f, const node *n, state *s, uint64_t rows);
int compute_piece(desk *f, const node *n, state *s, uint64_t rows);
int compute_date(desk *f, const node *n, state *s, uint64_t rows);

/* The same for one that is true or false: a call, or a condition. */
int decide_truth(desk *f, const node *n, state *s, uint64_t rows);
int decide_meets(desk *f, const node *n, state *s, uint64_t rows);

static inline int is_truth(const node *n) {
  if (n->kind != CALL) return n->kind == MEETS;
  switch (n->operator) {
    case EQUAL: case DIFFERENT: case LESS: case AT_MOST: case MORE: case AT_LEAST: case BOTH: case EITHER: case NOT: case IS_NUMBER: case IS_ARRAY: case IS_AMONG:
      return 1;
    default: return 0;
  }
}

#endif
