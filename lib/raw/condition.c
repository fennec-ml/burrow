#include "condition.h"

#include <float.h>
#include <math.h>

#include "alike.h"

/* Calculation.test */
enum { Of_field, All, Any, Not_all, None_of };
/* Selector.condition, as far as it is asked here, and the parts of Selector.At and Selector.Value; filter.c knows all of them */
enum { Is, Lt, Lte, Gt, Gte, In };
enum { At = 0, AT_CONDITION = 4, VALUE_CONDITION = 3 };

/* Most questions are about numbers and dates between two others, or values that are one of a few. Those are asked here, and filter.c is asked about all the
   others, and about every value that is not just one: that decides. */
struct condition {
  enum { FITS, IN_ALL, IN_ANY, UNSURE } kind;
  int opposite;
  const condition *parts, *next;
  int field;
  value test;
  enum { ASKED, RANGE, ONE_OF } quick;
  int without;      /* whether a row passes that has no such field */
  int of_dates;     /* RANGE: of these, or of numbers */
  double least, most;
  int64_t from, to; /* the same for whole numbers and dates; there are none if [to] comes before [from] */
  const slot *keys; /* ONE_OF: as alike.h makes them */
  uint32_t n_keys, *places, mask; /* by the hash of a key its number and one, if they are many */
};

/* ---- constants ------------------------------------------------------------------------------------------------------- */

static int digit(char c) { return c >= '0' && c <= '9' ? c - '0' : c >= 'a' && c <= 'f' ? c - 'a' + 10 : -1; }

/* A Bson.t as a slot. 0 if it is none of these, or without memory. */
static int constant(value v, slot *s, arena **all) {
  if (Is_long(v)) return 0;
  const value x = Argument(v);
  switch (Tag_val(v)) {
    case Bool: *s = (slot){ .type = BOOL, .size = 1, .whole = Bool_val(x) }; return 1;
    case Int: *s = (slot){ .type = INT64, .size = 8, .whole = Long_val(x) }; return 1;
    case Int64: *s = (slot){ .type = INT64, .size = 8, .whole = Int64_val(x) }; return 1;
    case Float: *s = (slot){ .type = DOUBLE, .size = 8, .real = Double_val(x) }; return 1;
    case Date: *s = (slot){ .type = DATE, .size = 8, .whole = Int64_val(x) }; return 1;
    case String: {
      const size_t n = string_size(x);
      uint8_t *at = n < 1 << 24 ? allot(all, n + 5) : NULL;
      if (!at) return 0;
      const uint32_t size = little32((uint32_t)n + 1);
      memcpy(at, &size, 4);
      memcpy(at + 4, String_val(x), n);
      at[4 + n] = 0;
      *s = (slot){ .type = STRING, .size = (uint32_t)n + 5, .at = at };
      return 1;
    }
    case Object_id: {
      uint8_t *at = string_size(x) == 24 ? allot(all, 12) : NULL;
      for (int i = 0; at && i < 12; i++) {
        const int high = digit(String_val(x)[2 * i]), low = digit(String_val(x)[2 * i + 1]);
        if (high < 0 || low < 0) return 0;
        at[i] = (uint8_t)(high << 4 | low);
      }
      *s = (slot){ .type = OBJECT_ID, .size = 12, .at = at };
      return at != NULL;
    }
    default: return 0;
  }
}

/* ---- ranges -------------------------------------------------------------------------------------------------------------- */

static int is_range(condition *c, int tag, const slot *bound) {
  const int below = tag == Lt || tag == Lte, above = tag == Gt || tag == Gte, equal = tag != Lt && tag != Gt;
  c->from = INT64_MIN;
  c->to = INT64_MAX;
  if (bound->type == DATE) {
    const int64_t d = bound->whole;
    c->of_dates = 1;
    /* nothing comes before the first one */
    if (!equal && d == (below ? INT64_MIN : INT64_MAX)) { c->from = 1; c->to = 0; return 1; }
    if (!below) c->from = d + !equal;
    if (!above) c->to = d - !equal;
    return 1;
  }
  double b;
  if (bound->type == DOUBLE) b = bound->real;
  else if (bound->type == INT64 && compare_long_double(bound->whole, (double)bound->whole) == 0) b = (double)bound->whole;
  else return 0;
  if (b != b) return 0;
  /* NAN: no number is that far */
  c->least = below ? -INFINITY : equal ? b : b == INFINITY ? NAN : nextafter(b, INFINITY);
  c->most = above ? INFINITY : equal ? b : b == -INFINITY ? NAN : nextafter(b, -INFINITY);
  if (!(c->least < 0x1p63) || !(c->most >= -0x1p63)) { c->from = 1; c->to = 0; return 1; }
  if (c->least > -0x1p63) c->from = (int64_t)ceil(c->least);
  if (c->most < 0x1p63) c->to = (int64_t)floor(c->most);
  return 1;
}

/* ---- one of these ----------------------------------------------------------------------------------------------------------- */

enum { FEW = 6 };

static int is_one_of(condition *c, value first, const value *others, mlsize_t n, arena **all) {
  if (n >= 1u << 30) return 0;
  slot *keys = allot(all, n * sizeof(slot) + 1);
  if (!keys) return 0;
  for (mlsize_t i = 0; i < n; i++) if (!constant(others ? others[i] : first, &keys[i], all) || !as_key(&keys[i], 0)) return 0;
  c->keys = keys;
  c->n_keys = (uint32_t)n;
  if (n <= FEW) return 1;
  uint32_t room = 16;
  while (room < 2 * n) room *= 2;
  if (!(c->places = allot(all, room * sizeof(uint32_t)))) return 0;
  memset(c->places, 0, room * sizeof(uint32_t));
  c->mask = room - 1;
  for (uint32_t i = 0; i < n; i++) {
    uint32_t at = (uint32_t)hash_of(&keys[i]) & c->mask;
    while (c->places[at]) at = (at + 1) & c->mask;
    c->places[at] = i + 1;
  }
  return 1;
}

static inline int is_among(const condition *c, const slot *key) {
  if (!c->places) {
    for (uint32_t i = 0; i < c->n_keys; i++) if (is_same_key(&c->keys[i], key)) return 1;
    return 0;
  }
  for (uint32_t at = (uint32_t)hash_of(key) & c->mask; c->places[at]; at = (at + 1) & c->mask)
    if (is_same_key(&c->keys[c->places[at] - 1], key)) return 1;
  return 0;
}

/* ---- what is asked --------------------------------------------------------------------------------------------------------------- */

static void begin_quickly(condition *c, arena **all) {
  const value asked = Field(c->test, Tag_val(c->test) == At ? AT_CONDITION : VALUE_CONDITION);
  size_t work = 0;
  c->without = passes_with(c->test, &(slot){ .type = ABSENT }, &work) == YES;
  c->quick = ASKED;
  if (Is_long(asked) || Tag_val(asked) > In) return;
  const value x = Argument(asked);
  slot bound;
  if (Tag_val(asked) == In) {
    /* with no patterns beside them */
    if (Field(asked, 1) == Val_emptylist && is_one_of(c, 0, Op_val(x), Wosize_val(x), all)) c->quick = ONE_OF;
  } else if (constant(x, &bound, all)) {
    if (is_range(c, Tag_val(asked), &bound)) c->quick = RANGE;
    else if (Tag_val(asked) == Is && is_one_of(c, x, NULL, 1, all)) c->quick = ONE_OF;
  }
}

const condition *condition_of(value test, arena **all) {
  condition *c = allot(all, sizeof(condition));
  if (!c) return NULL;
  memset(c, 0, sizeof(condition));
  if (Is_long(test)) { c->kind = UNSURE; return c; }
  if (Tag_val(test) == Of_field) {
    c->field = Int_val(Field(test, 0));
    c->test = Field(test, 1);
    begin_quickly(c, all);
    return c;
  }
  c->kind = Tag_val(test) == All || Tag_val(test) == Not_all ? IN_ALL : IN_ANY;
  c->opposite = Tag_val(test) == Not_all || Tag_val(test) == None_of;
  const condition **next = &c->parts;
  for (value l = Argument(test); l != Val_emptylist; l = Field(l, 1)) {
    condition *part = (condition *)condition_of(Field(l, 0), all);
    if (!part) return NULL;
    *next = part;
    next = &part->next;
  }
  return c;
}

/* ---- asking -------------------------------------------------------------------------------------------------------------------------- */

/* What is several values, or not to be known here is left to filter.c, and all that is of another type than what is asked for does not pass. */
#define FOR_FILTER (ONE_TYPE(INSIDE) | ONE_TYPE(ODD) | ONE_TYPE(ARRAY) | ONE_TYPE(DECIMAL))

static inline enum answer answer_of(const condition *c, const slot *s, size_t *work) {
  if (s->type == ABSENT) return c->without ? YES : NO;
  if (c->quick == ASKED || FOR_FILTER & ONE_TYPE(s->type)) return passes_with(c->test, s, work);
  if (c->quick == RANGE) switch (s->type) {
    case DOUBLE: return !c->of_dates && s->real >= c->least && s->real <= c->most ? YES : NO;
    case INT32: case INT64: return !c->of_dates && s->whole >= c->from && s->whole <= c->to ? YES : NO;
    case DATE: return c->of_dates && s->whole >= c->from && s->whole <= c->to ? YES : NO;
    default: return NO;
  }
  slot key = *s;
  return as_key(&key, 0) && is_among(c, &key) ? YES : NO;
}

static inline void put_answer(enum answer a, uint32_t row, uint64_t *passed, uint64_t *maybe) {
  passed[row / 64] |= (uint64_t)(a == YES) << row % 64;
  maybe[row / 64] |= (uint64_t)(a == MAYBE) << row % 64;
}

/* 64 numbers at once, without a branch */
static uint64_t doubles_between(const double *x, uint32_t n, double least, double most) {
  uint64_t bits = 0;
  for (uint32_t i = 0; i < n; i++) bits |= (uint64_t)((x[i] >= least) & (x[i] <= most)) << i;
  return bits;
}

static uint64_t longs_between(const int64_t *x, uint32_t n, int64_t from, int64_t to) {
  uint64_t bits = 0;
  for (uint32_t i = 0; i < n; i++) bits |= (uint64_t)((x[i] >= from) & (x[i] <= to)) << i;
  return bits;
}

/* The same with values of any types. [others]: whom to ask filter.c about. */
static uint64_t slots_between(const condition *c, const slot *s, uint32_t n, uint64_t *others) {
  const uint64_t reals = c->of_dates ? 0 : ONE_TYPE(DOUBLE), wholes = c->of_dates ? ONE_TYPE(DATE) : ONE_TYPE(INT32) | ONE_TYPE(INT64);
  const uint64_t always = c->without ? ONE_TYPE(ABSENT) : 0;
  const double least = c->least, most = c->most;
  const int64_t from = c->from, to = c->to;
  uint64_t bits = 0, left = 0;
  for (uint32_t i = 0; i < n; i++) {
    const int type = s[i].type & 63;
    const uint64_t real = (s[i].real >= least) & (s[i].real <= most), whole = (s[i].whole >= from) & (s[i].whole <= to);
    bits |= ((real & reals >> type) | (whole & wholes >> type) | (always >> type & 1)) << i;
    left |= (FOR_FILTER >> type & 1) << i;
  }
  *others = left;
  return bits;
}

/* a value by itself takes about four times as long as one of 64 */
static inline int is_most(uint64_t bits) { return __builtin_popcountll(bits) > 16; }

static void of_field(const condition *c, const vector *v, uint32_t rows, const uint64_t *open, uint64_t *passed, uint64_t *maybe, size_t *work) {
  memset(passed, 0, words(rows) * 8);
  memset(maybe, 0, words(rows) * 8);
  if ((*work += count_bits(open, rows) / 2) > TOO_MUCH) { memcpy(maybe, open, words(rows) * 8); return; }
  if (v->form == SAME || v->form == CODES) {
    uint8_t known[256];
    memset(known, 255, sizeof known);
    for_each_row(row, open, rows) {
      const uint8_t code = v->form == CODES ? v->codes[row] : 0;
      if (known[code] == 255) known[code] = answer_of(c, &v->slots[code], work);
      put_answer(known[code], row, passed, maybe);
    }
  } else {
    const int fits = c->of_dates == (v->form == LONGS && v->type == DATE) && !(v->form == LONGS && v->type == BOOL);
    for (uint32_t w = 0; w < words(rows); w++) {
      const uint32_t n = rows_in(w, rows);
      uint64_t others = open[w];
      if (c->quick == RANGE && v->form == SLOTS) {
        if (is_most(open[w])) { passed[w] = open[w] & slots_between(c, v->slots + 64 * w, n, &others); others &= open[w]; }
      } else if (c->quick == RANGE) {
        others = v->others ? v->others[w] & open[w] : 0;
        if (fits && open[w])
          passed[w] = open[w] & ~others & (v->form == DOUBLES ? doubles_between(v->doubles + 64 * w, n, c->least, c->most) : longs_between(v->longs + 64 * w, n, c->from, c->to));
      }
      for_each_bit(i, others) {
        const slot s = slot_at(v, 64 * w + (uint32_t)i);
        put_answer(answer_of(c, &s, work), 64 * w + (uint32_t)i, passed, maybe);
      }
    }
  }
}

void ask_rows(const condition *c, const vector *fields, uint32_t rows, const uint64_t *open, uint64_t *passed, uint64_t *maybe, size_t *work) {
  const uint32_t n = words(rows);
  uint64_t left[WORDS], some[WORDS], doubt[WORDS], any = 1;
  switch (c->kind) {
    case UNSURE: memset(passed, 0, n * 8); memcpy(maybe, open, n * 8); return;
    case FITS: of_field(c, &fields[c->field], rows, open, passed, maybe, work); break;
    case IN_ALL: /* those that no part has let down, and of them who is in doubt */
      memcpy(left, open, n * 8);
      memset(maybe, 0, n * 8);
      for (const condition *part = c->parts; part && any; part = part->next) {
        ask_rows(part, fields, rows, left, some, doubt, work);
        any = 0;
        for (uint32_t w = 0; w < n; w++) { maybe[w] |= doubt[w]; any |= left[w] = some[w] | doubt[w]; }
      }
      for (uint32_t w = 0; w < n; w++) { passed[w] = left[w] & ~maybe[w]; maybe[w] &= left[w]; }
      break;
    case IN_ANY: /* those that no part has let through yet */
      memcpy(left, open, n * 8);
      memset(passed, 0, n * 8);
      memset(maybe, 0, n * 8);
      for (const condition *part = c->parts; part && any; part = part->next) {
        ask_rows(part, fields, rows, left, some, doubt, work);
        any = 0;
        for (uint32_t w = 0; w < n; w++) { passed[w] |= some[w]; maybe[w] |= doubt[w]; any |= left[w] &= ~some[w]; }
      }
      for (uint32_t w = 0; w < n; w++) maybe[w] &= left[w];
  }
  if (c->opposite) for (uint32_t w = 0; w < n; w++) passed[w] = open[w] & ~passed[w] & ~maybe[w];
}
