#include "condition.h"

#include <float.h>
#include <math.h>

#include "among.h"
#include "decimal.h"
#include "order.h"

/* Calculation.test */
enum { Of_field, All, Any, Not_all, None_of };
/* Selector.condition, as far as it is asked here, and the parts of Selector.At and Selector.Value; filter.c knows all of them */
enum { Is, Lt, Lte, Gt, Gte, In, Type = 7 };
enum { At = 0, AT_CONDITION = 4, VALUE_CONDITION = 3 };
#define Exists Val_int(0)
#define Null Val_int(0)

/* Most questions are about numbers and dates between two others, or values that are one of a few. Those are asked here, and filter.c is asked about all the
   others, and about every value that is not just one: that decides. */
struct condition {
  enum { FITS, IN_ALL, IN_ANY, UNSURE } kind;
  int opposite;
  const condition *parts, *next;
  int field;
  value test;
  enum { ASKED, RANGE, ONE_OF, BY_TYPE } quick;
  int without;      /* whether a row passes that has no such field */
  slot bound;       /* RANGE: what comes before it, after it, or is the same */
  int before, after, same;
  int of_dates;
  double least, most; /* the doubles in there, */
  int64_t from, to;   /* and the whole numbers, or dates; there are none if [to] comes before [from] */
  among among;        /* ONE_OF */
  uint64_t types;     /* BY_TYPE: of all that pass */
};

/* What is several values, or not to be known here is left to filter.c, and all that is of another type than what is asked for does not pass. */
#define FOR_FILTER (ONE_TYPE(INSIDE) | ONE_TYPE(ODD) | ONE_TYPE(ARRAY) | ONE_TYPE(POINTER))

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
    case Decimal128: {
      decimal d;
      uint8_t *at = decimal_of_text((bytes)String_val(x), string_size(x), &d) ? allot(all, 16) : NULL;
      if (!at) return 0;
      put_decimal(at, &d);
      *s = (slot){ .type = DECIMAL, .size = 16, .at = at };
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

/* The greatest double and the greatest whole number that are not greater than a number, and whether each is that number. A whole one that has no room in an
   int64 is the least one, but then there is [none]. */
typedef struct { double real; int64_t whole; int is_real, is_whole, none; } below;

static below below_double(double x) {
  below b = { .real = x, .is_real = 1 };
  if (x < -0x1p63) b.none = 1;
  else if (x >= 0x1p63) b.whole = INT64_MAX;
  else { b.whole = (int64_t)floor(x); b.is_whole = floor(x) == x; }
  return b;
}

static below below_long(int64_t n) {
  below b = { .real = (double)n, .whole = n, .is_whole = 1 };
  const int c = compare_long_double(n, b.real);
  if (c < 0) b.real = nextafter(b.real, -INFINITY);
  b.is_real = c == 0;
  return b;
}

static below below_decimal(const decimal *d) {
  if (d->kind != FINITE) return below_double(d->is_negative ? -INFINITY : INFINITY);
  below b = { 0 };
  b.is_real = double_below(d, &b.real) == ITSELF;
  const int whole = whole_below(d, &b.whole);
  b.is_whole = whole == ITSELF;
  if (!d->is_negative) { if (whole == BEYOND) b.whole = INT64_MAX; return b; }
  b.real = b.is_real ? -b.real : nextafter(-b.real, -INFINITY);
  if (whole == BEYOND) { b.is_whole = compare_with_double(d, -0x1p63) == 0; b.whole = INT64_MIN; b.none = !b.is_whole; }
  else b.whole = -b.whole - !b.is_whole;
  return b;
}

/* 0 if the bound is none of a range: another type, or not a number, which comes before all numbers but is in no range with them. */
static int is_range(condition *c, int tag, const slot *bound) {
  below b;
  c->bound = *bound;
  c->before = tag == Lt || tag == Lte;
  c->after = tag == Gt || tag == Gte;
  c->same = tag != Lt && tag != Gt;
  c->of_dates = bound->type == DATE;
  switch (bound->type) {
    case DOUBLE: if (bound->real != bound->real) return 0; b = below_double(bound->real); break;
    case INT64: case DATE: b = below_long(bound->whole); break;
    case DECIMAL: {
      const decimal d = decimal_at(bound->at);
      if (d.kind == NOT_A_NUMBER) return 0;
      b = below_decimal(&d);
      break;
    }
    default: return 0;
  }
  /* the first and the last ones that are in it, or NAN: no number is that far */
  const int real = b.is_real && c->same, whole = b.is_whole && c->same;
  c->least = c->before ? -INFINITY : real ? b.real : c->after && b.real < INFINITY ? nextafter(b.real, INFINITY) : NAN;
  c->most = c->after ? INFINITY : real || (c->before && !b.is_real) ? b.real : c->before && b.real > -INFINITY ? nextafter(b.real, -INFINITY) : NAN;
  int any = 1;
  c->from = INT64_MIN;
  c->to = INT64_MAX;
  if (!c->before && !b.none) {
    if (whole) c->from = b.whole;
    else if (c->after && b.whole < INT64_MAX) c->from = b.whole + 1;
    else any = 0;
  }
  if (!c->after) {
    if (!b.none && (whole || (c->before && !b.is_whole))) c->to = b.whole;
    else if (!b.none && c->before && b.whole > INT64_MIN) c->to = b.whole - 1;
    else any = 0;
  }
  if (!any) { c->from = 1; c->to = 0; }
  return 1;
}

/* the same for decimals, one by one */
static inline int is_decimal_in(const condition *c, const slot *s) {
  if (c->of_dates || decimal_at(s->at).kind == NOT_A_NUMBER) return 0;
  const int order = compare_with_decimals(s, &c->bound);
  return order < 0 ? c->before : order > 0 ? c->after : c->same;
}

/* ---- one of these ----------------------------------------------------------------------------------------------------------- */

static int is_one_of(condition *c, value first, const value *others, mlsize_t n, arena **all) {
  if (n >= 1u << 30) return 0;
  slot *keys = allot(all, n * sizeof(slot) + 1);
  if (!keys) return 0;
  for (mlsize_t i = 0; i < n; i++) if (!constant(others ? others[i] : first, &keys[i], all) || !as_key(&keys[i], 0)) return 0;
  return among_of(&c->among, keys, (uint32_t)n, all);
}

/* ---- of a type --------------------------------------------------------------------------------------------------------------- */

/* Whether there is a value, whether it is null, and [$type]: for that nobody looks at the value itself. */
static int passes_by_type(const condition *c, int type) {
  size_t work = 0;
  return passes_with(c->test, &(slot){ .type = (uint8_t)type, .at = (bytes)"" }, &work) == YES;
}

/* 0 if it is none of these, or if only one of the two passes that have one bit in a set. */
static int is_by_type(condition *c, value asked) {
  const int is_null = Is_block(asked) && Tag_val(asked) == Is && Argument(asked) == Null;
  if (!is_null && asked != Exists && (Is_long(asked) || Tag_val(asked) != Type)) return 0;
  const int least = passes_by_type(c, MIN_KEY), most = passes_by_type(c, MAX_KEY);
  c->types = (c->without ? ONE_TYPE(ABSENT) : 0) | (least ? ONE_TYPE(MIN_KEY) : 0);
  for (int type = DOUBLE; type <= DECIMAL; type++)
    if (!(FOR_FILTER & ONE_TYPE(type)) && (!is_null || type == NOTHING || type == UNDEFINED) && passes_by_type(c, type)) c->types |= ONE_TYPE(type);
  return least == most;
}

/* ---- what is asked --------------------------------------------------------------------------------------------------------------- */

static void begin_quickly(condition *c, arena **all) {
  const value asked = Field(c->test, Tag_val(c->test) == At ? AT_CONDITION : VALUE_CONDITION);
  size_t work = 0;
  c->without = passes_with(c->test, &(slot){ .type = ABSENT }, &work) == YES;
  c->quick = ASKED;
  if (is_by_type(c, asked)) { c->quick = BY_TYPE; return; }
  if (Is_long(asked) || Tag_val(asked) > In) return;
  const value x = Argument(asked);
  slot bound;
  if (Tag_val(asked) == In) {
    /* with no patterns beside them */
    if (Field(asked, 1) == Val_emptylist && is_one_of(c, 0, Op_val(x), Wosize_val(x), all)) c->quick = ONE_OF;
  } else if (constant(x, &bound, all)) {
    if (!c->without && is_range(c, Tag_val(asked), &bound)) c->quick = RANGE;
    else if (Tag_val(asked) == Is && is_one_of(c, x, NULL, 1, all)) c->quick = ONE_OF;
  }
}

static condition *new_condition(arena **all) {
  condition *c = allot(all, sizeof(condition));
  return c ? memset(c, 0, sizeof(condition)) : NULL;
}

static const condition *of_one(int field, value test, arena **all) {
  condition *c = new_condition(all);
  if (!c) return NULL;
  c->field = field;
  c->test = test;
  begin_quickly(c, all);
  return c;
}

const condition *condition_on(value at, arena **all) { return of_one(0, at, all); }

const condition *condition_of(value test, arena **all) {
  if (Is_block(test) && Tag_val(test) == Of_field) return of_one(Int_val(Field(test, 0)), Field(test, 1), all);
  condition *c = new_condition(all);
  if (!c) return NULL;
  if (Is_long(test)) { c->kind = UNSURE; return c; }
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

static inline enum answer answer_of(const condition *c, const slot *s, size_t *work) {
  if (s->type == ABSENT) return c->without ? YES : NO;
  if (c->quick == ASKED || FOR_FILTER & ONE_TYPE(s->type)) return passes_with(c->test, s, work);
  if (c->quick == BY_TYPE) return c->types & ONE_TYPE(s->type) ? YES : NO;
  if (c->quick == RANGE) switch (s->type) {
    case DOUBLE: return !c->of_dates && s->real >= c->least && s->real <= c->most ? YES : NO;
    case INT32: case INT64: return !c->of_dates && s->whole >= c->from && s->whole <= c->to ? YES : NO;
    case DATE: return c->of_dates && s->whole >= c->from && s->whole <= c->to ? YES : NO;
    case DECIMAL: return is_decimal_in(c, s) ? YES : NO;
    default: return NO;
  }
  slot key = *s;
  return as_key(&key, 0) && is_among(&c->among, &key) ? YES : NO;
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

/* The same with values of any types. [others]: who has to be asked one by one. */
static uint64_t slots_between(const condition *c, const slot *s, uint32_t n, uint64_t *others) {
  const uint64_t reals = c->of_dates ? 0 : ONE_TYPE(DOUBLE), wholes = c->of_dates ? ONE_TYPE(DATE) : ONE_TYPE(INT32) | ONE_TYPE(INT64);
  const double least = c->least, most = c->most;
  const int64_t from = c->from, to = c->to;
  uint64_t bits = 0, left = 0;
  for (uint32_t i = 0; i < n; i++) {
    const int type = s[i].type & 63;
    const uint64_t real = (s[i].real >= least) & (s[i].real <= most), whole = (s[i].whole >= from) & (s[i].whole <= to);
    bits |= ((real & reals >> type) | (whole & wholes >> type)) << i;
    left |= ((FOR_FILTER | ONE_TYPE(DECIMAL)) >> type & 1) << i;
  }
  *others = left;
  return bits;
}

/* The same for a set of types. Numbers and dates that lie side by side have that of their form. */
static uint64_t rows_of_types(uint64_t types, const vector *v, uint32_t w, uint32_t n, uint64_t *others) {
  if (v->form == SLOTS) {
    *others = of_types(FOR_FILTER, v->slots + 64 * w, n);
    return of_types(types, v->slots + 64 * w, n) & ~*others;
  }
  const uint64_t ints = v->form == DOUBLES && v->ints ? v->ints[w] : 0, own = types & ONE_TYPE(v->form == DOUBLES ? DOUBLE : v->type) ? ~ints : 0;
  *others = v->others ? v->others[w] : 0;
  return (own | (types & ONE_TYPE(INT32) ? ints : 0)) & ~*others;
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
      if (c->quick == BY_TYPE && (v->form != SLOTS || is_most(open[w]))) {
        passed[w] = open[w] & rows_of_types(c->types, v, w, n, &others);
        others &= open[w];
      } else if (c->quick == RANGE && v->form == SLOTS) {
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
