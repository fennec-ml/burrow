/* Numbers: what lib/core/query/expr/arithmetic.ml does, with the same types and the same bits. */

#include <math.h>

#include "frame.h"

/* ---- numbers of all types --------------------------------------------------------------------------------------------- */

/* of any number but a decimal */
static inline double real_of(const slot *v) { return v->type == DOUBLE ? v->real : (double)v->whole; }

/* A double, or a whole number: that is an int32 if it can be one and nobody was a long. */
static inline slot number(int is_real, double x, int is_long, int64_t n) {
  const int is_short = !is_real & !is_long & (n == (int32_t)n);
  slot s = { .type = is_real ? DOUBLE : is_short ? INT32 : INT64, .size = is_short ? 4 : 8, .whole = n };
  s.real = is_real ? x : s.real;
  return s;
}

static inline slot whole_number(int64_t n, int is_long) { return number(0, 0, is_long, n); }

static decimal decimal_in(const slot *v) {
  return v->type == DECIMAL ? decimal_at(v->at) : v->type == DOUBLE ? decimal_of_double(v->real) : decimal_of_long(v->whole);
}

static inline int is_a_number(const slot *v) { return ANY_NUMBER >> (v->type & 63) & 1; }
static inline int is_nothing(const slot *v) { return NOTHINGS >> (v->type & 63) & 1; }

/* ---- sums ----------------------------------------------------------------------------------------------------------------- */

/* What is added to a date is rounded to whole milliseconds. 0 if it is too much, or a decimal. */
static int milliseconds(const slot *v, int64_t *ms) {
  if (v->type == DOUBLE) {
    if (!(fabs(v->real) < 0x1p63)) return 0;
    *ms = (int64_t)round(v->real);
    return 1;
  }
  *ms = v->whole;
  return v->type != DECIMAL;
}

/* One after the other, for a row in which there is more than doubles and whole numbers. A null is the end, but only if nothing was wrong before it. */
static slot sum_with_others(frame *f, const node *n, uint64_t i) {
  slot sum = small_number(0);
  int is_long = 0;
  decimal d;
  for (uint32_t k = 0; k < n->n_parts; k++) {
    const slot v = known_at(f, n->parts[k])[i];
    int64_t ms;
    if (is_nothing(&v)) return null_value;
    if (v.type == DATE || sum.type == DATE) {
      const slot *date = v.type == DATE ? &v : &sum, *other = v.type == DATE ? &sum : &v;
      if (sum.type == DECIMAL || !is_a_number(other) || !milliseconds(other, &ms) || __builtin_add_overflow(date->whole, ms, &ms)) return odd_value;
      sum = (slot){ .type = DATE, .size = 8, .whole = ms };
    } else if (!is_a_number(&v)) return odd_value;
    else if (v.type == DECIMAL || sum.type == DECIMAL) {
      d = add_decimals(sum.type == DECIMAL ? d : decimal_in(&sum), decimal_in(&v));
      sum.type = DECIMAL;
    } else {
      int64_t whole;
      is_long |= v.type == INT64;
      if (v.type == DOUBLE || sum.type == DOUBLE || __builtin_add_overflow(sum.whole, v.whole, &whole)) sum = real_number(real_of(&sum) + real_of(&v));
      else sum.whole = whole;
    }
  }
  if (sum.type == DECIMAL) return decimal_number(f, n->level, &d);
  return sum.type == INT32 ? whole_number(sum.whole, is_long) : sum;
}

enum { A_REAL = 1, A_LONG = 2 };

/* A sum begins with a whole zero, and is one as long as no double has come and it has room. */
static void add_up(const frame *f, const node *n, uint64_t rows, int together, uint64_t types, slot *to) {
  double real[64];
  int64_t whole[64];
  uint8_t is[64];
  memset(real, 0, sizeof real);
  if (types == ONE_TYPE(DOUBLE)) {
    for (uint32_t k = 0; k < n->n_parts; k++) {
      const slot *v = known_at(f, n->parts[k]);
      FOR_ROWS(i, rows, together, real[i] += v[i].real;);
    }
    FOR_ROWS(i, rows, together, to[i] = real_number(real[i]););
    return;
  }
  memset(whole, 0, sizeof whole);
  memset(is, 0, sizeof is);
  for (uint32_t k = 0; k < n->n_parts; k++) {
    const slot *v = known_at(f, n->parts[k]);
    FOR_ROWS(i, rows, together, {
      int64_t sum;
      const int has_no_room = __builtin_add_overflow(whole[i], v[i].whole, &sum);
      real[i] = (is[i] & A_REAL ? real[i] : (double)whole[i]) + real_of(&v[i]);
      is[i] |= (uint8_t)((v[i].type == DOUBLE) | has_no_room | (v[i].type == INT64) << 1);
      whole[i] = sum;
    });
  }
  FOR_ROWS(i, rows, together, to[i] = number(is[i] & A_REAL, real[i], is[i] & A_LONG, whole[i]););
}

/* ---- products ----------------------------------------------------------------------------------------------------------------- */

/* As long as there are only whole numbers and they have room, a product is exact. With a double among them it is that of all as doubles, from the left. */
static slot product_with_others(frame *f, const node *n, uint64_t i) {
  slot product = small_number(1);
  double real = 1;
  int is_long = 0;
  decimal d;
  for (uint32_t k = 0; k < n->n_parts; k++) {
    const slot v = known_at(f, n->parts[k])[i];
    int64_t whole;
    if (is_nothing(&v)) return null_value;
    if (!is_a_number(&v)) return odd_value;
    if (v.type == DECIMAL || product.type == DECIMAL) {
      const decimal by = decimal_in(&v);
      if (k == 0) d = by;
      else if (!multiply_decimals(product.type == DECIMAL ? d : decimal_in(&product), by, &d)) return odd_value;
      product.type = DECIMAL;
      continue;
    }
    real *= real_of(&v);
    is_long |= v.type == INT64;
    if (v.type == DOUBLE || product.type == DOUBLE || __builtin_mul_overflow(product.whole, v.whole, &whole)) product = real_number(real);
    else product.whole = whole;
  }
  if (product.type == DECIMAL) return decimal_number(f, n->level, &d);
  return product.type == INT32 ? whole_number(product.whole, is_long) : product;
}

static void multiply_all(const frame *f, const node *n, uint64_t rows, int together, uint64_t types, slot *to) {
  double real[64];
  int64_t whole[64];
  uint8_t is[64];
  for (int i = 0; i < 64; i++) real[i] = 1;
  if (types == ONE_TYPE(DOUBLE)) {
    for (uint32_t k = 0; k < n->n_parts; k++) {
      const slot *v = known_at(f, n->parts[k]);
      FOR_ROWS(i, rows, together, real[i] *= v[i].real;);
    }
    FOR_ROWS(i, rows, together, to[i] = real_number(real[i]););
    return;
  }
  for (int i = 0; i < 64; i++) whole[i] = 1;
  memset(is, 0, sizeof is);
  for (uint32_t k = 0; k < n->n_parts; k++) {
    const slot *v = known_at(f, n->parts[k]);
    FOR_ROWS(i, rows, together, {
      int64_t product;
      const int has_no_room = __builtin_mul_overflow(whole[i], v[i].whole, &product);
      real[i] *= real_of(&v[i]);
      is[i] |= (uint8_t)((v[i].type == DOUBLE) | has_no_room | (v[i].type == INT64) << 1);
      whole[i] = product;
    });
  }
  FOR_ROWS(i, rows, together, to[i] = number(is[i] & A_REAL, real[i], is[i] & A_LONG, whole[i]););
}

/* ---- two numbers ------------------------------------------------------------------------------------------------------------------- */

static slot date(int64_t ms) { return (slot){ .type = DATE, .size = 8, .whole = ms }; }

static slot subtract(frame *f, const node *n, const slot *a, const slot *b) {
  int64_t ms;
  if (a->type == DATE && b->type == DATE) return whole_number((int64_t)((uint64_t)a->whole - (uint64_t)b->whole), 1);
  if (a->type == DATE && is_a_number(b)) {
    if (!milliseconds(b, &ms) || __builtin_add_overflow(a->whole, (int64_t)(0 - (uint64_t)ms), &ms)) return odd_value;
    return date(ms);
  }
  if (!is_a_number(a) || !is_a_number(b)) return odd_value;
  if (a->type == DECIMAL || b->type == DECIMAL) {
    decimal d = decimal_in(b);
    if (d.kind != NOT_A_NUMBER) d.is_negative ^= 1;
    d = add_decimals(decimal_in(a), d);
    return decimal_number(f, n->level, &d);
  }
  int64_t whole;
  const int is_real = a->type == DOUBLE || b->type == DOUBLE || __builtin_sub_overflow(a->whole, b->whole, &whole);
  return is_real ? real_number(real_of(a) - real_of(b)) : whole_number(whole, a->type == INT64 || b->type == INT64);
}

static int is_zero(const slot *v) {
  if (v->type != DECIMAL) return real_of(v) == 0;
  const decimal d = decimal_at(v->at);
  return d.kind == FINITE && d.digits == 0;
}

static slot divide(frame *f, const node *n, const slot *a, const slot *b) {
  decimal d;
  if (!is_a_number(a) || !is_a_number(b) || is_zero(b)) return odd_value;
  if (a->type != DECIMAL && b->type != DECIMAL) return real_number(real_of(a) / real_of(b));
  return divide_decimals(decimal_in(a), decimal_in(b), &d) ? decimal_number(f, n->level, &d) : odd_value;
}

static slot rest_of_division(frame *f, const node *n, const slot *a, const slot *b) {
  decimal d;
  if (!is_a_number(a) || !is_a_number(b) || is_zero(b)) return odd_value;
  if (a->type == DECIMAL || b->type == DECIMAL) return rest_of_decimals(decimal_in(a), decimal_in(b), &d) ? decimal_number(f, n->level, &d) : odd_value;
  if (a->type == DOUBLE || b->type == DOUBLE) return real_number(fmod(real_of(a), real_of(b)));
  return whole_number(b->whole == -1 ? 0 : a->whole % b->whole, a->type == INT64 || b->type == INT64);
}

static slot logarithm(const slot *a, const slot *b) {
  if (!is_a_number(a) || !is_a_number(b) || a->type == DECIMAL || b->type == DECIMAL) return odd_value;
  const double x = real_of(a), base = real_of(b);
  if (x <= 0 || base <= 0 || base == 1) return odd_value;
  return real_number(log(x) / log(base));
}

/* Whole numbers have whole powers as long as these have room. The last one that has is the 63rd of -2, but for those of 0, 1 and -1. */
static slot power(const slot *a, const slot *b) {
  if (!is_a_number(a) || !is_a_number(b) || a->type == DECIMAL || b->type == DECIMAL) return odd_value;
  const double x = real_of(a), y = real_of(b);
  if (x == 0 && y < 0) return odd_value;
  if (a->type != DOUBLE && b->type != DOUBLE) {
    int64_t left = b->whole, product = 1;
    if (left != 0 && a->whole >= -1 && a->whole <= 1) left = 2 + left % 2;
    if (left >= 0 && left <= 63) {
      while (left > 0 && !__builtin_mul_overflow(product, a->whole, &product)) left--;
      if (left == 0) return whole_number(product, a->type == INT64 || b->type == INT64);
    }
  }
  return real_number(pow(x, y));
}

/* ---- one number ------------------------------------------------------------------------------------------------------------------------ */

static double half_to_even(double x) {
  const double rounded = round(x);
  return fabs(x - trunc(x)) == 0.5 ? 2 * round(x / 2) : rounded;
}

static slot absolute(frame *f, const node *n, const slot *v) {
  if (v->type == DOUBLE) return real_number(fabs(v->real));
  if (v->type == DECIMAL) {
    decimal d = decimal_at(v->at);
    d.is_negative = 0;
    return decimal_number(f, n->level, &d);
  }
  return v->whole == INT64_MIN ? odd_value : whole_number(v->whole < 0 ? -v->whole : v->whole, v->type == INT64);
}

/* a function of doubles, and where it has a value */
typedef double (*of_double)(double);

static double degrees_to_radians(double x) { return x * (0x1.921fb54442d18p+1 / 180); }
static double radians_to_degrees(double x) { return x * (180 / 0x1.921fb54442d18p+1); }
static double sigmoid(double x) { return 1 / (1 + exp(-x)); }

static slot function_of(enum operator operator, const slot *v) {
  if (v->type == DECIMAL) return odd_value;
  const double x = real_of(v);
  of_double f;
  int is_odd = 0;
  switch (operator) {
    case SQRT: f = sqrt; is_odd = x < 0; break;
    case EXP: f = exp; break;
    case LN: f = log; is_odd = x <= 0; break;
    case LOG10: f = log10; is_odd = x <= 0; break;
    case SIGMOID: f = sigmoid; break;
    case SIN: f = sin; is_odd = isinf(x); break;
    case COS: f = cos; is_odd = isinf(x); break;
    case TAN: f = tan; is_odd = isinf(x); break;
    case ASIN: f = asin; is_odd = x < -1 || x > 1; break;
    case ACOS: f = acos; is_odd = x < -1 || x > 1; break;
    case ATAN: f = atan; break;
    case SINH: f = sinh; break;
    case COSH: f = cosh; break;
    case TANH: f = tanh; break;
    case ASINH: f = asinh; break;
    case ACOSH: f = acosh; is_odd = x < 1; break;
    case ATANH: f = atanh; is_odd = x < -1 || x > 1; break;
    case TO_RADIANS: f = degrees_to_radians; break;
    case TO_DEGREES: f = radians_to_degrees; break;
    default: return odd_value;
  }
  return is_odd ? odd_value : real_number(f(x));
}

/* It is not a number any more if there is no room for all digits before the point. */
static slot whole_decimal(frame *f, const node *n, const slot *v, enum rounding how) {
  decimal d = decimal_to_places(decimal_at(v->at), 0, how);
  if (d.kind != FINITE || d.power != 0) d = (decimal){ .kind = NOT_A_NUMBER };
  return decimal_number(f, n->level, &d);
}

static slot of_one(frame *f, const node *n, const slot *v) {
  if (!is_a_number(v)) return odd_value;
  switch (n->operator) {
    case ABS: return absolute(f, n, v);
    case CEIL: return v->type == DOUBLE ? real_number(ceil(v->real)) : v->type == DECIMAL ? whole_decimal(f, n, v, UPWARDS) : *v;
    case FLOOR: return v->type == DOUBLE ? real_number(floor(v->real)) : v->type == DECIMAL ? whole_decimal(f, n, v, DOWNWARDS) : *v;
    default: return function_of(n->operator, v);
  }
}

/* ---- to a number of places ----------------------------------------------------------------------------------------------------------------- */

/* A whole number of 32 bits, of any type. */
static int is_small(const slot *v, int64_t *n) {
  if (v->type == DOUBLE) {
    if (!(v->real >= -0x1p31 && v->real < 0x1p31) || v->real != trunc(v->real)) return 0;
    *n = (int64_t)v->real;
    return 1;
  }
  *n = v->whole;
  return (v->type == INT32 || v->type == INT64) && *n == (int32_t)*n;
}

typedef unsigned __int128 wide_whole;

/* A whole number, and whether there is [more] behind it, to a multiple of ten to the [zeros]. */
static wide_whole to_zeros(uint64_t n, int more, int zeros, int to_even) {
  wide_whole unit = 1;
  while (zeros-- > 0) unit *= 10;
  const wide_whole kept = n / unit, left = 2 * (n - kept * unit);
  return (kept + (to_even && (left > unit || (left == unit && (more || (kept & 1)))))) * unit;
}

/* [x] times this power of ten is below 2^53, and has room in 128 bits with all that is behind the point. The whole number that is made of it is exact, and so is the
   power: their quotient is the double nearest to the decimal. */
static double exactly(double x, int places, double unit, int to_even) {
  int power;
  wide_whole all = (uint64_t)ldexp(frexp(x, &power), 53);
  for (int i = 0; i < places; i++) all *= 10;
  const int behind = 53 - power;
  if (behind > 121) return 0;
  const wide_whole kept = all >> behind, left = all - (kept << behind), half = (wide_whole)1 << (behind - 1);
  return (double)(uint64_t)(kept + (to_even && (left > half || (left == half && (kept & 1))))) / unit;
}

/* All digits of a double count: 2.675 is a little less than that. Times a power of ten it is wrong by less than a thousandth, which does not matter but near the middle
   between two whole numbers, or near one if what is behind it goes. */
static slot double_to_places(double x, int places, int to_even) {
  double (*const rounded)(double) = to_even ? half_to_even : trunc;
  const double size = fabs(x);
  if (places == 0 || !isfinite(x)) return real_number(rounded(x));
  if (places < 0) {
    if (size >= 0x1p63) return odd_value;
    const uint64_t n = (uint64_t)size;
    return real_number(copysign((double)to_zeros(n, (double)n != size, -places, to_even), x));
  }
  double unit = 1;
  if (places > 20) return odd_value;
  for (int i = 0; i < places; i++) unit *= 10;
  const double scaled = x * unit;
  if (fabs(scaled) < 1e12 && rounded(scaled - 0.001) == rounded(scaled + 0.001)) return real_number(rounded(scaled) / unit);
  /* with more digits before the point there are none behind it that could go, or not all of them have room */
  return fabs(scaled) < 0x1p53 ? real_number(copysign(exactly(size, places, unit, to_even), x)) : to_even ? real_number(x) : odd_value;
}

static slot rounded_to_places(frame *f, const node *n, const slot *v, const slot *to) {
  const int to_even = n->operator == ROUND;
  int64_t places = 0;
  if (!is_a_number(v)) return odd_value;
  if (to && is_nothing(to)) return null_value;
  if ((to && !is_small(to, &places)) || places < -20 || places > 100) return odd_value;
  if (v->type == DOUBLE) return double_to_places(v->real, (int)places, to_even);
  if (v->type == DECIMAL) {
    const decimal d = decimal_to_places(decimal_at(v->at), (int)places, to_even ? HALF_TO_EVEN : TO_ZERO);
    return decimal_number(f, n->level, &d);
  }
  if (places >= 0) return *v;
  const wide_whole size = to_zeros(v->whole < 0 ? 0 - (uint64_t)v->whole : (uint64_t)v->whole, 0, (int)-places, to_even);
  if (size > INT64_MAX) return odd_value;
  return whole_number(v->whole < 0 ? -(int64_t)size : (int64_t)size, v->type == INT64);
}

/* ---- all of them ----------------------------------------------------------------------------------------------------------------------------- */

static slot arc_of(const slot *y, const slot *x) {
  if (!is_a_number(y)) return odd_value;
  if (is_nothing(x)) return null_value;
  if (!is_a_number(x) || y->type == DECIMAL || x->type == DECIMAL) return odd_value;
  return real_number(atan2(real_of(y), real_of(x)));
}

static slot of_two(frame *f, const node *n, const slot *a, const slot *b) {
  switch (n->operator) {
    case SUBTRACT: return subtract(f, n, a, b);
    case DIVIDE: return divide(f, n, a, b);
    case MOD: return rest_of_division(f, n, a, b);
    case LOG: return logarithm(a, b);
    case POW: return power(a, b);
    case ATAN2: return arc_of(a, b);
    default: return rounded_to_places(f, n, a, b);
  }
}

static slot of_some(frame *f, const node *n, uint64_t i) {
  if (n->operator == ADD) return sum_with_others(f, n, i);
  if (n->operator == MULTIPLY) return product_with_others(f, n, i);
  const slot *v = &known_at(f, n->parts[0])[i];
  if (n->n_parts > 1) return of_two(f, n, v, &known_at(f, n->parts[1])[i]);
  return n->operator == ROUND || n->operator == TRUNC ? rounded_to_places(f, n, v, NULL) : of_one(f, n, v);
}

/* Many at once: numbers that are no decimals. False if this operator is not for it. */
static int do_many(const frame *f, const node *n, uint64_t rows, int together, uint64_t types, slot *to) {
  const slot *a = known_at(f, n->parts[0]), *b = n->n_parts > 1 ? known_at(f, n->parts[1]) : NULL;
  switch (n->operator) {
    case ADD: add_up(f, n, rows, together, types, to); return 1;
    case MULTIPLY: multiply_all(f, n, rows, together, types, to); return 1;
    case SUBTRACT:
      FOR_ROWS(i, rows, together, {
        int64_t whole;
        const int has_no_room = __builtin_sub_overflow(a[i].whole, b[i].whole, &whole);
        const int is_real = (a[i].type == DOUBLE) | (b[i].type == DOUBLE), is_long = (a[i].type == INT64) | (b[i].type == INT64);
        to[i] = number(is_real | has_no_room, real_of(&a[i]) - real_of(&b[i]), is_long, whole);
      });
      return 1;
    case DIVIDE:
      FOR_ROWS(i, rows, together, {
        const double by = real_of(&b[i]);
        to[i] = real_number(real_of(&a[i]) / by);
        to[i].type = by == 0 ? ODD : DOUBLE;
      });
      return 1;
    case FLOOR: FOR_ROWS(i, rows, together, { to[i] = a[i].type == DOUBLE ? real_number(floor(a[i].real)) : a[i]; }); return 1;
    case CEIL: FOR_ROWS(i, rows, together, { to[i] = a[i].type == DOUBLE ? real_number(ceil(a[i].real)) : a[i]; }); return 1;
    default: return 0;
  }
}

int compute_number(frame *f, const node *n, state *s, uint64_t rows) {
  const int until_null = n->operator == ADD || n->operator == MULTIPLY || n->operator == ROUND || n->operator == TRUNC || n->operator == ATAN2;
  arguments a;
  if (!have_arguments(f, n, rows, NUMBERS, until_null, &a)) return 0;
  slot *to = room_of(f, s);
  if (!to) return 0;
  if (a.usual && do_many(f, n, a.usual, all_together(s, a.usual), a.types & NUMBERS, to)) settle(s, a.usual, types_among(to, a.usual));
  else a.others |= a.usual;
  settle(s, a.nulls | a.odd, put_for(to, a.nulls, null_value) | put_for(to, a.odd, odd_value));
  /* one by one, and each of them stays if it has to stop */
  for_each_bit(i, a.others) {
    if (f->work > f->much_work) return stop(f, PAUSE);
    const slot v = of_some(f, n, i);
    if (f->why != DONE) return 0;
    to[i] = v;
    settle(s, 1ull << i, ONE_TYPE(v.type));
    f->work += 4;
  }
  return 1;
}
