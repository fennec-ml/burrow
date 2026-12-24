/* Sums: Query.Total does the same with the same numbers. */

#ifndef BURROW_TOTAL_H
#define BURROW_TOTAL_H

#include "decimal.h"
#include "order.h"

/* Decimals have a sum of their own, which is there once one has come. */
typedef struct { decimal sum; uint64_t numbers; } decimals;

/* A sum, what rounding took from it, and the same without that care, which knows infinities. How many numbers there were but for decimals, and of which
   kinds. */
typedef struct { double sum, lost, plain; uint64_t numbers : 62, longs : 1, doubles : 1; decimals *decimals; } total;

static inline void add_double(total *t, double x) {
  const double sum = t->sum, part = x + t->lost, taken = t->lost - (part - x), whole = sum + part, back = whole - sum;
  t->sum = whole;
  t->lost = taken + (sum - (whole - back) + (part - back));
  t->plain += x;
}

/* A double does not hold all digits of an int64: so it is two numbers, what is left without its high half, and that. */
static inline double high_half(int64_t n) { return (double)(n / (1ll << 32) * (1ll << 32)); }
static inline double low_half(int64_t n) { return (double)(n % (1ll << 32)); }
static inline void add_long(total *t, int64_t n) { add_double(t, low_half(n)); add_double(t, high_half(n)); }

/* What is no number does not count, and a decimal does so elsewhere. */
static inline void add_number(total *t, const slot *s) {
  switch (s->type) {
    case DOUBLE: add_double(t, s->real); t->doubles = 1; break;
    case INT32: add_double(t, (double)s->whole); break;
    case INT64: add_long(t, s->whole); t->longs = 1; break;
    default: return;
  }
  t->numbers++;
}

/* The same with decimals, which have their sum [d] from the first one on. */
static inline void add_any(total *t, const slot *s, decimals *d) {
  if (s->type != DECIMAL) { add_number(t, s); return; }
  t->decimals = d;
  d->sum = add_decimals(d->sum, decimal_at(s->at));
  d->numbers++;
}

/* What it comes to without its decimals, as Total.sum has it: a double, if there was one, or else a whole number, if there is one so large. What is no number
   has always the same bits. */
static inline double double_in(const total *t) { return t->sum == t->sum ? t->sum : t->plain == t->plain ? t->plain : __builtin_nan(""); }
static inline slot sum_in(const total *t) {
  const int is_too_large = !((t->sum < 0x1p63 || (t->sum == 0x1p63 && t->lost < 0)) && (t->sum > -0x1p63 || (t->sum == -0x1p63 && t->lost >= 0)));
  if (t->doubles || is_too_large) return (slot){ .type = DOUBLE, .size = 8, .real = double_in(t) };
  const uint64_t high = t->sum == 0x1p63 ? 1ull << 63 : (uint64_t)(int64_t)t->sum;
  const int64_t n = (int64_t)(high + (uint64_t)(int64_t)t->lost);
  const int is_long = t->longs || n != (int32_t)n;
  return (slot){ .type = is_long ? INT64 : INT32, .size = is_long ? 8 : 4, .whole = n };
}

/* The same with its decimals, of which there are some. Whole numbers are what they are, and of doubles, and of what they have lost, 34 digits count. */
static inline decimal decimal_sum_in(const total *t) {
  const double sum = double_in(t);
  decimal others;
  if (!t->doubles && sum < 0x1p100 && sum > -0x1p100) {
    const __int128 whole = (__int128)t->sum + (__int128)t->lost;
    others = (decimal){ .digits = (wide)(whole < 0 ? -whole : whole), .is_negative = whole < 0 };
  } else others = sum - sum == 0 ? add_decimals(decimal_nearest_to(sum), decimal_nearest_to(t->lost)) : decimal_of_double(sum);
  return add_decimals(t->decimals->sum, others);
}

/* What becomes of it: its sum, or the average, which is null if there are no numbers. If it is a decimal it is [d], and has no bytes yet. */
static inline slot total_in(const total *t, int is_mean, decimal *d) {
  if (t->decimals) {
    *d = decimal_sum_in(t);
    if (is_mean) *d = divide_decimals(*d, decimal_of_long((int64_t)(t->numbers + t->decimals->numbers)));
    return (slot){ .type = DECIMAL, .size = 16 };
  }
  if (!is_mean) return sum_in(t);
  return t->numbers ? (slot){ .type = DOUBLE, .size = 8, .real = double_in(t) / (double)t->numbers } : (slot){ .type = NOTHING, .at = (bytes) "" };
}

/* Many doubles for one total, without counting them. The first one does nothing and is 0 if they have to be added one after the other. */
enum { AT_ONCE = 512, A_FEW = 8 };
int add_at_once(total *t, const double *x, uint32_t n);

static inline void add_doubles(total *t, const double *x, uint32_t n) {
  if (n < A_FEW || !add_at_once(t, x, n)) for (uint32_t i = 0; i < n; i++) add_double(t, x[i]);
}

#endif
