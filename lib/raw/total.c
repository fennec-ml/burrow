#include "total.h"

#include <math.h>

/* Each add_double has to wait for what the one before it left: fifteen cycles, in which eight numbers could be added that do not wait for each other. But a sum
   and what it has lost have so many digits together that hardly ever anything is really lost, and then no order counts. So this adds many side by side where it
   can show that every bit comes out as if they had been added one after the other.

   It can if all of them, and the total before, are multiples of one power of two, their step, and come to no more than 2^102 steps without their signs. After
   each add_double [lost] is at most 2^-52 of that, which is 2^50 steps, and what is computed on the way, all of it whole steps, fits into 53 bits: [sum] and
   [lost] are the exact sum. Only which of two neighbours [sum] is can depend on the order, and only on the last number, for that lost something when it met
   [lost], at most one of its own last digits. If so much could take the exact sum over the middle between the two, somebody has to add them in their order. */

static inline uint64_t bits_of(double x) { uint64_t bits; memcpy(&bits, &x, 8); return bits; }
static inline double real_of(uint64_t bits) { double x; memcpy(&x, &bits, 8); return x; }

/* The bits of a double begin with its power of two, which counts from 1 on, and has 52 digits behind it. Below 1 there is nothing exact here, and so 0. */
enum { DIGITS = 52, POWERS = 2047 };
static inline int power_in(double x) { return (int)(bits_of(x) >> DIGITS & POWERS); }
static inline double power(int n) { return n < 1 ? 0 : real_of((uint64_t)n << DIGITS); }

/* the largest power of two that a number is a multiple of */
static inline double step_of(double x) {
  return x == 0 ? INFINITY : power_in(x) == 0 ? 0 : power(power_in(x) - DIGITS + __builtin_ctzll(bits_of(x) | 1ull << DIGITS));
}

/* the sum of two numbers, and exactly what its rounding took */
static inline double add_two(double a, double b, double *taken) {
  const double sum = a + b, back = sum - a;
  *taken = (a - (sum - back)) + (b - back);
  return sum;
}

/* Numbers that come to [high] and [low] exactly, and without their signs to no more than [all]. */
static int add_exactly(total *t, double high, double low, double step, double all, double last) {
  double a = t->sum, b = t->lost, first, second;
  step = fmin(step, fmin(step_of(a), step_of(b)));
  if (!(fabs(a) + fabs(b) + all <= 0x1p102 * step && fabs(b) <= 0x1p52 * step)) return 0;
  a = add_two(a, add_two(high, b, &first), &second);
  b = first + second;
  a = add_two(a, add_two(low, b, &first), &second);
  a = add_two(a, first + second, &b);
  double digit = power(power_in(last) - DIGITS);
  if (digit < step) digit = 0;
  if (a + (b + digit) != a || a + (b - digit) != a) return 0;
  t->sum = a;
  t->lost = b;
  /* nobody asks for this one unless the sum is no number, and then neither is this, whatever its last digits were */
  t->plain += high + low;
  return 1;
}

int add_at_once(total *t, const double *x, uint32_t n) {
  enum { SIDE_BY_SIDE = 8, BITS = 9 /* of AT_ONCE */ };
  if (n == 0) return 1;
  uint64_t most = 0, least = ~0ull;
  for (uint32_t i = 0; i < n; i++) {
    const uint64_t bits = bits_of(x[i]) & INT64_MAX;
    most = bits > most ? bits : most;
    least = bits - 1 < least ? bits - 1 : least; /* a zero does not count */
  }
  if (most == 0) return add_exactly(t, 0, 0, INFINITY, 0, 0);
  const int largest = (int)(most >> DIGITS), smallest = (int)((least + 1) >> DIGITS);
  if (smallest <= DIGITS || largest > POWERS - 1 - 2 * BITS || largest - smallest > DIGITS + 1 - 2 * BITS) return 0;
  /* Next to so large a number each loses what is below a certain digit. So it is two, and neither the first parts nor the second ones come to more than 53 bits. */
  const double large = 1.5 * power(largest + 1 + BITS);
  double highs[SIDE_BY_SIDE] = { 0 }, lows[SIDE_BY_SIDE] = { 0 }, high = 0, low = 0;
  uint64_t rests[SIDE_BY_SIDE] = { 0 }, any = 0;
  uint32_t i = 0;
  for (; i + SIDE_BY_SIDE <= n; i += SIDE_BY_SIDE)
    for (int k = 0; k < SIDE_BY_SIDE; k++) {
      const double part = (large + x[i + k]) - large, rest = x[i + k] - part;
      highs[k] += part;
      lows[k] += rest;
      rests[k] |= bits_of(rest);
    }
  for (; i < n; i++) {
    const double part = (large + x[i]) - large, rest = x[i] - part;
    high += part;
    low += rest;
    any |= bits_of(rest);
  }
  for (int k = 0; k < SIDE_BY_SIDE; k++) { high += highs[k]; low += lows[k]; any |= rests[k]; }
  return add_exactly(t, high, low, power((any ? smallest : largest + 1 + BITS) - DIGITS), n * power(largest + 1), x[n - 1]);
}
