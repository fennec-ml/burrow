/* Sine.sin and Sine.cos, to the last digit. */

#ifndef BURROW_SINE_H
#define BURROW_SINE_H

#include <math.h>
#include <stdint.h>

typedef struct { double sin, cos; } turn;

static inline turn turned(double x) {
  const double whole = 0x1.8p52, n = whole + x * (2 / M_PI) - whole;
  const double most = x - n * 0x1.921fb544p+0, second = n * 0x1.0b4611a6p-34, left = most - second;
  const double third = n * 0x1.3198a2e037073p-69 - (most - left - second);
  const double high = left - third, low = left - high - third, z = high * high;

  double sum = -1. / 6 + z * (1. / 120 + z * (-1. / 5040 + z * (1. / 362880 + z * (-1. / 39916800 + z * (1. / 6227020800 + z * (-1. / 1307674368000 + z * (1. / 355687428096000)))))));
  const double s = high + (high * z * sum + low * (1 - 0.5 * z));

  sum = 1. / 24 + z * (-1. / 720 + z * (1. / 40320 + z * (-1. / 3628800 + z * (1. / 479001600 + z * (-1. / 87178291200 + z * (1. / 20922789888000))))));
  const double half = 0.5 * z, one = 1 - half, c = one + (1 - one - half + (z * z * sum - high * low));

  const int64_t quarters = (int64_t)n;
  const double sine = quarters & 1 ? c : s, cosine = quarters & 1 ? s : c;
  return (turn){ quarters & 2 ? -sine : sine, (quarters + 1) & 2 ? -cosine : cosine };
}

#endif
