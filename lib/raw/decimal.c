#include "decimal.h"

#include <float.h>
#include <math.h>

enum { KEPT = 34 /* digits */, LEAST = -6176, MOST = 6111 /* powers */, ROOM = 37 /* digits that two bits less than a [wide] have room for */ };

#define TENS(a) (a), (a) * 10, (a) * 100, (a) * 1000, (a) * 10000
#define E10 ((wide)10000000000)
static const wide tens[MOST_DIGITS] = {
  TENS((wide)1), TENS((wide)100000), TENS(E10), TENS(E10 * 100000), TENS(E10 * E10), TENS(E10 * E10 * 100000), TENS(E10 * E10 * E10),
  E10 * E10 * E10 * 100000, E10 * E10 * E10 * 1000000, E10 * E10 * E10 * 10000000, E10 * E10 * E10 * 100000000
};

/* how many digits it has; 0 has one */
static inline int size_of(wide n) {
  const uint64_t high = (uint64_t)(n >> 64), low = (uint64_t)n | 1;
  const int bits = high ? 128 - __builtin_clzll(high) : 64 - __builtin_clzll(low), least = bits * 1233 >> 12;
  return least + ((n | 1) >= tens[least]);
}

/* ---- as bytes and as text -------------------------------------------------------------------------------- */

/* The sign, 14 bits of the power, and 113 of the digits. More digits than there may be count as zero, and there is another form for them, which has two ones
   behind the sign, and then the power. */
enum { DIGITS_ABOVE = 49, OTHER_ABOVE = 47, BIAS = -LEAST };

decimal decimal_at(bytes p) {
  const uint64_t low = load64(p), high = load64(p + 8);
  const int is_other = (high >> 61 & 3) == 3;
  const uint8_t is_negative = (uint8_t)(high >> 63);
  if (is_other && (high >> 59 & 3) == 3) return high >> 58 & 1 ? (decimal){ .kind = NOT_A_NUMBER } : (decimal){ .kind = INFINITE, .is_negative = is_negative };
  const wide digits = (wide)(high & ((1ull << DIGITS_ABOVE) - 1)) << 64 | low;
  return (decimal){ is_other || digits >= tens[KEPT] ? 0 : digits, (int32_t)(high >> (is_other ? OTHER_ABOVE : DIGITS_ABOVE) & 0x3fff) - BIAS, is_negative, FINITE };
}

void put_decimal(uint8_t *to, const decimal *d) {
  uint64_t low = 0, high;
  if (d->kind == NOT_A_NUMBER) high = 31ull << 58;
  else if (d->kind == INFINITE) high = 15ull << 59;
  else high = (uint64_t)(d->power + BIAS) << DIGITS_ABOVE | (uint64_t)(d->digits >> 64), low = (uint64_t)d->digits;
  high |= (uint64_t)d->is_negative << 63;
  low = little64(low);
  high = little64(high);
  memcpy(to, &low, 8);
  memcpy(to + 8, &high, 8);
}

int decimal_of_text(bytes p, size_t size, decimal *d) {
  const bytes end = p + size;
  int digits = 0, behind = 0, power = 0, seen = 0;
  if (size == 3 && memcmp(p, "NaN", 3) == 0) { *d = (decimal){ .kind = NOT_A_NUMBER }; return 1; }
  *d = (decimal){ .is_negative = p < end && *p == '-' };
  if (d->is_negative) p++;
  if (end - p == 8 && memcmp(p, "Infinity", 8) == 0) { d->kind = INFINITE; return 1; }
  for (int point = 0; p < end && *p != 'E'; p++) {
    if (*p == '.' && !point) { point = 1; continue; }
    const uint8_t digit = (uint8_t)(*p - '0');
    if (digit > 9 || (digits += digits > 0 || digit > 0) > KEPT) return 0;
    d->digits = d->digits * 10 + digit;
    behind += point;
    seen = 1;
  }
  if (!seen || behind > -LEAST) return 0;
  if (p < end) {
    const int down = ++p < end && *p == '-';
    if (p < end && (*p == '-' || *p == '+')) p++;
    if (p == end || end - p > 4) return 0;
    for (; p < end; p++) {
      if ((uint8_t)(*p - '0') > 9) return 0;
      power = power * 10 + *p - '0';
    }
    if (down) power = -power;
  }
  d->power = power - behind;
  return d->power >= LEAST && d->power <= MOST;
}

decimal decimal_of_long(int64_t n) { return (decimal){ .digits = n < 0 ? 0 - (uint64_t)n : (uint64_t)n, .is_negative = n < 0 }; }

int spell_digits(wide n, char to[MOST_DIGITS]) {
  const int size = size_of(n);
  int left = size;
  /* a [wide] takes long to divide, and so it is that but once or twice */
  while (left > 0) {
    const wide rest = n / tens[18];
    uint64_t part = (uint64_t)(n - rest * tens[18]);
    for (int i = 0; i < 18 && left > 0; i++, part /= 10) to[--left] = (char)('0' + part % 10);
    n = rest;
  }
  return size;
}

int spell_decimal(const decimal *d, char to[LONGEST_SPELLED]) {
  char *p = to, digits[MOST_DIGITS];
  if (d->kind == NOT_A_NUMBER) { memcpy(to, "NaN", 3); return 3; }
  if (d->is_negative) *p++ = '-';
  if (d->kind == INFINITE) { memcpy(p, "Infinity", 8); return (int)(p + 8 - to); }
  const int size = d->digits ? spell_digits(d->digits, digits) : (digits[0] = '0', 1), first = d->power + size - 1;
  /* those before the point, if it is written without a power */
  int before = d->power == 0 ? size : d->power < 0 && first >= -6 ? first + 1 : 1;
  const int has_power = d->power > 0 || first < -6;
  if (before <= 0) {
    *p++ = '0', *p++ = '.';
    for (; before < 0; before++) *p++ = '0';
  } else {
    memcpy(p, digits, (size_t)before);
    p += before;
    if (before < size) *p++ = '.';
  }
  memcpy(p, digits + before, (size_t)(size - before));
  p += size - before;
  if (has_power) {
    char power[MOST_DIGITS];
    const int n = first ? spell_digits((wide)(first < 0 ? -first : first), power) : (power[0] = '0', 1);
    *p++ = 'E', *p++ = first < 0 ? '-' : '+';
    memcpy(p, power, (size_t)n);
    p += n;
  }
  return (int)(p - to);
}

/* ---- arithmetic --------------------------------------------------------------------------------------------- */

/* As near as 34 digits can be to n, and to a little more than that if there is a [rest]: then n has 36 digits at least. */
static decimal rounded(wide n, int power, int rest, int is_negative) {
  const int extra = size_of(n) - KEPT;
  if (extra > 0) {
    const wide by = tens[extra], kept = n / by, left = n - kept * by, half = by / 2;
    n = kept + (left > half || (left == half && (rest || (kept & 1))));
    power += extra;
    if (n == tens[KEPT]) { n = tens[KEPT - 1]; power++; }
    if (power > MOST) return (decimal){ .is_negative = (uint8_t)is_negative, .kind = INFINITE };
  }
  return (decimal){ n, power, (uint8_t)is_negative, FINITE };
}

decimal add_decimals(decimal a, decimal b) {
  if (a.kind != FINITE || b.kind != FINITE) {
    if (a.kind == NOT_A_NUMBER || b.kind == NOT_A_NUMBER || (a.kind == b.kind && a.is_negative != b.is_negative)) return (decimal){ .kind = NOT_A_NUMBER };
    return a.kind == INFINITE ? a : b;
  }
  if (a.power < b.power) { const decimal other = a; a = b; b = other; }
  /* a gets zeros until it has the power of b, and if there is no room for so many, b loses digits */
  int rest = 0;
  if (a.power > b.power && a.digits > 0) {
    const int room = ROOM - size_of(a.digits), all = a.power - b.power, zeros = all < room ? all : room, less = all - zeros;
    a.digits *= tens[zeros];
    if (less > 0) {
      const wide by = less < KEPT ? tens[less] : 0, kept = by ? b.digits / by : 0;
      rest = kept * by != b.digits;
      b.digits = kept;
      b.power += less;
    }
  }
  if (a.is_negative == b.is_negative) return rounded(a.digits + b.digits, b.power, rest, a.is_negative);
  if (a.digits == b.digits) return (decimal){ .power = b.power };
  return a.digits > b.digits ? rounded(a.digits - b.digits - (wide)rest, b.power, rest, a.is_negative) : rounded(b.digits - a.digits, b.power, 0, b.is_negative);
}

int compare_decimals(decimal a, decimal b) {
  if (a.kind != FINITE || b.kind != FINITE) {
    const int x = a.kind == NOT_A_NUMBER ? 0 : a.kind == FINITE ? 2 : a.is_negative ? 1 : 3, y = b.kind == NOT_A_NUMBER ? 0 : b.kind == FINITE ? 2 : b.is_negative ? 1 : 3;
    return (x > y) - (x < y);
  }
  if (a.digits == 0) return b.digits == 0 ? 0 : b.is_negative ? 1 : -1;
  if (b.digits == 0 || a.is_negative != b.is_negative) return a.is_negative ? -1 : 1;
  int c = 0;
  if (a.power != b.power) {
    /* first where the digits begin, and if that is the same place, with zeros behind the shorter ones */
    const int m = size_of(a.digits), n = size_of(b.digits);
    c = (a.power + m > b.power + n) - (a.power + m < b.power + n);
    if (m < n) a.digits *= tens[n - m]; else b.digits *= tens[m - n];
  }
  if (!c) c = (a.digits > b.digits) - (a.digits < b.digits);
  return a.is_negative ? -c : c;
}

/* A number times the inverse of five is a fifth of it, if it has one, and otherwise more than any fifth. So nothing is divided, and an even one that has a tenth
   has it when the lowest bit, which is 0, has gone round to the highest place. */
decimal without_zeros(decimal d) {
  const wide inverse = (wide)0xccccccccccccccccull << 64 | 0xcccccccccccccccdull, most = ~(wide)0 / 10;
  while (d.digits) {
    const wide fifth = d.digits * inverse, tenth = fifth >> 1 | fifth << 127;
    if (tenth > most) break;
    d.digits = tenth;
    d.power++;
  }
  return d;
}

/* ---- among other numbers ---------------------------------------------------------------------------------------- */

/* A double has 53 bits, and the first of them has a power of two from -1022 to 1023; below that there are fewer bits. */
enum { BITS = 53, HALFWAY = 1023 };

/* the greatest double that is not greater than what these words say, the highest first, divided by two to the [shift] */
static int of_words(const uint64_t *w, int n, int shift, double *f) {
  int i = 0;
  while (w[i] == 0) i++;
  const int zeros = __builtin_clzll(w[i]), power = 64 * (n - i) - 1 - zeros - shift;
  const uint64_t next = i + 1 < n ? w[i + 1] : 0, first = zeros ? w[i] << zeros | next >> (64 - zeros) : w[i];
  if (power > HALFWAY) { *f = DBL_MAX; return BETWEEN; }
  const int less = 64 - BITS + (power <= -HALFWAY ? 1 - HALFWAY - power : 0);
  const uint64_t kept = less < 64 ? first >> less : 0;
  int rest = less < 64 ? kept << less != first : 1;
  rest |= (zeros ? next << zeros : next) != 0;
  for (int k = i + 2; k < n; k++) rest |= w[k] != 0;
  /* the first bit is not written down, but adds one to the power */
  const uint64_t bits = ((uint64_t)(power <= -HALFWAY ? 0 : power + HALFWAY - 1) << (BITS - 1)) + kept;
  memcpy(f, &bits, 8);
  return rest ? BETWEEN : ITSELF;
}

/* so many times five has room in 64 bits */
enum { FIVES = 27 };
static inline uint64_t some_fives(int left) { const int some = left < FIVES ? left : FIVES; return (uint64_t)(tens[some] >> some); }

static void multiply(uint64_t *w, int n, uint64_t by) {
  uint64_t more = 0;
  for (int i = n; i-- > 0;) {
    const wide all = (wide)w[i] * by + more;
    w[i] = (uint64_t)all;
    more = (uint64_t)(all >> 64);
  }
}

static void divide(uint64_t *w, int n, uint64_t by) {
  uint64_t left = 0;
  for (int i = 0; i < n; i++) {
    const wide all = (wide)left << 64 | w[i];
    w[i] = (uint64_t)(all / by);
    left = (uint64_t)(all - (wide)w[i] * by);
  }
}

int double_below(const decimal *d, double *f) {
  static const double exact_tens[] = { 1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14, 1e15, 1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22 };
  const int below = -d->power, end = d->power + size_of(d->digits);
  if (d->digits == 0) { *f = 0; return ITSELF; }
  if (d->digits < 1ull << BITS && below >= 0 && below <= 22) {
    /* the nearest double, for both of these are exact, and then on which side of it the number is */
    const double near = (double)(uint64_t)d->digits / exact_tens[below];
    uint64_t bits;
    memcpy(&bits, &near, 8);
    const int shift = HALFWAY + BITS - 1 - (int)(bits >> (BITS - 1));
    const wide itself = d->digits << shift, other = tens[below] * ((bits & ((1ull << (BITS - 1)) - 1)) | 1ull << (BITS - 1));
    bits -= other > itself;
    memcpy(f, &bits, 8);
    return other == itself ? ITSELF : BETWEEN;
  }
  /* it is from a tenth of ten to the [end] up to that */
  if (end > 309) { *f = DBL_MAX; return BETWEEN; }
  if (end < -323) { *f = 0; return BETWEEN; }
  uint64_t w[20] = { 0 };
  if (below <= 0) {
    const int n = -below <= FIVES ? 4 : 17;
    w[n - 2] = (uint64_t)(d->digits >> 64);
    w[n - 1] = (uint64_t)d->digits;
    for (int left = -below; left > 0; left -= FIVES) multiply(w, n, some_fives(left));
    return of_words(w, n, below, f);
  }
  /* It gets so many bits behind it that one of them is set if something is left: that is no less than one divided by all these fives. */
  const int n = below <= 2 * FIVES ? 5 : 20;
  w[0] = (uint64_t)(d->digits >> 64);
  w[1] = (uint64_t)d->digits;
  for (int left = below; left > 0; left -= FIVES) divide(w, n, some_fives(left));
  return of_words(w, n, 64 * (n - 2) + below, f);
}

int whole_below(const decimal *d, int64_t *n) {
  wide all = d->digits;
  int what = ITSELF;
  if (d->power > 0) {
    if (all > 0 && d->power + size_of(all) > 19) return BEYOND;
    if (all > 0) all *= tens[d->power];
  } else if (d->power < 0) {
    const wide by = -d->power < MOST_DIGITS ? tens[-d->power] : 0;
    all = by ? all / by : 0;
    if (all * by != d->digits) what = BETWEEN;
  }
  if (all > INT64_MAX) return BEYOND;
  *n = (int64_t)all;
  return what;
}

int compare_with_double(const decimal *d, double f) {
  double below;
  if (d->kind != FINITE || !isfinite(f)) return compare_decimals(*d, (decimal){ .kind = f != f ? NOT_A_NUMBER : isinf(f) ? INFINITE : FINITE, .is_negative = f < 0 });
  if (d->digits == 0) return (f < 0) - (f > 0);
  if (d->is_negative ? f >= 0 : f <= 0) return d->is_negative ? -1 : 1;
  const int what = double_below(d, &below);
  const double other = fabs(f);
  const int c = below < other ? -1 : below > other || what == BETWEEN ? 1 : 0;
  return d->is_negative ? -c : c;
}
