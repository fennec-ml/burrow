#include "decimal.h"

#include <float.h>
#include <limits.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

enum { KEPT = 34 /* digits */, LEAST = -6176, MOST = 6111 /* powers */, ROOM = 37 /* digits that two bits less than a [wide] have room for */ };

#define TENS(a) (a), (a) * 10, (a) * 100, (a) * 1000, (a) * 10000
#define E10 ((wide)10000000000)
static const wide tens[MOST_DIGITS] = {
  TENS((wide)1), TENS((wide)100000), TENS(E10), TENS(E10 * 100000), TENS(E10 * E10), TENS(E10 * E10 * 100000), TENS(E10 * E10 * E10),
  E10 * E10 * E10 * 100000, E10 * E10 * E10 * 1000000, E10 * E10 * E10 * 10000000, E10 * E10 * E10 * 100000000
};

static const decimal no_number = { .kind = NOT_A_NUMBER };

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
  if (is_other && (high >> 59 & 3) == 3) return high >> 58 & 1 ? no_number : (decimal){ .kind = INFINITE, .is_negative = is_negative };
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
  if (size == 3 && memcmp(p, "NaN", 3) == 0) { *d = no_number; return 1; }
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

/* As near to n as 34 digits and the powers that there are can be, and to a little more than n if there is a [rest]: then it has more digits than that. */
static inline decimal rounded(wide n, int power, int rest, int is_negative) {
  if (n < tens[KEPT] && power >= LEAST && power <= MOST) return (decimal){ n, power, (uint8_t)is_negative, FINITE }; /* as nearly always */
  const int longer = size_of(n) - KEPT, below = LEAST - power, extra = longer > below ? longer : below;
  if (extra > 0) {
    /* more digits than any n has: then it is less than half of the one that is left */
    const wide by = extra < MOST_DIGITS ? tens[extra] : 0, kept = by ? n / by : 0, left = n - kept * by, half = by / 2;
    n = kept + (by && (left > half || (left == half && (rest || (kept & 1)))));
    power += extra;
    if (n == tens[KEPT]) { n = tens[KEPT - 1]; power++; }
  }
  if (power > MOST) {
    /* zeros behind it do the same, as many as there is room for */
    if (n && size_of(n) + power - MOST > KEPT) return (decimal){ .is_negative = (uint8_t)is_negative, .kind = INFINITE };
    if (n) n *= tens[power - MOST];
    power = MOST;
  }
  return (decimal){ n, power, (uint8_t)is_negative, FINITE };
}

decimal add_decimals(decimal a, decimal b) {
  if (a.kind != FINITE || b.kind != FINITE) {
    if (a.kind == NOT_A_NUMBER || b.kind == NOT_A_NUMBER || (a.kind == b.kind && a.is_negative != b.is_negative)) return no_number;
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

/* Without the zeros at its end, up to this power. A number times the inverse of five is a fifth of it, if it has one, and otherwise more than any fifth. So
   nothing is divided, and an even one that has a tenth has it when the lowest bit, which is 0, has gone round to the highest place. */
static decimal shorter(decimal d, int up_to) {
  const wide inverse = (wide)0xccccccccccccccccull << 64 | 0xcccccccccccccccdull, most = ~(wide)0 / 10;
  while (d.digits && d.power < up_to) {
    const wide fifth = d.digits * inverse, tenth = fifth >> 1 | fifth << 127;
    if (tenth > most) break;
    d.digits = tenth;
    d.power++;
  }
  return d;
}

decimal without_zeros(decimal d) { return shorter(d, INT_MAX); }

static inline int is_zero(const decimal *d) { return d->kind == FINITE && !d->digits; }

decimal multiply_decimals(decimal a, decimal b) {
  const int is_negative = a.is_negative != b.is_negative, power = a.power + b.power;
  if (a.kind != FINITE || b.kind != FINITE) {
    if (a.kind == NOT_A_NUMBER || b.kind == NOT_A_NUMBER || is_zero(&a) || is_zero(&b)) return no_number;
    return (decimal){ .kind = INFINITE, .is_negative = (uint8_t)is_negative };
  }
  if (!((a.digits | b.digits) >> 64)) return rounded(a.digits * b.digits, power, 0, is_negative);
  /* each is two halves of 17 digits, and what comes of them is two halves of 34 */
  const wide half = tens[KEPT / 2], high_a = a.digits / half, low_a = a.digits % half, high_b = b.digits / half, low_b = b.digits % half;
  const wide middle = high_a * low_b + low_a * high_b;
  wide high = high_a * high_b + middle / half, low = low_a * low_b + middle % half * half;
  if (low >= tens[KEPT]) { low -= tens[KEPT]; high++; }
  if (!high) return rounded(low, power, 0, is_negative);
  const int free = ROOM - size_of(high), zeros = free < KEPT ? free : KEPT;
  const wide by = tens[KEPT - zeros], kept = low / by;
  return rounded(high * tens[zeros] + kept, power + KEPT - zeros, kept * by != low, is_negative);
}

/* An exact quotient has no more zeros at its end than the powers of both ask for. */
decimal divide_decimals(decimal a, decimal b) {
  const int is_negative = a.is_negative != b.is_negative, wanted = a.power - b.power;
  if (a.kind == NOT_A_NUMBER || b.kind == NOT_A_NUMBER || (a.kind == INFINITE && b.kind == INFINITE) || (is_zero(&a) && is_zero(&b))) return no_number;
  if (a.kind == INFINITE || is_zero(&b)) return (decimal){ .kind = INFINITE, .is_negative = (uint8_t)is_negative };
  if (b.kind == INFINITE) return (decimal){ .power = LEAST, .is_negative = (uint8_t)is_negative };
  /* First a few digits more, for most of those that end do it soon, and then as many as there is room for. */
  const int free = ROOM - size_of(b.digits);
  int power = wanted, more = free < 6 ? free : 6;
  wide all = a.digits / b.digits, left = a.digits - all * b.digits;
  for (int size; left && (size = size_of(all)) <= KEPT; more = free) {
    if (more > KEPT + 1 - size) more = KEPT + 1 - size;
    left *= tens[more];
    const wide next = left / b.digits;
    all = all * tens[more] + next;
    left -= next * b.digits;
    power -= more;
  }
  const decimal d = left ? (decimal){ all, power, 0, FINITE } : shorter((decimal){ all, power, 0, FINITE }, wanted);
  return rounded(d.digits, d.power, left != 0, is_negative);
}

/* With the sign of the first one, and as many digits behind the point as the one that has more of them. */
decimal rest_of_decimals(decimal a, decimal b) {
  const int apart = a.power - b.power;
  if (a.kind != FINITE || b.kind == NOT_A_NUMBER || is_zero(&b)) return no_number;
  if (b.kind == INFINITE) return a;
  if (apart <= 0) {
    /* b gets zeros, unless it is more than a without all of them */
    if (size_of(b.digits) - apart <= ROOM) a.digits %= b.digits * tens[-apart];
    return a;
  }
  const int free = ROOM - size_of(b.digits);
  a.digits %= b.digits;
  for (int zeros = apart; zeros > 0 && a.digits; zeros -= free) a.digits = a.digits * tens[zeros < free ? zeros : free] % b.digits;
  a.power = b.power;
  return a;
}

decimal decimal_to_places(decimal d, int places, enum rounding how) {
  const int extra = -places - d.power;
  if (d.kind != FINITE) return d;
  if (extra <= 0 && d.digits > 0) {
    const int room = KEPT - size_of(d.digits), zeros = room < -extra ? room : -extra;
    d.digits *= tens[zeros];
    d.power -= zeros;
    return d;
  }
  /* more than all of its digits, and it is less than half of what is left then */
  const wide by = extra < MOST_DIGITS ? tens[extra > 0 ? extra : 0] : 0, kept = by ? d.digits / by : 0, left = d.digits - kept * by, half = by / 2;
  const int is_more = how == HALF_TO_EVEN ? by && (left > half || (left == half && (kept & 1))) : left > 0 && how == (d.is_negative ? DOWNWARDS : UPWARDS);
  d.digits = kept + (wide)is_more;
  d.power = -places;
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

/* powers of ten that are doubles themselves */
enum { EXACT = 22 };
static const double exact_tens[EXACT + 1] = { 1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14, 1e15, 1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22 };

int double_below(const decimal *d, double *f) {
  const int below = -d->power, end = d->power + size_of(d->digits);
  if (d->digits == 0) { *f = 0; return ITSELF; }
  if (d->digits < 1ull << BITS && below >= 0 && below <= EXACT) {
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

double double_of_decimal(const decimal *d) {
  static const uint64_t not_a_number = 0x7ff8000000000001; /* that of OCaml */
  double f;
  if (d->kind == NOT_A_NUMBER) { memcpy(&f, &not_a_number, 8); return f; }
  if (d->kind == INFINITE) f = INFINITY;
  else if (d->digits < 1ull << BITS && d->power >= -EXACT && d->power <= EXACT) {
    /* both are exact, so that it is rounded once */
    f = (double)(uint64_t)d->digits;
    f = d->power < 0 ? f / exact_tens[-d->power] : f * exact_tens[d->power];
  } else {
    /* without a point, for which there can be another letter */
    char s[MOST_DIGITS + 8];
    snprintf(s + spell_digits(d->digits, s), 8, "e%d", d->power);
    f = strtod(s, NULL);
  }
  return d->is_negative ? -f : f;
}

/* So many first digits, and what is [left] of the next one. */
static decimal nearest(int n, wide kept, wide left, wide half, int power, int is_negative) {
  kept += left > half || (left == half && (kept & 1));
  if (kept == tens[n]) { kept = tens[n - 1]; power++; }
  return (decimal){ kept, power, (uint8_t)is_negative, FINITE };
}

/* So many digits of a double, and the power of the first one. What the program has for its locale says how a point is written, so those behind it are found from
   the other end. */
enum { SPELLED = 60 };
static int spell_double(double f, int n, char to[SPELLED]) {
  char s[SPELLED + 8 + MB_LEN_MAX];
  snprintf(s, sizeof s, "%.*e", n - 1, f);
  const char *behind = strrchr(s, 'e');
  to[0] = s[0];
  memcpy(to + 1, behind - (n - 1), (size_t)n - 1);
  return atoi(behind + 1);
}

static wide read_digits(const char *s, int n) {
  wide all = 0;
  for (int i = 0; i < n; i++) all = all * 10 + (wide)(s[i] - '0');
  return all;
}

/* OCaml has 34 digits first, and of these 15, each time rounded to the nearest and a tie to the even one. That is the same as if it was done once, unless the
   first time makes a tie, and no double from 1e-18 to 1e38 comes so near to one. */
enum { SHOWN = 15 };

static decimal by_text(double f, int is_negative) {
  char s[SPELLED];
  const int power = spell_double(f, KEPT, s);
  return nearest(SHOWN, read_digits(s, SHOWN), read_digits(s + SHOWN, KEPT - SHOWN), tens[KEPT - SHOWN] / 2, power - SHOWN + 1, is_negative);
}

decimal decimal_of_double(double f) {
  const int is_negative = signbit(f) != 0;
  if (f != f) return no_number;
  if (isinf(f)) return (decimal){ .kind = INFINITE, .is_negative = (uint8_t)is_negative };
  if (f == 0) return (decimal){ .is_negative = (uint8_t)is_negative };
  f = fabs(f);
  uint64_t bits;
  memcpy(&bits, &f, 8);
  const uint64_t digits = (bits & ((1ull << (BITS - 1)) - 1)) | 1ull << (BITS - 1);
  const int power = (int)(bits >> (BITS - 1)) - HALFWAY; /* of its first bit */
  /* Multiplied by a power of ten, or divided by one, it has 15 digits before the point, and all that is behind that is here, too. Only the largest and the
     smallest ones have no room for that. */
  for (int more = SHOWN - 1 - (power * 1233 >> 12); more <= FIVES && power > -HALFWAY && power < 128;) {
    const int behind = BITS - 1 - power - (more > 0 ? more : 0);
    wide all = digits, kept, by;
    if (more >= 0) {
      all *= some_fives(more);
      kept = all >> behind;
      by = (wide)1 << behind;
    } else {
      if (behind < 0) all <<= -behind;
      by = tens[-more] << (behind > 0 ? behind : 0);
      kept = all / by;
    }
    if (kept >= tens[SHOWN]) { more--; continue; }
    if (kept < tens[SHOWN - 1]) { more++; continue; }
    return nearest(SHOWN, kept, all - kept * by, by / 2, -more, is_negative);
  }
  return by_text(f, is_negative);
}

/* Sixty digits tell whether there are more than 34. */
decimal decimal_nearest_to(double f) {
  if (f == 0 || !isfinite(f)) return decimal_of_double(f);
  char s[SPELLED];
  const int is_negative = signbit(f) != 0, power = spell_double(fabs(f), SPELLED, s) - KEPT + 1;
  const wide kept = read_digits(s, KEPT), left = read_digits(s + KEPT, SPELLED - KEPT);
  return left ? nearest(KEPT, kept, left, tens[SPELLED - KEPT] / 2, power, is_negative) : without_zeros((decimal){ kept, power, (uint8_t)is_negative, FINITE });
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
