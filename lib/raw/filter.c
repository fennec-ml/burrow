#include "filter.h"

#include <math.h>

#include "area.h"
#include "collate.h"
#include "compare.h"
#include "path.h"

/* Selector.condition, and the parts of Selector.Collated and Selector.Beyond */
enum { Is, Lt, Lte, Gt, Gte, In, Pattern, Type, Size, Mod, Bits, Not, Element, Place, Near, Collated, Beyond };
enum { BY, KEYS = 2 };
enum { BOUND, BELOW, EQUAL };
#define Exists Val_int(0)
#define Never Val_int(1)

/* Selector.inner, Selector.test, and the parts of Selector.At and Selector.Value */
enum { Itself, Within };
enum { At, All, Any, Not_all, None_of, Whole, Value };
enum { PATH, OPENS, MISSING, HOLDS, CONDITION };
enum { WITHOUT = 1, OF_VALUE = 3 };

typedef enum answer answer;
static answer opposite(answer a) { return a == MAYBE ? MAYBE : a == YES ? NO : YES; }
static answer either(answer a, answer b) { return a == YES || b == YES ? YES : a == MAYBE || b == MAYBE ? MAYBE : NO; }
static answer yes(int b) { return b ? YES : NO; }

/* ---- a value against a condition ----------------------------------------------------------- */

static answer is(raw v, value x) {
  int c = compare(v, x);
  return c == UNKNOWN ? MAYBE : yes(c == 0);
}

/* A range holds values of its own type only, unless the ends of the order bound it, and no NaN but for equality. */
static answer ordered(raw v, value bound, int below, int equal) {
  int c = raw_rank(v.type) - value_rank(bound);
  if (c) return bound == Min_key || bound == Max_key ? yes((c < 0) == below) : NO;
  c = compare(v, bound);
  if (c == UNKNOWN) return MAYBE;
  if (c == 0) return yes(equal);
  if ((v.type == DOUBLE && isnan(load_double(v.at))) || (Is_block(bound) && Tag_val(bound) == Float && isnan(Double_val(Argument(bound))))) return NO;
  return yes((c < 0) == below);
}

/* the same with all types in one order */
static answer beyond(raw v, value c) {
  int order = compare(v, Field(c, BOUND));
  if (order == UNKNOWN) return MAYBE;
  return yes(order == 0 ? Bool_val(Field(c, EQUAL)) : (order < 0) == Bool_val(Field(c, BELOW)));
}

static answer among(raw v, value values) {
  mlsize_t lo = 0, hi = Wosize_val(values);
  while (lo < hi) {
    mlsize_t mid = (lo + hi) / 2;
    int c = compare(v, Field(values, mid));
    if (c == 0) return YES;
    if (c == UNKNOWN) return MAYBE;
    if (c < 0) hi = mid; else lo = mid + 1;
  }
  return NO;
}

/* ---- a text in another one ------------------------------------------------------------------- */

static inline uint8_t small(uint8_t c) { return c + ((uint8_t)(c - 'A') < 26 ? 32 : 0); }

/* The place of the last letter that does not fit, counted from one; with [any_case] what is wanted is in small letters. */
static inline size_t differs(bytes p, bytes wanted, size_t n, int any_case) {
  while (n > 0 && (any_case ? small(p[n - 1]) : p[n - 1]) == wanted[n - 1]) n--;
  return n;
}

/* Of eight places at once the first and the last letter are looked at, and the others only where both fit. The bit in which large
   letters differ from small ones does not count here; what else that makes equal, [differs] tells apart. In a text that is made for
   it very much fits nearly everywhere: that is left to Text.index, which has a way for it. */
static answer is_in(bytes p, size_t size, bytes wanted, size_t n, int any_case) {
  const size_t patience = 1000 + 2 * size;
  size_t at, in_vain = 0;
  const uint64_t each = 0x0101010101010101ull, bit = any_case ? 32 * each : 0;
  const uint64_t first = wanted[0] * each | bit, last = wanted[n - 1] * each | bit;
  bytes end = p + (size - n);
  for (; end - p >= 7; p += 8)
    for (uint64_t fit = zeros((load64(p) | bit) ^ first) & zeros((load64(p + n - 1) | bit) ^ last); fit; fit &= fit - 1) {
      if ((at = differs(p + (__builtin_ctzll(fit) >> 3), wanted, n, any_case)) == 0) return YES;
      if ((in_vain += n - at) > patience) return MAYBE;
    }
  for (; p <= end; p++)
    if (differs(p, wanted, n, any_case) == 0) return YES;
  return NO;
}

static int is_ascii(bytes p, size_t n) {
  for (; n >= 8; p += 8, n -= 8)
    if (load64(p) & 0x8080808080808080ull) return 0;
  while (n > 0 && p[n - 1] < 0x80) n--;
  return n == 0;
}

/* Pattern.plain */
enum { TEXT, AT_START, ANY_CASE, ONLY_ASCII };

static answer has_text(bytes p, size_t size, value plain) {
  bytes wanted = (bytes)String_val(Field(plain, TEXT));
  size_t n = string_size(Field(plain, TEXT));
  int at_start = Bool_val(Field(plain, AT_START)), any_case = Bool_val(Field(plain, ANY_CASE));
  const answer a = n == 0 ? YES : n > size ? NO : at_start ? yes(differs(p, wanted, n, any_case) == 0) : is_in(p, size, wanted, n, any_case);
  return a == NO && Bool_val(Field(plain, ONLY_ASCII)) && !is_ascii(p, size) ? MAYBE : a;
}

/* [pattern] is a Pattern.t: its source, its options, and the text it is if it is plain */
static answer matches(raw v, value pattern) {
  if (v.type == REGEX) {
    size_t n = strlen((const char *)v.at);
    value source = Field(pattern, 0), options = Field(pattern, 1);
    return yes(compare_text(v.at, n, String_val(source), string_size(source)) == 0
               && compare_text(v.at + n + 1, v.size - n - 2, String_val(options), string_size(options)) == 0);
  }
  if (v.type != STRING && v.type != SYMBOL) return NO;
  value plain = Field(pattern, 2);
  return Is_some(plain) ? has_text(text(v), text_size(v), Some_val(plain)) : MAYBE;
}

static answer has_type(raw v, value codes) {
  int code = v.type == MIN_KEY ? -1 : v.type == UNDEFINED ? NOTHING : v.type == POINTER ? DOCUMENT : v.type;
  for (; codes != Val_emptylist; codes = Field(codes, 1))
    if (Int_val(Field(codes, 0)) == code) return YES;
  return NO;
}

static answer has_size(raw v, intnat size) {
  if (v.type != ARRAY) return NO;
  rest r = inside(v);
  field f;
  int found;
  while ((found = next(&r, &f)) == FOUND) size--;
  return found == BROKEN ? MAYBE : yes(size == 0);
}

static answer among_or_like(raw v, raw as_text, value c) {
  answer a = among(v, Argument(c));
  for (value l = Field(c, 1); a != YES && l != Val_emptylist; l = Field(l, 1)) a = either(a, matches(as_text, Field(l, 0)));
  return a;
}

static answer holds_all(raw v, value conditions);
static answer collated(raw v, value letters, value keys);

static answer holds(raw v, value c) {
  if (Is_long(c)) return yes(c == Exists);
  value x = Argument(c);
  switch (Tag_val(c)) {
    case Is: return is(v, x);
    case Lt: return ordered(v, x, 1, 0);
    case Lte: return ordered(v, x, 1, 1);
    case Gt: return ordered(v, x, 0, 0);
    case Gte: return ordered(v, x, 0, 1);
    case In: return among_or_like(v, v, c);
    case Pattern: return matches(v, x);
    case Type: return has_type(v, x);
    case Size: return has_size(v, Long_val(x));
    case Not: return opposite(holds_all(v, x));
    case Place: return place_in(x, v);
    case Collated: return collated(v, Field(Field(c, BY), 2), Field(c, KEYS));
    case Beyond: return beyond(v, c);
    case Element: {
      if (v.type != ARRAY) return NO;
      rest r = inside(v);
      field f;
      int found;
      answer a = NO;
      while (a != YES && (found = next(&r, &f)) == FOUND) {
        if (Tag_val(x) == Itself) a = either(a, holds_all(f.value, Argument(x)));
        else if (f.value.type == DOCUMENT || f.value.type == ARRAY) {
          /* as a document, an array has numbers for names */
          f.value.type = DOCUMENT;
          a = either(a, passes(Argument(x), f.value));
        } else if (f.value.type == POINTER) a = MAYBE;
      }
      return a != YES && found == BROKEN ? MAYBE : a;
    }
    default: return MAYBE;
  }
}

/* What is asked with sort keys. That of a longer text would take much of the stack; not inlined, these are there once, however deep
   [holds] is. */
enum { LONGEST_TEXT = 500 };

static __attribute__((noinline)) answer whole_text(raw v, value letters, value keys) {
  uint8_t key[4 + 13 * LONGEST_TEXT + 8];
  const size_t n = text_size(v);
  const ptrdiff_t size = n <= LONGEST_TEXT ? collate(letters, text(v), n, key + 4) : -1;
  if (size < 0) return MAYBE;
  const raw as_key = { key, size + 5, STRING };
  return Tag_val(keys) == In ? among_or_like(as_key, v, keys) : holds(as_key, keys);
}

/* of a value whose texts are written as such */
static __attribute__((noinline)) answer collated(raw v, value letters, value keys) {
  const int several = Tag_val(keys) == In, rank = raw_rank(v.type);
  if (!several && value_rank(Argument(keys)) != rank) return holds(v, keys);
  if (rank != raw_rank(STRING)) return v.type == DOCUMENT || v.type == ARRAY || v.type == POINTER ? MAYBE : holds(v, keys);
  if (!several) {
    uint8_t key[4 + 8];
    const value other = Argument(Argument(keys));
    const size_t size = first_letter(letters, text(v), text_size(v), (bytes)String_val(other), string_size(other), key + 4);
    if (size) return holds((raw){ key, size + 5, STRING }, keys);
  }
  return whole_text(v, letters, keys);
}

static answer holds_all(raw v, value conditions) {
  answer all = YES;
  for (; conditions != Val_emptylist; conditions = Field(conditions, 1)) {
    answer a = holds(v, Field(conditions, 0));
    if (a == NO) return NO;
    if (a == MAYBE) all = MAYBE;
  }
  return all;
}

/* ---- at the end of a path, which Path.exists walks alike ---------------------------------------- */

/* An element that is a document goes on with the number in the path as its own and as the name of a field. Where that happens
   again and again the ways are more than can be tried, and Path.exists lets them go on together: [forks] is how often it did. */
enum { FORKS = 4 };

static answer on_path(raw v, value path, value at, int forks);

/* one of the elements, or all of it */
static answer array_at_end(raw v, value at) {
  value c = Field(at, CONDITION);
  rest r = inside(v);
  field f;
  int found = END;
  answer a = NO;
  if (Bool_val(Field(at, OPENS)))
    while (a != YES && (found = next(&r, &f)) == FOUND) a = either(a, holds(f.value, c));
  return a == YES ? YES : either(found == BROKEN ? MAYBE : a, holds(v, c));
}

static answer in_document(raw doc, value path, value at, int forks) {
  value more = rest_of(path);
  raw v;
  switch (lookup(inside(doc), name_in(path), &v)) {
    case FOUND:
      if (more) return on_path(v, more, at, forks);
      return v.type == ARRAY ? array_at_end(v, at) : holds(v, Field(at, CONDITION));
    case END: return yes(Bool_val(Field(at, MISSING)));
    default: return MAYBE;
  }
}

/* A number in the path means that element as well. A path that ends with a dot, Path.is_over, leads here and no further. */
static answer in_array(raw array, value path, value at, int forks) {
  value more = rest_of(path);
  if (!more && string_size(name_in(path)) == 0) return array_at_end(array, at);
  intnat index = number_in(path), i = 0;
  rest r = inside(array);
  field f;
  int found;
  answer a = NO;
  for (; a != YES && (found = next(&r, &f)) == FOUND; i++) {
    raw v = f.value;
    if (i == index && v.type == DOCUMENT && more && ++forks > FORKS) return MAYBE;
    if (v.type == DOCUMENT) a = either(a, in_document(v, path, at, forks));
    else if (v.type == POINTER) a = MAYBE;
    if (i == index && a != YES) {
      if (!more) a = either(a, holds(v, Field(at, CONDITION)));
      else if (v.type == DOCUMENT || v.type == ARRAY) a = either(a, on_path(v, more, at, forks));
    }
  }
  return a != YES && found == BROKEN ? MAYBE : a;
}

static answer on_path(raw v, value path, value at, int forks) {
  switch (v.type) {
    case DOCUMENT: return in_document(v, path, at, forks);
    case ARRAY: return in_array(v, path, at, forks);
    case POINTER: return MAYBE;
    default: return yes(Bool_val(Field(at, MISSING)));
  }
}

static answer of_value(raw v, value test) {
  if (!value_at(Field(test, PATH), &v) || v.type == POINTER) return MAYBE;
  return v.type == ABSENT ? yes(Bool_val(Field(test, WITHOUT))) : holds(v, Field(test, OF_VALUE));
}

/* ---- a selector --------------------------------------------------------------------------------------- */

static answer all(value tests, raw doc) {
  answer sum = YES;
  for (; tests != Val_emptylist; tests = Field(tests, 1)) {
    answer a = passes(Field(tests, 0), doc);
    if (a == NO) return NO;
    if (a == MAYBE) sum = MAYBE;
  }
  return sum;
}

static answer any(value tests, raw doc) {
  answer sum = NO;
  for (; tests != Val_emptylist; tests = Field(tests, 1)) {
    answer a = passes(Field(tests, 0), doc);
    if (a == YES) return YES;
    if (a == MAYBE) sum = MAYBE;
  }
  return sum;
}

answer passes(value test, raw doc) {
  value x = Argument(test);
  switch (Tag_val(test)) {
    case At: return on_path(doc, x, test, 0);
    case All: return all(x, doc);
    case Any: return any(x, doc);
    case Not_all: return opposite(all(x, doc));
    case None_of: return opposite(any(x, doc));
    case Value: return of_value(doc, test);
    default: return MAYBE;
  }
}
