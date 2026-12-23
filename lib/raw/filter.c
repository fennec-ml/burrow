#define _GNU_SOURCE
#include "filter.h"

#include <math.h>

#include "area.h"
#include "compare.h"

/* Matcher.condition */
enum { Is, Lt, Lte, Gt, Gte, In, Pattern, Type, Size, Mod, Bits, Not, Element, Place };
#define Exists Val_int(0)
#define Never Val_int(1)

/* Matcher.inner, the parts of Matcher.At, and Matcher.test */
enum { Itself, Within };
enum { PATH, OPENS, MISSING, HOLDS, CONDITION };
enum { At, All, Any, Not_all, None_of, Whole };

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
  if (Is_none(plain)) return MAYBE;
  value wanted = Field(Some_val(plain), 0);
  size_t n = string_size(wanted);
  if (n > text_size(v)) return NO;
  if (Bool_val(Field(Some_val(plain), 1))) return yes(memcmp(text(v), String_val(wanted), n) == 0);
  /* where nothing is looked for, some memmem find nothing */
  return yes(n == 0 || memmem(text(v), text_size(v), String_val(wanted), n) != NULL);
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

/* the number as an integer: cut, or only if it is one */
static answer integer(raw v, int cut, int64_t *n) {
  switch (v.type) {
    case INT32: *n = (int32_t)load32(v.at); return YES;
    case INT64: *n = (int64_t)load64(v.at); return YES;
    case DECIMAL: return MAYBE;
    case DOUBLE: {
      double f = load_double(v.at);
      if (!(f >= -0x1p63 && f < 0x1p63) || (!cut && f != trunc(f))) return NO;
      *n = (int64_t)f;
      return YES;
    }
    default: return NO;
  }
}

static answer leaves(raw v, int64_t divisor, int64_t remainder) {
  int64_t n;
  answer a = integer(v, 1, &n);
  return a == YES ? yes((divisor == -1 ? 0 : n % divisor) == remainder) : a;
}

static answer has_bits(raw v, int set, int all, value at) {
  bytes data = NULL;
  uint32_t size = 0;
  int64_t n = 0;
  if (v.type == BINARY) {
    data = v.at + 5, size = v.size - 5;
  } else {
    answer a = integer(v, 0, &n);
    if (a != YES) return a;
  }
  for (; at != Val_emptylist; at = Field(at, 1)) {
    uintnat p = Long_val(Field(at, 0));
    int bit = data ? p / 8 < size && (data[p / 8] >> (p & 7) & 1) : n >> (p < 63 ? p : 63) & 1;
    if ((bit == set) != all) return yes(!all);
  }
  return yes(all);
}

static answer holds_all(raw v, value conditions);

static answer holds(raw v, value c) {
  if (Is_long(c)) return yes(c == Exists);
  value x = Argument(c);
  switch (Tag_val(c)) {
    case Is: return is(v, x);
    case Lt: return ordered(v, x, 1, 0);
    case Lte: return ordered(v, x, 1, 1);
    case Gt: return ordered(v, x, 0, 0);
    case Gte: return ordered(v, x, 0, 1);
    case In: {
      answer a = among(v, x);
      for (value l = Field(c, 1); a != YES && l != Val_emptylist; l = Field(l, 1)) a = either(a, matches(v, Field(l, 0)));
      return a;
    }
    case Pattern: return matches(v, x);
    case Type: return has_type(v, x);
    case Size: return has_size(v, Long_val(x));
    case Mod: return leaves(v, Int64_val(x), Int64_val(Field(c, 1)));
    case Bits: return has_bits(v, Bool_val(x), Bool_val(Field(c, 1)), Field(c, 2));
    case Not: return opposite(holds_all(v, x));
    case Place: return place_in(Field(x, 0), v);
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

static answer at_end(raw v, value at) {
  value c = Field(at, CONDITION);
  if (v.type != ARRAY || !Bool_val(Field(at, OPENS))) return holds(v, c);
  rest r = inside(v);
  field f;
  int found;
  answer a = NO;
  while (a != YES && (found = next(&r, &f)) == FOUND) a = either(a, holds(f.value, c));
  if (a == YES) return YES;
  return either(found == BROKEN ? MAYBE : a, holds(v, c));
}

static answer in_document(raw doc, value path, value at, int forks) {
  value name = Field(path, 0), more = Field(path, 2);
  raw v;
  switch (lookup(inside(doc), name, &v)) {
    case FOUND: return Is_some(more) ? on_path(v, Some_val(more), at, forks) : at_end(v, at);
    case END: return yes(Bool_val(Field(at, MISSING)));
    default: return MAYBE;
  }
}

/* a number in the path means that element as well */
static answer in_array(raw array, value path, value at, int forks) {
  value more = Field(path, 2);
  intnat index = Long_val(Field(path, 1)), i = 0;
  rest r = inside(array);
  field f;
  int found;
  answer a = NO;
  for (; a != YES && (found = next(&r, &f)) == FOUND; i++) {
    raw v = f.value;
    if (i == index && v.type == DOCUMENT && Is_some(more) && ++forks > FORKS) return MAYBE;
    if (v.type == DOCUMENT) a = either(a, in_document(v, path, at, forks));
    else if (v.type == POINTER) a = MAYBE;
    if (i == index && a != YES) {
      if (Is_none(more)) a = either(a, holds(v, Field(at, CONDITION)));
      else if (v.type == DOCUMENT || v.type == ARRAY) a = either(a, on_path(v, Some_val(more), at, forks));
    }
  }
  return a != YES && found == BROKEN ? MAYBE : a;
}

/* Path.is_over */
static int is_over(value path) { return string_size(Field(path, 0)) == 0 && Is_none(Field(path, 2)); }

static answer on_path(raw v, value path, value at, int forks) {
  switch (v.type) {
    case DOCUMENT: return in_document(v, path, at, forks);
    case ARRAY: return is_over(path) ? at_end(v, at) : in_array(v, path, at, forks);
    case POINTER: return MAYBE;
    default: return yes(Bool_val(Field(at, MISSING)));
  }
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
    default: return MAYBE;
  }
}
