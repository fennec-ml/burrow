#include "filter.h"

#include <math.h>

#include "area.h"
#include "batch.h"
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
enum { At, All, Any, Not_all, None_of, Whole, Value, Asks };
enum { PATH, OPENS, MISSING, HOLDS, CONDITION };
enum { WITHOUT = 1, OF_VALUE = 3 };

typedef enum answer answer;
static answer opposite(answer a) { return a == MAYBE ? MAYBE : a == YES ? NO : YES; }
static answer either(answer a, answer b) { return a == YES || b == YES ? YES : a == MAYBE || b == MAYBE ? MAYBE : NO; }
static answer yes(int b) { return b ? YES : NO; }

/* Every loop asks this, or something in it does. A field that is passed takes less time than a condition. */
static inline int is_too_much(size_t *work, size_t more) { return (*work += more) > TOO_MUCH; }
enum { PASSED = 16 };

/* ---- a value against a condition ----------------------------------------------------------- */

/* how much there is to compare at most: letters, or the values in a document or an array */
static size_t extent(raw v, value x) {
  size_t n = 0, most = v.size / 8;
  if (v.type == STRING) return (string_size(Argument(x)) < v.size ? string_size(Argument(x)) : v.size) / 256;
  if (v.type == DOCUMENT || v.type == ARRAY) for (value l = Argument(x); l != Val_emptylist && n < most; l = Field(l, 1)) n++;
  return n;
}

static inline int order(raw v, value x, size_t *work) {
  if (v.size > 1000 && raw_rank(v.type) == value_rank(x)) *work += extent(v, x);
  return compare(v, x);
}

static answer is(raw v, value x, size_t *work) {
  int c = order(v, x, work);
  return c == UNKNOWN ? MAYBE : yes(c == 0);
}

/* Num.is_nan */
static int is_no_number(raw v) { return v.type == DOUBLE ? isnan(load_double(v.at)) : v.type == DECIMAL && (v.at[15] >> 2 & 31) == 31; }
static int is_no_number_there(value v) {
  return Tag_val(v) == Float ? isnan(Double_val(Argument(v))) : Tag_val(v) == Decimal128 && strcmp(String_val(Argument(v)), "NaN") == 0;
}

/* A range holds values of its own type only, unless the ends of the order bound it, and no NaN but for equality. */
static answer ordered(raw v, value bound, int below, int equal, size_t *work) {
  int c = raw_rank(v.type) - value_rank(bound);
  if (c) return bound == Min_key || bound == Max_key ? yes((c < 0) == below) : NO;
  c = order(v, bound, work);
  if (c == UNKNOWN) return MAYBE;
  if (c == 0) return yes(equal);
  if (is_no_number(v) || (Is_block(bound) && is_no_number_there(bound))) return NO;
  return yes((c < 0) == below);
}

/* the same with all types in one order */
static answer beyond(raw v, value c, size_t *work) {
  int side = order(v, Field(c, BOUND), work);
  if (side == UNKNOWN) return MAYBE;
  return yes(side == 0 ? Bool_val(Field(c, EQUAL)) : (side < 0) == Bool_val(Field(c, BELOW)));
}

static answer among(raw v, value values, size_t *work) {
  mlsize_t lo = 0, hi = Wosize_val(values);
  for (; lo < hi; ++*work) {
    mlsize_t mid = (lo + hi) / 2;
    int c = order(v, Field(values, mid), work);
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

static answer has_text(bytes p, size_t size, value plain, size_t *work) {
  bytes wanted = (bytes)String_val(Field(plain, TEXT));
  size_t n = string_size(Field(plain, TEXT));
  int at_start = Bool_val(Field(plain, AT_START)), any_case = Bool_val(Field(plain, ANY_CASE));
  if (is_too_much(work, (at_start ? n : size) / 32)) return MAYBE;
  const answer a = n == 0 ? YES : n > size ? NO : at_start ? yes(differs(p, wanted, n, any_case) == 0) : is_in(p, size, wanted, n, any_case);
  return a == NO && Bool_val(Field(plain, ONLY_ASCII)) && !is_ascii(p, size) ? MAYBE : a;
}

/* [pattern] is a Pattern.t: its source, its options, and the text it is if it is plain */
static answer matches(raw v, value pattern, size_t *work) {
  if (v.type == REGEX) {
    size_t n = strlen((const char *)v.at);
    value source = Field(pattern, 0), options = Field(pattern, 1);
    return yes(compare_text(v.at, n, String_val(source), string_size(source)) == 0
               && compare_text(v.at + n + 1, v.size - n - 2, String_val(options), string_size(options)) == 0);
  }
  if (v.type != STRING && v.type != SYMBOL) return NO;
  value plain = Field(pattern, 2);
  return Is_some(plain) ? has_text(text(v), text_size(v), Some_val(plain), work) : MAYBE;
}

static answer has_type(raw v, value codes) {
  int code = v.type == MIN_KEY ? -1 : v.type == UNDEFINED ? NOTHING : v.type == POINTER ? DOCUMENT : v.type;
  for (; codes != Val_emptylist; codes = Field(codes, 1))
    if (Int_val(Field(codes, 0)) == code) return YES;
  return NO;
}

static answer has_size(raw v, intnat size, size_t *work) {
  if (v.type != ARRAY) return NO;
  rest r = inside(v);
  field f;
  int found;
  intnat n = 0;
  while ((found = next(&r, &f)) == FOUND && n <= size) n++;
  *work += n / 4;
  return found == BROKEN ? MAYBE : yes(n == size);
}

static answer among_or_like(raw v, raw as_text, value c, size_t *work) {
  answer a = among(v, Argument(c), work);
  for (value l = Field(c, 1); a != YES && l != Val_emptylist; l = Field(l, 1)) {
    a = either(a, matches(as_text, Field(l, 0), work));
    if (is_too_much(work, 1)) return MAYBE;
  }
  return a;
}

/* a document can have a polygon */
static answer place(raw v, value asked, size_t *work) {
  return is_too_much(work, edges_around(Argument(asked)) + v.size / 32) ? MAYBE : place_in(asked, v);
}

static answer holds_all(raw v, value conditions, size_t *work);
static answer collated(raw v, value letters, value keys, size_t *work);

/* The whole number that Selector.truncated sees, or only one that is there without a rest. 0 if there is none. */
static int whole_in(raw v, int with_rest, int64_t *n) {
  if (v.type == INT32) *n = (int32_t)load32(v.at);
  else if (v.type == INT64) *n = (int64_t)load64(v.at);
  else {
    const double x = v.type == DOUBLE ? load_double(v.at) : NAN;
    if (!(x >= -0x1p63 && x < 0x1p63) || (!with_rest && trunc(x) != x)) return 0;
    *n = (int64_t)x;
  }
  return 1;
}

static answer has_rest(raw v, int64_t divisor, int64_t rest) {
  int64_t n;
  if (v.type == DECIMAL || divisor == 0) return MAYBE;
  return yes(whole_in(v, 1, &n) && (divisor == -1 ? 0 : n % divisor) == rest);
}

static answer has_bits(raw v, int set, int all, value at) {
  int64_t n;
  if (v.type == DECIMAL || v.type == BINARY) return MAYBE;
  if (!whole_in(v, 0, &n)) return NO;
  for (; at != Val_emptylist; at = Field(at, 1)) {
    const long p = Long_val(Field(at, 0));
    if (((n >> (p < 63 ? p : 63) & 1) == set) != all) return yes(!all);
  }
  return yes(all);
}

/* an element against Selector.inner; as a document, an array has numbers for names */
static inline answer meets(raw v, value inner, size_t *work) {
  if (Tag_val(inner) == Itself) return holds_all(v, Argument(inner), work);
  if (v.type == POINTER) return MAYBE;
  if (v.type != DOCUMENT && v.type != ARRAY) return NO;
  v.type = DOCUMENT;
  return passes(Argument(inner), v, work);
}

static answer holds(raw v, value c, size_t *work) {
  if (Is_long(c)) return yes(c == Exists);
  value x = Argument(c);
  switch (Tag_val(c)) {
    case Is: return is(v, x, work);
    case Lt: return ordered(v, x, 1, 0, work);
    case Lte: return ordered(v, x, 1, 1, work);
    case Gt: return ordered(v, x, 0, 0, work);
    case Gte: return ordered(v, x, 0, 1, work);
    case In: return among_or_like(v, v, c, work);
    case Pattern: return matches(v, x, work);
    case Type: return has_type(v, x);
    case Size: return has_size(v, Long_val(x), work);
    case Mod: return has_rest(v, Int64_val(x), Int64_val(Field(c, 1)));
    case Bits: return has_bits(v, Bool_val(x), Bool_val(Field(c, 1)), Field(c, 2));
    case Not: return opposite(holds_all(v, x, work));
    case Place: return place(v, x, work);
    case Collated: return collated(v, Field(Field(c, BY), 2), Field(c, KEYS), work);
    case Beyond: return beyond(v, c, work);
    case Element: {
      if (v.type != ARRAY) return NO;
      rest r = inside(v);
      field f;
      int found;
      answer a = NO;
      while (a != YES && (found = next(&r, &f)) == FOUND) {
        if (is_too_much(work, 1)) return MAYBE;
        a = either(a, meets(f.value, x, work));
      }
      return a != YES && found == BROKEN ? MAYBE : a;
    }
    default: return MAYBE;
  }
}

/* What is asked with sort keys. That of a longer text would take much of the stack; not inlined, these are there once, however deep
   [holds] is. */
enum { LONGEST_TEXT = 500 };

static __attribute__((noinline)) answer whole_text(raw v, value letters, value keys, size_t *work) {
  uint8_t key[4 + 13 * LONGEST_TEXT + 8];
  const size_t n = text_size(v);
  const ptrdiff_t size = n <= LONGEST_TEXT ? collate(letters, text(v), n, key + 4) : -1;
  if (size < 0) return MAYBE;
  const raw as_key = { key, size + 5, STRING };
  *work += size / 4;
  return Tag_val(keys) == In ? among_or_like(as_key, v, keys, work) : holds(as_key, keys, work);
}

/* of a value whose texts are written as such */
static __attribute__((noinline)) answer collated(raw v, value letters, value keys, size_t *work) {
  const int several = Tag_val(keys) == In, rank = raw_rank(v.type);
  if (!several && value_rank(Argument(keys)) != rank) return holds(v, keys, work);
  if (rank != raw_rank(STRING)) return v.type == DOCUMENT || v.type == ARRAY || v.type == POINTER ? MAYBE : holds(v, keys, work);
  if (!several) {
    uint8_t key[4 + 8];
    const value other = Argument(Argument(keys));
    const size_t size = first_letter(letters, text(v), text_size(v), (bytes)String_val(other), string_size(other), key + 4);
    if (size) return holds((raw){ key, size + 5, STRING }, keys, work);
  }
  return whole_text(v, letters, keys, work);
}

static answer holds_all(raw v, value conditions, size_t *work) {
  answer all = YES;
  for (; conditions != Val_emptylist; conditions = Field(conditions, 1)) {
    if (is_too_much(work, 1)) return MAYBE;
    answer a = holds(v, Field(conditions, 0), work);
    if (a == NO) return NO;
    if (a == MAYBE) all = MAYBE;
  }
  return all;
}

/* ---- at the end of a path, which Path.exists walks alike ---------------------------------------- */

/* An element that is a document goes on with the number in the path as its own and as the name of a field. Where that happens
   again and again the ways are more than can be tried, and Path.exists lets them go on together: [forks] is how often it did. */
enum { FORKS = 4 };

static answer on_path(raw v, value path, value at, int forks, size_t *work);

/* one of the elements, or all of it */
static answer array_at_end(raw v, value at, size_t *work) {
  value c = Field(at, CONDITION);
  rest r = inside(v);
  field f;
  int found = END;
  answer a = NO;
  if (Bool_val(Field(at, OPENS)))
    while (a != YES && (found = next(&r, &f)) == FOUND) {
      if (is_too_much(work, 1)) return MAYBE;
      a = either(a, holds(f.value, c, work));
    }
  return a == YES ? YES : either(found == BROKEN ? MAYBE : a, holds(v, c, work));
}

static answer in_document(raw doc, value path, value at, int forks, size_t *work) {
  value more = rest_of(path);
  size_t others = 0;
  raw v;
  const int found = lookup_counting(inside(doc), name_in(path), &v, &others);
  if (others >= PASSED && is_too_much(work, others / PASSED)) return MAYBE;
  switch (found) {
    case FOUND:
      if (more) return on_path(v, more, at, forks, work);
      return v.type == ARRAY ? array_at_end(v, at, work) : holds(v, Field(at, CONDITION), work);
    case END: return yes(Bool_val(Field(at, MISSING)));
    default: return MAYBE;
  }
}

/* A number in the path means that element as well. A path that ends with a dot, Path.is_over, leads here and no further. */
static answer in_array(raw array, value path, value at, int forks, size_t *work) {
  value more = rest_of(path);
  if (!more && string_size(name_in(path)) == 0) return array_at_end(array, at, work);
  intnat index = number_in(path), i = 0;
  rest r = inside(array);
  field f;
  int found;
  answer a = NO;
  for (; a != YES && (found = next(&r, &f)) == FOUND; i++) {
    raw v = f.value;
    if (is_too_much(work, 1)) return MAYBE;
    if (i == index && v.type == DOCUMENT && more && ++forks > FORKS) return MAYBE;
    if (v.type == DOCUMENT) a = either(a, in_document(v, path, at, forks, work));
    else if (v.type == POINTER) a = MAYBE;
    if (i == index && a != YES) {
      if (!more) a = either(a, holds(v, Field(at, CONDITION), work));
      else if (v.type == DOCUMENT || v.type == ARRAY) a = either(a, on_path(v, more, at, forks, work));
    }
  }
  return a != YES && found == BROKEN ? MAYBE : a;
}

static answer on_path(raw v, value path, value at, int forks, size_t *work) {
  switch (v.type) {
    case DOCUMENT: return in_document(v, path, at, forks, work);
    case ARRAY: return in_array(v, path, at, forks, work);
    case POINTER: return MAYBE;
    default: return yes(Bool_val(Field(at, MISSING)));
  }
}

/* Not inline, for [passes] would keep room for this with every test. */
static __attribute__((noinline)) answer of_value(raw v, value test, size_t *work) {
  size_t others = 0;
  if (!value_at(Field(test, PATH), &v, &others) || v.type == POINTER || is_too_much(work, others / PASSED)) return MAYBE;
  return v.type == ABSENT ? yes(Bool_val(Field(test, WITHOUT))) : holds(v, Field(test, OF_VALUE), work);
}

/* ---- a selector --------------------------------------------------------------------------------------- */

static answer all(value tests, raw doc, size_t *work) {
  answer sum = YES;
  for (; tests != Val_emptylist; tests = Field(tests, 1)) {
    if (is_too_much(work, 1)) return MAYBE;
    answer a = passes(Field(tests, 0), doc, work);
    if (a == NO) return NO;
    if (a == MAYBE) sum = MAYBE;
  }
  return sum;
}

static answer any(value tests, raw doc, size_t *work) {
  answer sum = NO;
  for (; tests != Val_emptylist; tests = Field(tests, 1)) {
    if (is_too_much(work, 1)) return MAYBE;
    answer a = passes(Field(tests, 0), doc, work);
    if (a == YES) return YES;
    if (a == MAYBE) sum = MAYBE;
  }
  return sum;
}

answer passes(value test, raw doc, size_t *work) {
  value x = Argument(test);
  switch (Tag_val(test)) {
    case At: return in_document(doc, x, test, 0, work);
    case All: return all(x, doc, work);
    case Any: return any(x, doc, work);
    case Not_all: return opposite(all(x, doc, work));
    case None_of: return opposite(any(x, doc, work));
    case Value: return of_value(doc, test, work);
    default: return MAYBE;
  }
}

answer passes_with(value test, const slot *found, size_t *work) {
  uint8_t room[8];
  const raw v = as_raw(found, room);
  const int is_at = Tag_val(test) == At;
  switch (found->type) {
    case ABSENT: return yes(Bool_val(Field(test, is_at ? MISSING : WITHOUT)));
    case ODD: return MAYBE;
    case INSIDE: {
      if (!is_at) return MAYBE;
      value path = Field(test, PATH);
      for (uint32_t names = found->names; names > 0; names--) path = rest_of(path);
      return in_array((raw){ found->at, found->size, ARRAY }, path, test, 0, work);
    }
    case ARRAY: if (is_at) return array_at_end(v, test, work); break;
    case POINTER: if (!is_at) return MAYBE;
  }
  return holds(v, Field(test, is_at ? CONDITION : OF_VALUE), work);
}

/* ---- which element it was ---------------------------------------------------------------------------------- */

/* Path.position: beside the number of an element, that the condition holds without one, that it does not hold, and that only OCaml knows */
enum { ALONE = -1, NOWHERE = -2, NOT_KNOWN = -3 };

static inline intnat itself(answer a) { return a == YES ? ALONE : a == NO ? NOWHERE : NOT_KNOWN; }

/* the first element that a condition holds for, or what an [$elemMatch] asks: the [inner] of one */
static intnat first_of(raw array, value asked, int inner, raw *element, size_t *work) {
  rest r = inside(array);
  field f;
  int found;
  for (intnat i = 0; (found = next(&r, &f)) == FOUND; i++) {
    if (is_too_much(work, 1)) return NOT_KNOWN;
    const answer a = inner ? meets(f.value, asked, work) : holds(f.value, asked, work);
    if (a == MAYBE) return NOT_KNOWN;
    if (a == YES) { *element = f.value; return i; }
  }
  return found == BROKEN ? NOT_KNOWN : NOWHERE;
}

answer first_that_meets(raw array, value inner, raw *element, size_t *work) {
  const intnat place = first_of(array, inner, 1, element, work);
  return place >= 0 ? YES : place == NOWHERE ? NO : MAYBE;
}

static intnat place_at_end(raw v, value c, int opened, size_t *work) {
  const int asks = Is_block(c) ? (int)Tag_val(c) : -1;
  raw element;
  if (v.type == ARRAY && asks == Element) return first_of(v, Argument(c), 1, &element, work);
  if (v.type == ARRAY && opened && asks != Size) {
    const intnat place = first_of(v, c, 0, &element, work);
    if (place != NOWHERE) return place;
  }
  return itself(holds(v, c, work));
}

/* An element that a number in the path leads to was named, not found; the search goes on inside of it. */
static intnat place_on(raw v, value path, value at, size_t *work) {
  const value more = rest_of(path), c = Field(at, CONDITION);
  const intnat missing = Bool_val(Field(at, MISSING)) ? ALONE : NOWHERE, index = number_in(path);
  if (v.type == DOCUMENT) {
    raw there;
    const int found = lookup(inside(v), name_in(path), &there);
    return found == BROKEN ? NOT_KNOWN : found == END ? missing : more ? place_on(there, more, at, work) : place_at_end(there, c, 1, work);
  }
  if (v.type != ARRAY) return v.type == POINTER ? NOT_KNOWN : missing;
  if (!more && string_size(name_in(path)) == 0) return place_at_end(v, c, 1, work);
  rest r = inside(v);
  field f;
  int found;
  for (intnat i = 0; (found = next(&r, &f)) == FOUND; i++) {
    const int type = f.value.type;
    if (type == POINTER || is_too_much(work, 1)) return NOT_KNOWN;
    const answer a = type == DOCUMENT ? in_document(f.value, path, at, 0, work) : NO;
    if (a != NO) return a == YES ? i : NOT_KNOWN;
    if (i != index) continue;
    const intnat named = !more ? place_at_end(f.value, c, 0, work) : type == DOCUMENT || type == ARRAY ? place_on(f.value, more, at, work) : NOWHERE;
    if (named != NOWHERE) return named;
  }
  return found == BROKEN ? NOT_KNOWN : NOWHERE;
}

intnat place_that_matched(value places, raw doc, size_t *work) {
  intnat place = NOWHERE;
  for (; places != Val_emptylist && (place == ALONE || place == NOWHERE); places = Field(places, 1)) {
    const value test = Field(places, 0);
    place = Tag_val(test) == At ? place_on(doc, Field(test, PATH), test, work) : NOT_KNOWN;
  }
  return place;
}
