#include "compare.h"

#include <math.h>

#include "decimal.h"

/* Bson.type_rank */
static const uint8_t ranks[256] = {
  [MIN_KEY] = 0, [NOTHING] = 1, [UNDEFINED] = 1, [INT32] = 2, [INT64] = 2, [DOUBLE] = 2, [DECIMAL] = 2, [STRING] = 3, [SYMBOL] = 3, [DOCUMENT] = 4,
  [POINTER] = 4, [ARRAY] = 5, [BINARY] = 6, [OBJECT_ID] = 7, [BOOL] = 8, [DATE] = 9, [TIMESTAMP] = 10, [REGEX] = 11, [CODE] = 12, [CODE_WITH_SCOPE] = 13,
  [MAX_KEY] = 14
};
int raw_rank(int type) { return ranks[type]; }

int value_rank(value v) {
  static const uint8_t with[] = { [Bool] = 8, [Int] = 2, [Int64] = 2, [Float] = 2, [String] = 3, [Document] = 4, [Array] = 5, [Object_id] = 7, [Date] = 9,
    [Timestamp] = 10, [Binary] = 6, [Regex] = 11, [Decimal128] = 2, [Code] = 12, [Code_with_scope] = 13, [Symbol] = 3 };
  if (Is_block(v)) return with[Tag_val(v)];
  return v == Null ? 1 : v == Min_key ? 0 : 14;
}

/* exact, where converting the integer would round it; NaN is below everything */
int compare_long_double(int64_t n, double f) {
  if (f != f || f < -0x1p63) return 1;
  if (f >= 0x1p63) return -1;
  int c = compare_long(n, (int64_t)f);
  return c ? c : compare_double(0, f - trunc(f));
}

static inline int64_t whole_in(value b) { return Tag_val(b) == Int ? Long_val(Argument(b)) : Int64_val(Argument(b)); }

/* one of them is a decimal at least */
static int compare_as_decimals(raw a, value b) {
  decimal x, y;
  if (a.type == DECIMAL) x = decimal_at(a.at);
  if (Tag_val(b) == Float) return compare_with_double(&x, Double_val(Argument(b)));
  if (Tag_val(b) != Decimal128) y = decimal_of_long(whole_in(b));
  else if (!decimal_of_text((bytes)String_val(Argument(b)), string_size(Argument(b)), &y)) return UNKNOWN;
  if (a.type == DOUBLE) return -compare_with_double(&y, load_double(a.at));
  if (a.type != DECIMAL) x = decimal_of_long(a.type == INT32 ? (int32_t)load32(a.at) : (int64_t)load64(a.at));
  return compare_decimals(x, y);
}

static int compare_numbers(raw a, value b) {
  if (a.type == DECIMAL || Tag_val(b) == Decimal128) return compare_as_decimals(a, b);
  if (a.type == DOUBLE) {
    double f = load_double(a.at);
    if (Tag_val(b) == Float) return compare_double(f, Double_val(Argument(b)));
    return -compare_long_double(whole_in(b), f);
  }
  int64_t n = a.type == INT32 ? (int32_t)load32(a.at) : (int64_t)load64(a.at);
  if (Tag_val(b) == Float) return compare_long_double(n, Double_val(Argument(b)));
  return compare_long(n, whole_in(b));
}

static int compare_string(bytes a, size_t size, value b) { return compare_text(a, size, String_val(b), string_size(b)); }

/* field by field: the type of the value, then the name, then the value */
static int compare_fields(rest a, value b) {
  field f;
  int found;
  for (; (found = next(&a, &f)) == FOUND; b = Field(b, 1)) {
    if (b == Val_emptylist) return 1;
    value name = Field(Field(b, 0), 0), v = Field(Field(b, 0), 1);
    int c = raw_rank(f.value.type) - value_rank(v);
    if (c) return c < 0 ? -1 : 1;
    if ((c = compare_string(f.name, f.name_size, name))) return c;
    if ((c = compare(f.value, v))) return c;
  }
  return found == BROKEN ? UNKNOWN : b == Val_emptylist ? 0 : -1;
}

static int compare_elements(rest a, value b) {
  field f;
  int found;
  for (; (found = next(&a, &f)) == FOUND; b = Field(b, 1)) {
    if (b == Val_emptylist) return 1;
    int c = compare(f.value, Field(b, 0));
    if (c) return c;
  }
  return found == BROKEN ? UNKNOWN : b == Val_emptylist ? 0 : -1;
}

static int compare_object_id(bytes a, value b) {
  const char *hex = String_val(b);
  if (string_size(b) != 24) return UNKNOWN;
  for (int i = 0; i < 24; i++) {
    int digit = i & 1 ? a[i / 2] & 15 : a[i / 2] >> 4, c = digit + (digit < 10 ? '0' : 'a' - 10) - (unsigned char)hex[i];
    if (c) return c < 0 ? -1 : 1;
  }
  return 0;
}

/* The data of subtype 2 begin with their own length, which counts here and which OCaml leaves out. */
static int compare_binary(raw a, value b) {
  value subtype = Field(b, 0), data = Field(b, 1);
  uint32_t length = subtype == Val_int(2) ? 4 : 0;
  int c = compare_long(a.size - 5, string_size(data) + length);
  if (!c) c = compare_long(a.at[4], Long_val(subtype));
  return c ? c : compare_string(a.at + 5 + length, a.size - 5 - length, data);
}

static int compare_regex(raw a, value b) {
  size_t pattern = strlen((const char *)a.at);
  int c = compare_string(a.at, pattern, Field(b, 0));
  return c ? c : compare_string(a.at + pattern + 1, a.size - pattern - 2, Field(b, 1));
}

int compare(raw a, value b) {
  int rank = raw_rank(a.type), c = rank - value_rank(b);
  if (c) return c < 0 ? -1 : 1;
  switch (a.type) {
    case INT32: case INT64: case DOUBLE: case DECIMAL: return compare_numbers(a, b);
    case STRING: case SYMBOL: case CODE: return compare_string(text(a), text_size(a), Argument(b));
    case DOCUMENT: return compare_fields(inside(a), Argument(b));
    case ARRAY: return compare_elements(inside(a), Argument(b));
    case OBJECT_ID: return compare_object_id(a.at, Argument(b));
    case BOOL: return compare_long(*a.at != 0, Bool_val(Argument(b)));
    case DATE: return compare_long(load64(a.at), Int64_val(Argument(b)));
    case TIMESTAMP: {
      int t = compare_long(load32(a.at + 4), (uint32_t)Long_val(Field(b, 0)));
      return t ? t : compare_long(load32(a.at), (uint32_t)Long_val(Field(b, 1)));
    }
    case BINARY: return compare_binary(a, b);
    case REGEX: return compare_regex(a, b);
    case NOTHING: case UNDEFINED: case MIN_KEY: case MAX_KEY: return 0;
    default: return UNKNOWN; /* DBPointer, code with a scope */
  }
}
