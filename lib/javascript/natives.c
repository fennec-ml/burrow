/* What helpers.js is made of: the values that JavaScript has not got, how they are made and what can be asked of them. */

#define CAML_INTERNALS
#define _GNU_SOURCE
#include "script.h"

#include <caml/md5.h>
#include <ctype.h>
#include <decimal.h>
#include <errno.h>
#include <math.h>
#include <stdarg.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <sys/random.h>
#include <time.h>
#include <unistd.h>

JSValue refuse(JSContext *ctx, int code, const char *format, ...) {
  char text[256];
  va_list all;
  va_start(all, format);
  vsnprintf(text, sizeof text, format, all);
  va_end(all);
  JS_ThrowPlainError(ctx, "%s", text);
  JSValue e = JS_GetException(ctx);
  JS_DefinePropertyValueStr(ctx, e, "code", JS_NewInt32(ctx, code), JS_PROP_C_W_E);
  JS_DefinePropertyValueStr(ctx, e, "reason", JS_NewString(ctx, text), JS_PROP_C_W_E);
  JS_DefinePropertyValue(ctx, e, this_script()->number, JS_NewInt32(ctx, code), 0);
  return JS_Throw(ctx, e);
}

/* ---- texts ---------------------------------------------------------------------------------------- */

static const char letters[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/", digits[] = "0123456789abcdef";

static JSValue hex(JSContext *ctx, const uint8_t *at, size_t size) {
  char *s = js_malloc(ctx, 2 * size + 1);
  for (size_t i = 0; i < size; i++) {
    burrow_passed(i);
    s[2 * i] = digits[at[i] >> 4], s[2 * i + 1] = digits[at[i] & 15];
  }
  JSValue v = JS_NewStringLen(ctx, s, 2 * size);
  js_free(ctx, s);
  return v;
}

static JSValue base64(JSContext *ctx, const uint8_t *at, size_t size) {
  const size_t all = (size + 2) / 3 * 4;
  char *s = js_malloc(ctx, all + 1);
  for (size_t i = 0, to = 0; i < size; i += 3, to += 4) {
    burrow_passed(to);
    const uint32_t n = (uint32_t)at[i] << 16 | (i + 1 < size ? (uint32_t)at[i + 1] << 8 : 0) | (i + 2 < size ? at[i + 2] : 0);
    for (int k = 0; k < 4; k++) s[to + (size_t)k] = i + (size_t)k > size ? '=' : letters[n >> (18 - 6 * k) & 63];
  }
  JSValue v = JS_NewStringLen(ctx, s, all);
  js_free(ctx, s);
  return v;
}

/* Bytes from a text, where there is room for all of them. This gives the first character that is no digit, or NULL. */
static const char *of_hex(const char *s, size_t size, uint8_t *to) {
  for (size_t i = 0; i < size; i++) {
    burrow_passed(i);
    const int c = s[i], n = c >= '0' && c <= '9' ? c - '0' : (c | 32) >= 'a' && (c | 32) <= 'f' ? (c | 32) - 'a' + 10 : -1;
    if (n < 0) return s + i;
    to[i / 2] = (uint8_t)(i % 2 ? to[i / 2] | n : n << 4);
  }
  return NULL;
}

/* and this how many bytes there are, or -1 */
static ptrdiff_t of_base64(const char *s, size_t size, uint8_t *to) {
  size_t n = 0, end = size;
  uint32_t bits = 0;
  while (end > 0 && size - end < 2 && s[end - 1] == '=') end--;
  for (size_t i = 0; i < end; i++) {
    burrow_passed(i);
    const char *at = s[i] ? strchr(letters, s[i]) : NULL;
    if (!at) return -1;
    bits = bits << 6 | (uint32_t)(at - letters);
    if (i % 4 == 3) to[n++] = (uint8_t)(bits >> 16), to[n++] = (uint8_t)(bits >> 8), to[n++] = (uint8_t)bits, bits = 0;
  }
  if (end % 4 == 2) to[n++] = (uint8_t)(bits >> 4);
  if (end % 4 == 3) to[n++] = (uint8_t)(bits >> 10), to[n++] = (uint8_t)(bits >> 2);
  return (ptrdiff_t)n;
}

/* ---- numbers ---------------------------------------------------------------------------------------- */

static int64_t long_in(const boxed *b) { return (int64_t)load64(b->at); }
static JSValue new_long(JSContext *ctx, int64_t n) { const uint64_t bits = little64((uint64_t)n); return box(ctx, LONG, INT64, &bits, 8); }

static bool long_of_text(const char *s, size_t size, int64_t *n) {
  char *end;
  burrow_worked(size);
  errno = 0;
  *n = strtoll(s, &end, 10);
  return size > 0 && !isspace((unsigned char)*s) && end == s + size && errno == 0;
}

/* The halves say what it is. The number in front of them is only near to it if it is large, and nobody looks at that. */
static JSValue long_of_halves(JSContext *ctx, JSValueConst *argv) {
  static const char *const names[] = { "floatApprox", "top", "bottom" };
  double f[3];
  for (int i = 0; i < 3; i++) if (!JS_IsNumber(argv[i])) return refuse(ctx, 2, "%s must be a number", names[i]);
  for (int i = 1; i < 3; i++) {
    JS_ToFloat64(ctx, &f[i], argv[i]);
    if (!(f[i] >= 0 && f[i] <= UINT32_MAX && f[i] == trunc(f[i]))) return refuse(ctx, 2, "%s must be a 32 bit unsigned number", names[i]);
  }
  return new_long(ctx, (int64_t)((uint64_t)f[1] << 32 | (uint64_t)f[2]));
}

static JSValue long_of(JSContext *ctx, int argc, JSValueConst *argv) {
  int64_t n = 0;
  if (argc == 3) return long_of_halves(ctx, argv);
  if (argc > 1) return refuse(ctx, 2, "NumberLong needs 0, 1 or 3 arguments");
  const boxed *b = argc > 0 ? unboxed(argv[0]) : NULL;
  if (b && b->type == INT64) n = long_in(b);
  else if (argc > 0 && JS_IsString(argv[0])) {
    size_t size;
    const char *s = JS_ToCStringLen(ctx, &size, argv[0]);
    if (!s) return JS_EXCEPTION;
    const bool is_whole = long_of_text(s, size, &n);
    JS_FreeCString(ctx, s);
    if (!is_whole) return refuse(ctx, 2, "could not convert string to long long");
  } else if (argc > 0 && JS_IsNumber(argv[0])) {
    double f;
    JS_ToFloat64(ctx, &f, argv[0]);
    if (f != trunc(f) || !(fabs(f) < 0x1p63)) return refuse(ctx, 2, "number passed to NumberLong must be representable as an int64_t");
    n = (int64_t)f;
  } else if (argc > 0 && JS_ToInt64(ctx, &n, argv[0])) return JS_EXCEPTION;
  return new_long(ctx, n);
}

static bool is_word(const char *s, const char *end, const char *word) { return (size_t)(end - s) == strlen(word) && !strncasecmp(s, word, strlen(word)); }

/* A decimal however somebody writes it, with any number of digits. It is only EXACT if those that there is no room for are zeros, and there is such a power. */
static enum { NO_DECIMAL, OUT_OF_RANGE, EXACT } spelled_decimal(const char *s, size_t size, decimal *d) {
  enum { KEPT = 34, LEAST = -6176, MOST = 6111 };
  const wide full = (wide)1000000000000000 * 1000000000000000000; /* with 34 digits */
  const char *const end = s + size;
  int64_t power = 0;
  int kept = 0;
  bool has_digits = false, has_point = false, is_exact = true;
  *d = (decimal){ .is_negative = s < end && *s == '-' };
  if (s < end && (*s == '-' || *s == '+')) s++;
  if (is_word(s, end, "nan")) { *d = (decimal){ .kind = NOT_A_NUMBER }; return EXACT; }
  if (is_word(s, end, "inf") || is_word(s, end, "infinity")) { d->kind = INFINITE; return EXACT; }
  for (; s < end && (*s | 32) != 'e'; s++) {
    burrow_passed((size_t)(end - s));
    if (*s == '.' && !has_point) { has_point = true; continue; }
    const uint8_t digit = (uint8_t)(*s - '0');
    if (digit > 9) return NO_DECIMAL;
    has_digits = true;
    if (kept == KEPT) is_exact = is_exact && digit == 0, power++;
    else if (kept > 0 || digit > 0) d->digits = d->digits * 10 + digit, kept++;
    power -= has_point;
  }
  if (!has_digits) return NO_DECIMAL;
  if (s < end) {
    const bool is_down = ++s < end && *s == '-';
    int64_t more = 0;
    if (s < end && (*s == '-' || *s == '+')) s++;
    if (s == end) return NO_DECIMAL;
    for (; s < end; s++) {
      burrow_passed((size_t)(end - s));
      if ((uint8_t)(*s - '0') > 9) return NO_DECIMAL;
      if (more < 1000000000000) more = more * 10 + *s - '0'; /* no text has so many digits that this is not enough */
    }
    power += is_down ? -more : more;
  }
  if (kept == 0) power = power < LEAST ? LEAST : power > MOST ? MOST : power;
  while (power > MOST && d->digits < full) d->digits *= 10, power--;
  while (power < LEAST && d->digits % 10 == 0) d->digits /= 10, power++;
  d->power = (int32_t)power;
  return is_exact && power >= LEAST && power <= MOST ? EXACT : OUT_OF_RANGE;
}

static JSValue new_decimal(JSContext *ctx, decimal d) {
  uint8_t to[16];
  put_decimal(to, &d);
  return box(ctx, DECIMAL128, DECIMAL, to, 16);
}

static JSValue decimal_of(JSContext *ctx, int argc, JSValueConst *argv) {
  if (argc == 0) return new_decimal(ctx, (decimal){ 0 });
  if (argc > 1) return refuse(ctx, 2, "NumberDecimal takes 0 or 1 arguments");
  const boxed *b = unboxed(argv[0]);
  if (b && b->type == DECIMAL) return box(ctx, DECIMAL128, DECIMAL, b->at, 16);
  if (b && (b->type == INT64 || b->type == INT32)) return new_decimal(ctx, decimal_of_long(b->type == INT64 ? long_in(b) : (int32_t)load32(b->at)));
  if (JS_IsNumber(argv[0])) {
    double f;
    JS_ToFloat64(ctx, &f, argv[0]);
    return new_decimal(ctx, decimal_of_double(f));
  }
  if (!JS_IsString(argv[0])) return refuse(ctx, 2, "Unable to write Decimal128 value.");
  decimal d;
  size_t size;
  const char *s = JS_ToCStringLen(ctx, &size, argv[0]);
  if (!s) return JS_EXCEPTION;
  const int is = spelled_decimal(s, size, &d);
  JS_FreeCString(ctx, s);
  if (is == EXACT) return new_decimal(ctx, d);
  return refuse(ctx, 2, is == NO_DECIMAL ? "Input is not a valid Decimal128 value." : "Input out of range of Decimal128 value (inexact).");
}

/* ---- the others ---------------------------------------------------------------------------------------- */

static JSValue id_of(JSContext *ctx, int argc, JSValueConst *argv) {
  uint8_t id[12];
  if (argc == 0) {
    const uint32_t seconds = big32((uint32_t)time(NULL));
    memcpy(id, &seconds, 4);
    if (getentropy(id + 4, 8)) return refuse(ctx, 1, "no random numbers");
    return box(ctx, OBJECT, OBJECT_ID, id, 12);
  }
  size_t size;
  const char *s = JS_ToCStringLen(ctx, &size, argv[0]);
  if (!s) return JS_EXCEPTION;
  const bool is_one = size == 24 && !of_hex(s, size, id);
  JS_FreeCString(ctx, s);
  if (is_one) return box(ctx, OBJECT, OBJECT_ID, id, 12);
  return size == 24 ? refuse(ctx, 10430, "invalid object id: not hex") : refuse(ctx, 10448, "invalid object id: length");
}

/* a value of BSON: its size, what it is for, and the bytes */
static JSValue bytes_of(JSContext *ctx, int subtype, const uint8_t *at, size_t size) {
  uint8_t *all = js_malloc(ctx, size + 5);
  const uint32_t n = little32((uint32_t)size);
  memcpy(all, &n, 4);
  all[4] = (uint8_t)subtype;
  if (size) memcpy(all + 5, at, size);
  JSValue v = box(ctx, BYTES, BINARY, all, size + 5);
  js_free(ctx, all);
  return v;
}

static JSValue bytes_of_hex(JSContext *ctx, int subtype, JSValueConst v) {
  if (!JS_IsString(v)) return refuse(ctx, 2, "BinData data must be a String");
  size_t size;
  const char *s = JS_ToCStringLen(ctx, &size, v);
  if (!s) return JS_EXCEPTION;
  uint8_t *to = js_malloc(ctx, size / 2 + 1);
  const char *const other = size % 2 ? NULL : of_hex(s, size, to);
  JSValue all = size % 2 ? refuse(ctx, 2, "BinData hex string must be an even length")
    : other ? refuse(ctx, 9, "The character \\x%02x failed to parse from hex.", (uint8_t)*other) : bytes_of(ctx, subtype, to, size / 2);
  js_free(ctx, to);
  JS_FreeCString(ctx, s);
  return all;
}

static JSValue bytes_of_base64(JSContext *ctx, int subtype, JSValueConst v) {
  if (!JS_IsString(v)) return refuse(ctx, 2, "BinData data must be a String");
  size_t size;
  const char *s = JS_ToCStringLen(ctx, &size, v);
  if (!s) return JS_EXCEPTION;
  uint8_t *to = js_malloc(ctx, size + 3);
  const ptrdiff_t n = size % 4 ? 0 : of_base64(s, size, to);
  JSValue all = size % 4 ? refuse(ctx, 10270, "invalid base64") : n < 0 ? refuse(ctx, 40537, "Invalid base64 character")
    : bytes_of(ctx, subtype, to, (size_t)n);
  js_free(ctx, to);
  JS_FreeCString(ctx, s);
  return all;
}

/* As text with its four dashes it is one of today. Without them it is one of those that drivers wrote long ago. */
static JSValue uuid_of(JSContext *ctx, int argc, JSValueConst *argv) {
  uint8_t id[16];
  if (argc > 1) return refuse(ctx, 2, "UUID needs 0 or 1 arguments");
  if (argc == 0) {
    if (getentropy(id, 16)) return refuse(ctx, 1, "no random numbers");
    id[6] = (uint8_t)((id[6] & 15) | 0x40), id[8] = (uint8_t)((id[8] & 63) | 0x80);
    return bytes_of(ctx, 4, id, 16);
  }
  size_t size;
  const char *s = JS_ToCStringLen(ctx, &size, argv[0]);
  if (!s) return JS_EXCEPTION;
  char digits[32];
  bool is_one = size == 36;
  for (int i = 0, n = 0; i < 36 && is_one; i++) {
    if (i == 8 || i == 13 || i == 18 || i == 23) is_one = s[i] == '-';
    else digits[n++] = s[i];
  }
  JSValue all = is_one && !of_hex(digits, 32, id) ? bytes_of(ctx, 4, id, 16) : size == 32 ? bytes_of_hex(ctx, 3, argv[0])
    : refuse(ctx, 207, "Invalid UUID string: %.200s", s);
  JS_FreeCString(ctx, s);
  return all;
}

static JSValue md5_of(JSContext *ctx, int argc, JSValueConst *argv) {
  size_t size;
  if (argc != 1) return refuse(ctx, 2, "MD5 needs 1 argument");
  const char *s = JS_ToCStringLen(ctx, &size, argv[0]);
  if (!s) return JS_EXCEPTION;
  JS_FreeCString(ctx, s);
  return size == 32 ? bytes_of_hex(ctx, 5, argv[0]) : refuse(ctx, 2, "MD5 string must have 32 characters");
}

static JSValue binary_of(JSContext *ctx, int argc, JSValueConst *argv, bool is_hex) {
  double f = -1;
  if (argc != 2) return refuse(ctx, 2, is_hex ? "HexData needs 2 arguments" : "BinData takes 2 arguments -- BinData(subtype,data)");
  if (JS_IsNumber(argv[0])) JS_ToFloat64(ctx, &f, argv[0]);
  const bool is_whole = fabs(f) < 0x1p31 && f == trunc(f);
  uint64_t bits;
  memcpy(&bits, &f, 8);
  /* what a mongod makes of a number that is no int: its lower bits here, and another mistake there */
  const int subtype = is_whole || !is_hex ? (is_whole || (f >= 0 && f <= 255) ? (int)f : -2) : (int32_t)(uint32_t)bits;
  if (subtype == -2 && !is_whole) return refuse(ctx, 6123400, "BinData sub type must be between 0 and 255");
  if (subtype < 0 || subtype > 255) return refuse(ctx, 2, "%s subtype must be a Number between 0 and 255 inclusive", is_hex ? "HexData" : "BinData");
  return is_hex ? bytes_of_hex(ctx, subtype, argv[1]) : bytes_of_base64(ctx, subtype, argv[1]);
}

/* Code as a text. In a document it is code again, with its scope if that is an object. */
static JSValue code_of(JSContext *ctx, int argc, JSValueConst *argv) {
  if (argc > 2) return refuse(ctx, 2, "Code needs 0, 1 or 2 arguments");
  if (argc > 0 && !JS_IsString(argv[0])) return refuse(ctx, 2, "code must be a string");
  if (argc > 1 && !JS_IsObject(argv[1])) return refuse(ctx, 2, "scope must be an object");
  JSValue v = JS_NewObjectProtoClass(ctx, this_script()->prototypes[SOURCE], SOURCES);
  JS_DefinePropertyValueStr(ctx, v, "code", argc > 0 ? JS_DupValue(ctx, argv[0]) : JS_NewString(ctx, ""), JS_PROP_C_W_E);
  if (argc > 1) JS_DefinePropertyValueStr(ctx, v, "scope", JS_DupValue(ctx, argv[1]), JS_PROP_C_W_E);
  return v;
}

/* what old databases have instead of a DBRef */
static JSValue pointer_of(JSContext *ctx, int argc, JSValueConst *argv) {
  if (argc != 2) return refuse(ctx, 2, "DBPointer needs 2 arguments");
  if (!JS_IsString(argv[0])) return refuse(ctx, 2, "DBPointer 1st parameter must be a string");
  if (!is_id(argv[1])) return refuse(ctx, 2, "DBPointer 2nd parameter must be an ObjectId");
  JSValue v = JS_NewObjectProtoClass(ctx, this_script()->prototypes[PLACE], PLACES);
  JS_DefinePropertyValueStr(ctx, v, "ns", JS_DupValue(ctx, argv[0]), JS_PROP_C_W_E);
  JS_DefinePropertyValueStr(ctx, v, "id", JS_DupValue(ctx, argv[1]), JS_PROP_C_W_E);
  return v;
}

JSValue new_stamp(JSContext *ctx, uint32_t seconds, uint32_t increment) {
  JSValue v = JS_NewObjectProtoClass(ctx, this_script()->prototypes[STAMP], STAMPS);
  JS_DefinePropertyValueStr(ctx, v, "t", JS_NewUint32(ctx, seconds), JS_PROP_C_W_E);
  JS_DefinePropertyValueStr(ctx, v, "i", JS_NewUint32(ctx, increment), JS_PROP_C_W_E);
  return v;
}

bool part_of_stamp(JSContext *ctx, enum part part, JSValueConst v, uint32_t *n) {
  const char *const name = part == SECONDS ? "time (seconds)" : "increment";
  double f = 0;
  if (!JS_IsNumber(v)) { refuse(ctx, 2, "Timestamp %s must be a number", name); return false; }
  JS_ToFloat64(ctx, &f, v);
  f = isfinite(f) ? trunc(f) : 0;
  const bool is_one = f >= 0 && f <= 4294967295.;
  if (is_one) *n = (uint32_t)f;
  else refuse(ctx, 2, "Timestamp %s must be non-negative and not greater than 4294967295, got %.17g", name, f);
  return is_one;
}

static JSValue stamp_of(JSContext *ctx, int argc, JSValueConst *argv) {
  uint32_t seconds = 0, increment = 0;
  if (argc != 0 && argc != 2) return refuse(ctx, 2, "Timestamp needs 0 or 2 arguments");
  if (argc == 2 && !(part_of_stamp(ctx, SECONDS, argv[0], &seconds) && part_of_stamp(ctx, INCREMENT, argv[1], &increment))) return JS_EXCEPTION;
  return new_stamp(ctx, seconds, increment);
}

static JSValue int_of(JSContext *ctx, int argc, JSValueConst *argv) {
  int32_t n = 0;
  if (argc > 1) return refuse(ctx, 2, "NumberInt takes 0 or 1 arguments");
  if (argc > 0 && JS_ToInt32(ctx, &n, argv[0])) return JS_EXCEPTION;
  n = (int32_t)little32((uint32_t)n);
  return box(ctx, INT, INT32, &n, 4);
}

enum maker { NEW_LONG, NEW_INT, NEW_DECIMAL, NEW_ID, NEW_BYTES, NEW_HEX, NEW_UUID, NEW_MD5, NEW_STAMP, NEW_CODE, NEW_POINTER, NEW_ONES };

static JSValue make(JSContext *ctx, JSValueConst target, int argc, JSValueConst *argv, int what) {
  switch ((enum maker)what) {
  case NEW_LONG: return long_of(ctx, argc, argv);
  case NEW_INT: return int_of(ctx, argc, argv);
  case NEW_DECIMAL: return decimal_of(ctx, argc, argv);
  case NEW_ID: return id_of(ctx, argc, argv);
  case NEW_UUID: return uuid_of(ctx, argc, argv);
  case NEW_MD5: return md5_of(ctx, argc, argv);
  case NEW_STAMP: return stamp_of(ctx, argc, argv);
  case NEW_CODE: return code_of(ctx, argc, argv);
  case NEW_POINTER: return pointer_of(ctx, argc, argv);
  default: return binary_of(ctx, argc, argv, what == NEW_HEX);
  }
}

/* ---- questions -------------------------------------------------------------------------------------------- */

enum question { TEXT, NUMBER, UPPER, LOWER, HEX, PURPOSE, SIZE, TYPE, DIGITS, BSON_SIZE, DIGEST, SLEEP, REFUSE };

static JSValue about(JSContext *ctx, JSValueConst this, int argc, JSValueConst *argv, int what) {
  JSValueConst v = argc > 0 ? argv[0] : JS_UNDEFINED;
  const boxed *b = unboxed(v);
  if (what == BSON_SIZE) {
    if (argc != 1) return refuse(ctx, 2, "bsonsize needs 1 argument");
    if (JS_IsNull(v)) return JS_NewInt32(ctx, 0);
    if (!JS_IsObject(v)) return refuse(ctx, 2, "argument to bsonsize has to be an object");
    buffer to = { 0 };
    const bool is = put_whole(ctx, &to, v) && document_fits(ctx, to.size);
    js_free(ctx, to.at);
    return is ? JS_NewInt64(ctx, (int64_t)to.size) : JS_EXCEPTION;
  }
  if (what == DIGEST) {
    uint8_t digest[16];
    size_t size;
    if (argc != 1 || !JS_IsString(v)) return refuse(ctx, 10261, "hex_md5 takes a single string argument -- hex_md5(string)");
    const char *s = JS_ToCStringLen(ctx, &size, v);
    if (!s) return JS_EXCEPTION;
    mend((uint8_t *)s, size);
    struct MD5Context md5;
    caml_MD5Init(&md5);
    for (size_t i = 0; i < size; i += 1 << 14) {
      burrow_passed(i);
      caml_MD5Update(&md5, (uint8_t *)s + i, size - i < 1 << 14 ? size - i : 1 << 14);
    }
    caml_MD5Final(digest, &md5);
    JS_FreeCString(ctx, s);
    return hex(ctx, digest, 16);
  }
  if (what == SLEEP) {
    double ms;
    if (argc != 1 || !JS_IsNumber(v)) return refuse(ctx, 16259, "sleep takes a single numeric argument -- sleep(milliseconds)");
    JS_ToFloat64(ctx, &ms, v);
    struct timespec now, end;
    clock_gettime(CLOCK_MONOTONIC, &end);
    if (!(ms > 0)) return JS_UNDEFINED;
    const double until = (double)end.tv_sec * 1e3 + (double)end.tv_nsec / 1e6 + ms;
    for (;;) {
      clock_gettime(CLOCK_MONOTONIC, &now);
      const double left = until - ((double)now.tv_sec * 1e3 + (double)now.tv_nsec / 1e6);
      if (left <= 0) return JS_UNDEFINED;
      usleep(left > 0.1 ? 100 : (useconds_t)(left * 1000) + 1);
      burrow_look();
    }
  }
  if (what == REFUSE) {
    int32_t code;
    const char *s = argc < 2 || JS_ToInt32(ctx, &code, v) ? NULL : JS_ToCString(ctx, argv[1]);
    if (s) refuse(ctx, code, "%s", s), JS_FreeCString(ctx, s);
    return JS_EXCEPTION;
  }
  if (what == DIGITS) {
    char room[32];
    double f = 0;
    if (JS_ToFloat64(ctx, &f, v)) return JS_EXCEPTION;
    return JS_NewStringLen(ctx, room, (size_t)snprintf(room, sizeof room, "%.16g", f));
  }
  if (what == TYPE) return b ? JS_NewInt32(ctx, b->type) : JS_UNDEFINED;
  if (!b) return JS_ThrowTypeError(ctx, "not a value of this kind");
  switch (b->type) {
  case INT64: {
    const int64_t n = long_in(b);
    char text[24];
    if (what == NUMBER) return JS_NewNumber(ctx, (double)n);
    if (what == UPPER) return JS_NewInt32(ctx, (int32_t)(n >> 32));
    if (what == LOWER) return JS_NewUint32(ctx, (uint32_t)n);
    return JS_NewStringLen(ctx, text, (size_t)snprintf(text, sizeof text, "%lld", (long long)n));
  }
  case INT32: return JS_NewInt32(ctx, (int32_t)load32(b->at));
  case DECIMAL: {
    char text[LONGEST_SPELLED];
    const decimal d = decimal_at(b->at);
    return JS_NewStringLen(ctx, text, (size_t)spell_decimal(&d, text));
  }
  case OBJECT_ID: return what == NUMBER ? JS_NewUint32(ctx, load_big32(b->at)) : hex(ctx, b->at, 12);
  case BINARY:
    if (what == PURPOSE) return JS_NewInt32(ctx, b->at[4]);
    if (what == SIZE) return JS_NewUint32(ctx, b->size - 5);
    return what == HEX ? hex(ctx, b->at + 5, b->size - 5) : base64(ctx, b->at + 5, b->size - 5);
  default: return JS_UNDEFINED;
  }
}

/* NumberLong is compared as a number all the time, so that is C. */
static JSValue number_of(JSContext *ctx, JSValueConst this, int argc, JSValueConst *argv) {
  const boxed *b = unboxed(this);
  if (!b || (b->type != INT64 && b->type != INT32)) return JS_ThrowTypeError(ctx, "not a NumberLong");
  return b->type == INT64 ? JS_NewNumber(ctx, (double)long_in(b)) : JS_NewInt32(ctx, (int32_t)load32(b->at));
}

/* ---- where they are found ------------------------------------------------------------------------------------ */

void define_natives(JSContext *ctx) {
  static const struct { const char *name; enum maker what; int kind; } makers[] = {
    { "NumberLong", NEW_LONG, LONG }, { "NumberInt", NEW_INT, INT }, { "NumberDecimal", NEW_DECIMAL, DECIMAL128 }, { "ObjectId", NEW_ID, OBJECT },
    { "BinData", NEW_BYTES, BYTES }, { "Timestamp", NEW_STAMP, STAMP }, { "HexData", NEW_HEX, -1 }, { "UUID", NEW_UUID, -1 }, { "MD5", NEW_MD5, -1 },
    { "Code", NEW_CODE, SOURCE }, { "DBPointer", NEW_POINTER, PLACE } };
  static const char *const questions[] = { "text", "number", "upper", "lower", "hex", "purpose", "size", "type", "digits", "bsonsize", "md5", "sleep",
    "refuse" };
  script *s = this_script();
  JSValue all = JS_GetGlobalObject(ctx), native = JS_NewObject(ctx), kinds = JS_NewArray(ctx);
  for (int i = 0; i < KINDS; i++) {
    s->prototypes[i] = JS_NewObject(ctx);
    JS_SetPropertyUint32(ctx, kinds, (uint32_t)i, JS_DupValue(ctx, s->prototypes[i]));
  }
  for (int i = 0; i < NEW_ONES; i++) {
    JSValue f = JS_NewCFunctionMagic(ctx, make, makers[i].name, 0, JS_CFUNC_constructor_or_func_magic, (int)makers[i].what);
    if (makers[i].kind >= 0) JS_SetConstructor(ctx, f, s->prototypes[makers[i].kind]);
    JS_DefinePropertyValueStr(ctx, all, makers[i].name, f, JS_PROP_CONFIGURABLE | JS_PROP_WRITABLE);
  }
  for (int i = SMALLEST; i <= GREATEST; i++) {
    JSValue key = JS_NewObjectProtoClass(ctx, s->prototypes[i], KEYS);
    const char *name = i == SMALLEST ? "MinKey" : "MaxKey";
    JS_SetConstructorBit(ctx, key, true);
    JS_DefinePropertyValueStr(ctx, key, "name", JS_NewString(ctx, name), JS_PROP_CONFIGURABLE);
    JS_DefinePropertyValueStr(ctx, key, "prototype", JS_DupValue(ctx, s->prototypes[i]), 0);
    *(i == SMALLEST ? &s->least : &s->greatest) = JS_DupValue(ctx, key);
    JS_DefinePropertyValueStr(ctx, all, name, key, JS_PROP_CONFIGURABLE | JS_PROP_WRITABLE);
  }
  for (int i = 0; i < (int)(sizeof questions / sizeof *questions); i++)
    JS_SetPropertyStr(ctx, native, questions[i], JS_NewCFunctionMagic(ctx, about, questions[i], i != SLEEP, JS_CFUNC_generic_magic, i));
  JS_SetPropertyStr(ctx, native, "valueOf", JS_NewCFunction(ctx, number_of, "valueOf", 0));
  JS_SetPropertyStr(ctx, native, "kinds", kinds);
  JS_SetPropertyStr(ctx, all, "native", native);
  JS_FreeValue(ctx, all);
}
