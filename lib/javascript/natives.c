/* What helpers.js is made of: the values that JavaScript has not got, how they are made and what can be asked of them. */

#define CAML_INTERNALS
#define _GNU_SOURCE
#include "script.h"

#include <caml/md5.h>
#include <decimal.h>
#include <errno.h>
#include <math.h>
#include <stdarg.h>
#include <stdlib.h>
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

/* Bytes from a text, or -1 if it does not say any. There is room for all of them. */
static ptrdiff_t of_hex(const char *s, size_t size, uint8_t *to) {
  if (size % 2) return -1;
  for (size_t i = 0; i < size; i++) {
    burrow_passed(i);
    const int c = s[i], n = c >= '0' && c <= '9' ? c - '0' : (c | 32) >= 'a' && (c | 32) <= 'f' ? (c | 32) - 'a' + 10 : -1;
    if (n < 0) return -1;
    to[i / 2] = (uint8_t)(i % 2 ? to[i / 2] | n : n << 4);
  }
  return (ptrdiff_t)(size / 2);
}

static ptrdiff_t of_base64(const char *s, size_t size, uint8_t *to) {
  size_t n = 0, end = size;
  uint32_t bits = 0;
  if (size % 4) return -1;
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

static JSValue long_of(JSContext *ctx, int argc, JSValueConst *argv) {
  if (argc == 0) return new_long(ctx, 0);
  const boxed *b = unboxed(argv[0]);
  if (b && b->type == INT64) return new_long(ctx, long_in(b));
  if (JS_IsString(argv[0])) {
    size_t size;
    char *end;
    const char *s = JS_ToCStringLen(ctx, &size, argv[0]);
    if (!s) return JS_EXCEPTION;
    errno = 0;
    const bool may_be_one = size > 0 && size < 1024;
    const long long n = may_be_one ? strtoll(s, &end, 10) : 0;
    const bool is_whole = may_be_one && end == s + size && errno == 0;
    JS_FreeCString(ctx, s);
    return is_whole ? new_long(ctx, n) : refuse(ctx, 2, "could not convert string to long long");
  }
  double f;
  if (JS_ToFloat64(ctx, &f, argv[0])) return JS_EXCEPTION;
  if (f != trunc(f) || !(fabs(f) < 0x1p63)) return refuse(ctx, 2, "number passed to NumberLong must be representable as an int64_t");
  return new_long(ctx, (int64_t)f);
}

static JSValue decimal_of(JSContext *ctx, int argc, JSValueConst *argv) {
  decimal d = { 0 };
  const boxed *b = argc > 0 ? unboxed(argv[0]) : NULL;
  if (b && b->type == DECIMAL) return box(ctx, DECIMAL128, DECIMAL, b->at, 16);
  if (argc > 0 && JS_IsNumber(argv[0])) {
    double f;
    JS_ToFloat64(ctx, &f, argv[0]);
    d = decimal_of_double(f);
  } else if (argc > 0) {
    char room[128];
    size_t size;
    const char *s = JS_ToCStringLen(ctx, &size, argv[0]);
    if (!s) return JS_EXCEPTION;
    bool is_one = size > 0 && size < sizeof room;
    if (is_one) {
      const size_t sign = *s == '+';
      for (size_t i = sign; i < size; i++) room[i - sign] = s[i] == 'e' ? 'E' : s[i];
      is_one = decimal_of_text((bytes)room, size - sign, &d);
    }
    JS_FreeCString(ctx, s);
    if (!is_one) return refuse(ctx, 2, "Input is not a valid Decimal128 value.");
  }
  uint8_t to[16];
  put_decimal(to, &d);
  return box(ctx, DECIMAL128, DECIMAL, to, 16);
}

/* ---- the others ---------------------------------------------------------------------------------------- */

static JSValue id_of(JSContext *ctx, int argc, JSValueConst *argv) {
  uint8_t id[12];
  if (argc == 0 || JS_IsUndefined(argv[0])) {
    const uint32_t seconds = big32((uint32_t)time(NULL));
    memcpy(id, &seconds, 4);
    if (getentropy(id + 4, 8)) return refuse(ctx, 1, "no random numbers");
    return box(ctx, OBJECT, OBJECT_ID, id, 12);
  }
  const boxed *b = unboxed(argv[0]);
  if (b && b->type == OBJECT_ID) return box(ctx, OBJECT, OBJECT_ID, b->at, 12);
  size_t size;
  const char *s = JS_ToCStringLen(ctx, &size, argv[0]);
  if (!s) return JS_EXCEPTION;
  const bool is_long_enough = size == 24, is_one = is_long_enough && of_hex(s, size, id) == 12;
  JS_FreeCString(ctx, s);
  return is_one ? box(ctx, OBJECT, OBJECT_ID, id, 12) : refuse(ctx, 10448, is_long_enough ? "invalid object id: not hex" : "invalid object id: length");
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

enum maker { NEW_LONG, NEW_INT, NEW_DECIMAL, NEW_ID, NEW_BYTES, NEW_HEX, NEW_UUID, NEW_MD5, NEW_STAMP, NEW_ONES };

static JSValue binary_of(JSContext *ctx, int argc, JSValueConst *argv, enum maker what) {
  int subtype = what == NEW_UUID ? 3 : what == NEW_MD5 ? 5 : 0;
  const bool says = what == NEW_BYTES || what == NEW_HEX;
  uint8_t id[16];
  if (what == NEW_UUID && (argc == 0 || JS_IsUndefined(argv[0]))) {
    if (getentropy(id, 16)) return refuse(ctx, 1, "no random numbers");
    id[6] = (uint8_t)((id[6] & 15) | 0x40), id[8] = (uint8_t)((id[8] & 63) | 0x80);
    return bytes_of(ctx, 4, id, 16);
  }
  const char *name = what == NEW_BYTES ? "BinData" : what == NEW_HEX ? "HexData" : what == NEW_UUID ? "UUID" : "MD5";
  if (argc != (says ? 2 : 1)) return refuse(ctx, 2, "%s needs %d argument%s", name, says ? 2 : 1, says ? "s" : "");
  if (says) {
    double f = -1;
    if (!JS_IsNumber(argv[0]) || JS_ToFloat64(ctx, &f, argv[0]) || !(f >= 0 && f <= 255))
      return refuse(ctx, 2, "%s subtype must be a Number between 0 and 255 inclusive", name);
    subtype = (int)f;
  }
  size_t size, n = 0;
  const char *s = JS_ToCStringLen(ctx, &size, argv[says]);
  if (!s) return JS_EXCEPTION;
  char *plain = js_malloc(ctx, size + 1);
  for (size_t i = 0; i < size; i++) {
    burrow_passed(i);
    if (what != NEW_UUID || s[i] != '-') plain[n++] = s[i];
  }
  uint8_t *to = js_malloc(ctx, n + 3);
  const ptrdiff_t got = what == NEW_BYTES ? of_base64(plain, n, to) : of_hex(plain, n, to);
  JSValue v = got >= 0 && (says || got == 16) ? bytes_of(ctx, subtype, to, (size_t)got)
    : what == NEW_BYTES ? refuse(ctx, 10270, "invalid base64")
    : what == NEW_UUID ? refuse(ctx, 207, "Invalid UUID string: %.64s", s)
    : refuse(ctx, 9, "The input string is not a valid hex string");
  js_free(ctx, plain), js_free(ctx, to);
  JS_FreeCString(ctx, s);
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

static JSValue make(JSContext *ctx, JSValueConst target, int argc, JSValueConst *argv, int what) {
  switch ((enum maker)what) {
  case NEW_LONG: return long_of(ctx, argc, argv);
  case NEW_INT: {
    int32_t n = 0;
    if (argc > 0 && JS_ToInt32(ctx, &n, argv[0])) return JS_EXCEPTION;
    n = (int32_t)little32((uint32_t)n);
    return box(ctx, INT, INT32, &n, 4);
  }
  case NEW_DECIMAL: return decimal_of(ctx, argc, argv);
  case NEW_ID: return id_of(ctx, argc, argv);
  case NEW_STAMP: return stamp_of(ctx, argc, argv);
  default: return binary_of(ctx, argc, argv, (enum maker)what);
  }
}

/* ---- questions -------------------------------------------------------------------------------------------- */

enum question { TEXT, NUMBER, UPPER, LOWER, HEX, PURPOSE, SIZE, TYPE, BSON_SIZE, DIGEST, SLEEP };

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
    const char *s = JS_ToCStringLen(ctx, &size, v);
    if (!s) return JS_EXCEPTION;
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
    double ms = 0;
    if (JS_ToFloat64(ctx, &ms, v)) return JS_EXCEPTION;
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
    { "BinData", NEW_BYTES, BYTES }, { "Timestamp", NEW_STAMP, STAMP }, { "HexData", NEW_HEX, -1 }, { "UUID", NEW_UUID, -1 }, { "MD5", NEW_MD5, -1 } };
  static const char *const questions[] = { "text", "number", "upper", "lower", "hex", "purpose", "size", "type", "bsonsize", "md5", "sleep" };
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
    JS_DefinePropertyValueStr(ctx, all, name, key, JS_PROP_CONFIGURABLE | JS_PROP_WRITABLE);
  }
  for (int i = 0; i < (int)(sizeof questions / sizeof *questions); i++)
    JS_SetPropertyStr(ctx, native, questions[i], JS_NewCFunctionMagic(ctx, about, questions[i], 1, JS_CFUNC_generic_magic, i));
  JS_SetPropertyStr(ctx, native, "valueOf", JS_NewCFunction(ctx, number_of, "valueOf", 0));
  JS_SetPropertyStr(ctx, native, "kinds", kinds);
  JS_SetPropertyStr(ctx, all, "native", native);
  JS_FreeValue(ctx, all);
}
