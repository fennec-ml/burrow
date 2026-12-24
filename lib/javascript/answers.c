/* From JavaScript to BSON. */

#include "script.h"

#include <math.h>

enum { DEEPEST = 150 };

/* ---- bytes ---------------------------------------------------------------------------------------- */

void put_bytes(JSContext *ctx, buffer *b, const void *at, size_t size) {
  if (b->room - b->size < size) {
    b->room = (b->size + size) * 2;
    b->at = js_realloc(ctx, b->at, b->room);
  }
  if (size) memcpy(b->at + b->size, at, size);
  b->size += size;
}

static void put_byte(JSContext *ctx, buffer *b, uint8_t n) { put_bytes(ctx, b, &n, 1); }
static void put_number(JSContext *ctx, buffer *b, uint32_t n) { n = little32(n); put_bytes(ctx, b, &n, 4); }
static void put_long(JSContext *ctx, buffer *b, uint64_t n) { n = little64(n); put_bytes(ctx, b, &n, 8); }

size_t begin_document(JSContext *ctx, buffer *b) { put_number(ctx, b, 0); return b->size - 4; }

static void say_size(buffer *b, size_t at) {
  const uint32_t size = little32((uint32_t)(b->size - at));
  memcpy(b->at + at, &size, 4);
}

void end_document(JSContext *ctx, buffer *b, size_t at) { put_byte(ctx, b, 0), say_size(b, at); }

static void put_name(JSContext *ctx, buffer *b, int type, const char *name, size_t size) {
  put_byte(ctx, b, (uint8_t)type);
  put_bytes(ctx, b, name, size);
  put_byte(ctx, b, 0);
}

static size_t place_name(char to[12], uint32_t n) { return (size_t)snprintf(to, 12, "%u", n); }

/* ---- values ------------------------------------------------------------------------------------------- */

/* All of JavaScript's numbers are doubles. */
static void put_double(JSContext *ctx, buffer *b, const char *name, size_t size, double f) {
  uint64_t bits;
  memcpy(&bits, &f, 8);
  put_name(ctx, b, DOUBLE, name, size), put_long(ctx, b, bits);
}

/* But what was an int in a document is one again. Fields mostly come in their order, so [r] stays behind the one that was found last. */
static bool was_int(raw of, rest *r, const field_name *name) {
  field f;
  for (int turn = 0; turn < 2; turn++) {
    while (next(r, &f) == FOUND) {
      burrow_worked(16);
      if (f.name_size == name->size && memcmp(f.name, name->at, name->size) == 0) return f.value.type == INT32;
    }
    *r = inside(of);
  }
  return false;
}

static bool is_int(JSValueConst v, int32_t *n) {
  const int tag = JS_VALUE_GET_NORM_TAG(v);
  if (tag == JS_TAG_INT) { *n = JS_VALUE_GET_INT(v); return true; }
  const double f = tag == JS_TAG_FLOAT64 ? JS_VALUE_GET_FLOAT64(v) : NAN;
  return fabs(f) < 0x1p31 && (*n = (int32_t)f) == f;
}

void mend(uint8_t *at, size_t size) {
  for (size_t i = 0; i + 2 < size; i++) {
    burrow_passed(i);
    if (at[i] == 0xed && at[i + 1] >= 0xa0) memcpy(at + i, "\xef\xbf\xbd", 3), i += 2;
  }
}

static bool put_string(JSContext *ctx, buffer *b, JSValueConst v) {
  size_t n;
  const char *s = JS_ToCStringLen(ctx, &n, v);
  if (!s) return false;
  put_number(ctx, b, (uint32_t)n + 1);
  put_bytes(ctx, b, s, n + 1);
  mend(b->at + b->size - n - 1, n);
  JS_FreeCString(ctx, s);
  return true;
}

static bool put_text(JSContext *ctx, buffer *b, int type, const char *name, size_t size, JSValueConst v) {
  put_name(ctx, b, type, name, size);
  return put_string(ctx, b, v);
}

/* what JavaScript gives for it itself, though somebody may have changed that */
static bool put_property(JSContext *ctx, buffer *b, JSValueConst v, const char *of) {
  JSValue s = JS_GetPropertyStr(ctx, v, of);
  size_t n = 0;
  const char *at = JS_IsException(s) ? NULL : JS_ToCStringLen(ctx, &n, s);
  JS_FreeValue(ctx, s);
  if (!at) return false;
  n = strnlen(at, n);
  put_bytes(ctx, b, at, n);
  mend(b->at + b->size - n, n);
  put_byte(ctx, b, 0);
  JS_FreeCString(ctx, at);
  return true;
}

static bool put_pattern(JSContext *ctx, buffer *b, const char *name, size_t size, JSValueConst v) {
  put_name(ctx, b, REGEX, name, size);
  return put_property(ctx, b, v, "source") && put_property(ctx, b, v, "flags");
}

/* The bytes of a document that nobody has touched, with what JavaScript would have made of each value. */
static bool put_raw(JSContext *ctx, buffer *b, const char *name, size_t size, raw v, bool in_list, int level);

static bool put_fields(JSContext *ctx, buffer *b, raw v, int level) {
  rest r = inside(v);
  field f;
  int is;
  const size_t at = begin_document(ctx, b);
  while ((is = next(&r, &f)) == FOUND) {
    burrow_worked(32);
    if (!put_raw(ctx, b, (const char *)f.name, f.name_size, f.value, v.type == ARRAY, level + 1)) return false;
  }
  end_document(ctx, b, at);
  if (is == BROKEN) unreadable(ctx);
  return is == END;
}

/* One without documents and lists in it is as it was, also if some of its values were looked at. */
static bool is_flat(raw of) {
  rest r = inside(of);
  field f;
  int is;
  while ((is = next(&r, &f)) == FOUND) {
    burrow_worked(16);
    if (f.value.type == DOCUMENT || f.value.type == ARRAY) return false;
  }
  return is == END;
}

static bool too_deep(JSContext *ctx) {
  refuse(ctx, 17279, "Exceeded depth limit of %d when converting js object to BSON. Do you have a cycle?", DEEPEST);
  return false;
}

static bool put_undefined(JSContext *ctx, buffer *b, const char *name, size_t size, bool is_kept) {
  put_name(ctx, b, is_kept ? SYMBOL : NOTHING, name, size);
  if (is_kept) put_bytes(ctx, b, UNDEFINED_BETWEEN, sizeof UNDEFINED_BETWEEN), b->has_kept = true;
  return true;
}

static bool put_raw(JSContext *ctx, buffer *b, const char *name, size_t size, raw v, bool in_list, int level) {
  int type = v.type;
  if (level > DEEPEST) return too_deep(ctx);
  switch (type) {
  case INT32:
    if (in_list) { put_double(ctx, b, name, size, (int32_t)load32(v.at)); return true; }
    break;
  case DOCUMENT: case ARRAY: put_name(ctx, b, type, name, size); return put_fields(ctx, b, v, level);
  case SYMBOL:
    if (is_undefined(v)) return put_undefined(ctx, b, name, size, b->keeps);
    type = STRING;
    break;
  case UNDEFINED: return put_undefined(ctx, b, name, size, b->keeps);
  case CODE_WITH_SCOPE:
    if (!without_scope(v, &v)) { unreadable(ctx); return false; }
    type = CODE;
    break;
  case POINTER: type = OBJECT_ID; v.at += v.size - 12; v.size = 12; break;
  default: break;
  }
  put_name(ctx, b, type, name, size);
  put_bytes(ctx, b, v.at, v.size);
  return true;
}

static bool put(JSContext *ctx, buffer *b, const char *name, size_t size, JSValueConst v, int level);

/* The field with this name comes before all others. */
static void put_first(JSPropertyEnum *names, uint32_t n, JSAtom name) {
  uint32_t i = 0;
  while (i < n && names[i].atom != name) i++;
  if (i == n) return;
  const JSPropertyEnum first = names[i];
  memmove(names + 1, names, i * sizeof *names);
  names[0] = first;
}

/* What has names, as far as somebody can see them. In a list they only say the order. */
static bool put_names(JSContext *ctx, buffer *b, JSValueConst v, int level) {
  JSPropertyEnum *names;
  uint32_t n, places = 0;
  const bool is_list = JS_IsArray(v);
  bool went_well = true;
  script *s = this_script();
  s->is_listing = true;
  if (JS_GetOwnPropertyNames(ctx, &names, &n, v, JS_GPN_STRING_MASK | JS_GPN_ENUM_ONLY)) return false;
  s->is_listing = false;
  if (level < 0) put_first(names, n, s->id), level = 0;
  const document *d = JS_GetOpaque(v, DOCUMENTS);
  const raw original = d && !d->of->over ? d->at : (raw){ (const uint8_t *)"\5\0\0\0", 5, DOCUMENT };
  rest r = inside(original);
  const size_t at = begin_document(ctx, b);
  for (uint32_t i = 0; i < n && went_well; i++) {
    burrow_worked(64);
    JSValue e = JS_GetProperty(ctx, v, names[i].atom);
    if (JS_IsException(e)) { s->is_listing = went_well = false; break; }
    if (is_list) {
      char place[12];
      went_well = put(ctx, b, place, place_name(place, places++), e, level + 1);
    } else {
      field_name name;
      int32_t whole;
      burrow_name(ctx, names[i].atom, &name);
      if (d && is_int(e, &whole) && was_int(original, &r, &name)) put_name(ctx, b, INT32, name.at, name.size), put_number(ctx, b, (uint32_t)whole);
      else if (memchr(name.at, 0, name.size))
        refuse(ctx, 16985, "JavaScript property (name) contains a null char which is not allowed in BSON. "), went_well = false;
      else went_well = put(ctx, b, name.at, name.size, e, level + 1);
      burrow_named(ctx, &name);
    }
    JS_FreeValue(ctx, e);
  }
  JS_FreePropertyEnum(ctx, names, n);
  end_document(ctx, b, at);
  return went_well;
}

static bool part_in(JSContext *ctx, JSValueConst stamp, enum part part, uint32_t *n) {
  const char *const name = part == SECONDS ? "t" : "i";
  JSAtom field = JS_NewAtom(ctx, name);
  JSValue v = JS_GetProperty(ctx, stamp, field);
  bool is = !JS_IsException(v);
  if (is && JS_IsUndefined(v) && JS_HasProperty(ctx, stamp, field) == 0) {
    refuse(ctx, 6900900 + part, "Malformed timestamp in JavaScript: missing %s field, '%s'", part == SECONDS ? "timestamp" : "increment", name);
    is = false;
  }
  is = is && part_of_stamp(ctx, part, v, n);
  JS_FreeValue(ctx, v);
  JS_FreeAtom(ctx, field);
  return is;
}

/* What an object has for fields, whatever else it is. */
static bool put_open(JSContext *ctx, buffer *b, JSValueConst v, int level) {
  const document *d = JS_GetOpaque(v, DOCUMENTS);
  if (d && !d->has_changed) {
    if (!burrow_is_readable(ctx, v)) return false;
    if (is_flat(d->at)) { put_bytes(ctx, b, d->at.at, d->at.size); return true; }
    if (burrow_is_folded(v) && !burrow_has_kept(v)) return put_fields(ctx, b, d->at, level);
  }
  return put_names(ctx, b, v, level);
}

/* None that is a value of BSON, or a function or a list. */
static bool is_plain(JSContext *ctx, JSValueConst v) {
  const JSClassID of = JS_IsObject(v) ? JS_GetClassID(v) : KEYS;
  return of != KEYS && of != STAMPS && of != PLACES && !unboxed(v) && !JS_IsFunction(ctx, v) && !JS_IsArray(v) && !JS_IsDate(v) && !JS_IsRegExp(v);
}

static bool put_code(JSContext *ctx, buffer *b, const char *name, size_t size, JSValueConst v, int level) {
  JSValue code = JS_GetPropertyStr(ctx, v, "code"), scope = JS_IsString(code) ? JS_GetPropertyStr(ctx, v, "scope") : JS_UNDEFINED;
  bool is = !JS_IsException(code) && !JS_IsException(scope);
  if (is && !JS_IsString(code)) refuse(ctx, 2, "code must be a string"), is = false;
  if (is && is_plain(ctx, scope)) {
    put_name(ctx, b, CODE_WITH_SCOPE, name, size);
    const size_t at = begin_document(ctx, b);
    is = put_string(ctx, b, code) && put_open(ctx, b, scope, level + 1);
    say_size(b, at);
  } else if (is) is = put_text(ctx, b, CODE, name, size, code);
  JS_FreeValue(ctx, code), JS_FreeValue(ctx, scope);
  return is;
}

static bool put_pointer(JSContext *ctx, buffer *b, const char *name, size_t size, JSValueConst v) {
  JSValue of = JS_GetPropertyStr(ctx, v, "ns"), id = JS_IsException(of) ? JS_UNDEFINED : JS_GetPropertyStr(ctx, v, "id");
  bool is = !JS_IsException(of) && !JS_IsException(id);
  if (is && !is_id(id)) refuse(ctx, 2, "DBPointer 2nd parameter must be an ObjectId"), is = false;
  if (is && (is = put_text(ctx, b, POINTER, name, size, of))) put_bytes(ctx, b, unboxed(id)->at, 12);
  JS_FreeValue(ctx, of), JS_FreeValue(ctx, id);
  return is;
}

static bool put_object(JSContext *ctx, buffer *b, const char *name, size_t size, JSValueConst v, int level) {
  const boxed *it = unboxed(v);
  if (it) {
    put_name(ctx, b, it->type, name, size);
    put_bytes(ctx, b, it->at, it->size);
    return true;
  }
  if (JS_GetClassID(v) == KEYS) {
    put_name(ctx, b, JS_VALUE_GET_PTR(v) == JS_VALUE_GET_PTR(this_script()->least) ? MIN_KEY : MAX_KEY, name, size);
    return true;
  }
  if (JS_IsFunction(ctx, v) && !JS_IsProxy(v)) return put_text(ctx, b, CODE, name, size, v);
  if (JS_IsDate(v)) {
    const double ms = burrow_time(v);
    put_name(ctx, b, DATE, name, size);
    put_long(ctx, b, isnan(ms) ? 0 : (uint64_t)(int64_t)ms);
    return true;
  }
  if (JS_IsRegExp(v)) return put_pattern(ctx, b, name, size, v);
  if (JS_IsArray(v)) { put_name(ctx, b, ARRAY, name, size); return put_names(ctx, b, v, level); }
  if (JS_GetClassID(v) == STAMPS) {
    uint32_t seconds, increment;
    if (!part_in(ctx, v, SECONDS, &seconds) || !part_in(ctx, v, INCREMENT, &increment)) return false;
    put_name(ctx, b, TIMESTAMP, name, size), put_number(ctx, b, increment), put_number(ctx, b, seconds);
    return true;
  }
  /* what a function gives back itself is a document */
  if (level >= 0 && JS_GetClassID(v) == SOURCES) return put_code(ctx, b, name, size, v, level);
  if (level >= 0 && JS_GetClassID(v) == PLACES) return put_pointer(ctx, b, name, size, v);
  put_name(ctx, b, DOCUMENT, name, size);
  return put_open(ctx, b, v, level);
}

static bool put(JSContext *ctx, buffer *b, const char *name, size_t size, JSValueConst v, int level) {
  if (level > DEEPEST) return too_deep(ctx);
  switch (JS_VALUE_GET_NORM_TAG(v)) {
  case JS_TAG_INT: put_double(ctx, b, name, size, JS_VALUE_GET_INT(v)); return true;
  case JS_TAG_FLOAT64: put_double(ctx, b, name, size, JS_VALUE_GET_FLOAT64(v)); return true;
  case JS_TAG_BOOL: put_name(ctx, b, BOOL, name, size), put_byte(ctx, b, (uint8_t)JS_VALUE_GET_BOOL(v)); return true;
  case JS_TAG_NULL: put_name(ctx, b, NOTHING, name, size); return true;
  case JS_TAG_UNDEFINED: return put_undefined(ctx, b, name, size, b->keeps && level >= 0);
  case JS_TAG_STRING: case JS_TAG_STRING_ROPE: return put_text(ctx, b, STRING, name, size, v);
  case JS_TAG_OBJECT: return put_object(ctx, b, name, size, v, level);
  default:
    if (level < 0) refuse(ctx, 2, "unable to get type");
    else refuse(ctx, 16662, "unable to convert JavaScript property to mongo element %.*s", size < 200 ? (int)size : 200, name);
    return false;
  }
}

/* it counts four bytes less */
bool document_fits(JSContext *ctx, size_t size) {
  enum { LARGEST = 16793600 };
  if (size <= LARGEST + 4) return true;
  refuse(ctx, 17260, "Converting from JavaScript to BSON failed: Object size %zu exceeds limit of %d bytes.", size - 4, LARGEST);
  return false;
}

/* This is only asked of a text that is in nothing else. */
bool text_fits(JSContext *ctx, JSValueConst v, size_t size) {
  enum { LONGEST = 1 << 24, AROUND = 5 };
  if (!JS_IsString(v) || size < LONGEST + AROUND) return true;
  refuse(ctx, 10334, "RCString too large. Requires size=%zu < limit=%d", size - AROUND, LONGEST);
  return false;
}

bool put_value(JSContext *ctx, buffer *b, const char *name, size_t size, JSValueConst v) { return put(ctx, b, name, size, v, 0); }
bool put_whole(JSContext *ctx, buffer *b, JSValueConst v) { return put_open(ctx, b, v, 0); }

bool put_result(JSContext *ctx, buffer *b, JSValueConst v) {
  const document *d = JS_IsObject(v) ? JS_GetOpaque(v, DOCUMENTS) : NULL;
  if (!d || d->has_changed || d->has_been_given) return put(ctx, b, "", 0, v, -1);
  if (!burrow_is_readable(ctx, v)) return false;
  put_name(ctx, b, DOCUMENT, "", 0);
  put_bytes(ctx, b, d->at.at, d->at.size);
  return true;
}
