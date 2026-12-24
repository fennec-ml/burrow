/* From BSON to JavaScript. A document is an object that looks for a field in its bytes when somebody asks for it, so a large one costs no more than what is
   read of it. */

#include "script.h"

#include <math.h>

/* what is worth to be kept: objects, for each is only one, and long texts */
enum { LONG_TEXT = 100 };

/* ---- where they are read from --------------------------------------------------------------- */

source *new_source(JSContext *ctx, const uint8_t *bytes, size_t size) {
  source *s = js_malloc(ctx, sizeof *s + size);
  *s = (source){ .users = 1 };
  if (size) memcpy(s + 1, bytes, size);
  return s;
}

void leave_source(JSContext *ctx, source *s) { if (--s->users == 0) js_free(ctx, s); }

/* ---- other kinds ------------------------------------------------------------------------------ */

JSValue box(JSContext *ctx, enum kind kind, int type, const void *at, size_t size) {
  JSValue v = JS_NewObjectProtoClass(ctx, this_script()->prototypes[kind], VALUES);
  boxed *b = js_malloc(ctx, sizeof *b + size);
  b->type = (uint8_t)type;
  b->size = (uint32_t)size;
  memcpy(b->at, at, size);
  JS_SetOpaque(v, b);
  return v;
}

const boxed *unboxed(JSValueConst v) { return JS_GetOpaque(v, VALUES); }
static void free_box(JSRuntime *rt, JSValueConst v) { js_free_rt(rt, JS_GetOpaque(v, VALUES)); }

static JSValue call_key(JSContext *ctx, JSValueConst f, JSValueConst this, int argc, JSValueConst *argv, int flags) { return JS_DupValue(ctx, f); }

static JSValue code(JSContext *ctx, raw v) {
  bool has_place;
  return function_of(ctx, text(v), text_size(v), &has_place);
}

static JSValue pattern(JSContext *ctx, raw v) {
  bytes options = zero(v.at, v.at + v.size) + 1;
  JSValue of[2] = { JS_NewStringLen(ctx, (const char *)v.at, (size_t)(options - v.at - 1)), JS_NewString(ctx, (const char *)options) };
  JSValue p = JS_CallConstructor(ctx, this_script()->pattern, 2, of);
  JS_FreeValue(ctx, of[0]);
  JS_FreeValue(ctx, of[1]);
  return p;
}

static JSValue stamp(JSContext *ctx, raw v) {
  JSValue s = JS_NewObjectProto(ctx, this_script()->prototypes[STAMP]);
  JS_DefinePropertyValueStr(ctx, s, "t", JS_NewUint32(ctx, load32(v.at + 4)), JS_PROP_C_W_E);
  JS_DefinePropertyValueStr(ctx, s, "i", JS_NewUint32(ctx, load32(v.at)), JS_PROP_C_W_E);
  return s;
}

/* ---- documents and lists ---------------------------------------------------------------------- */

JSValue broken(JSContext *ctx) { return refuse(ctx, 22, "not a valid document"); }

static JSValue list(JSContext *ctx, raw v, source *s, int level) {
  rest r = inside(v);
  field f;
  uint32_t size = 0;
  int is;
  if (level > LEVELS) return broken(ctx);
  while ((is = next(&r, &f)) == FOUND) size++, burrow_worked(16);
  if (is == BROKEN) return broken(ctx);
  JSValue *at, l = burrow_list(ctx, size, &at);
  r = inside(v);
  for (uint32_t i = 0; i < size && next(&r, &f) == FOUND; i++) {
    burrow_worked(64);
    JSValue e = of_raw(ctx, f.value, s, level + 1);
    if (JS_IsException(e)) { JS_FreeValue(ctx, l); return e; }
    at[i] = e;
  }
  return l;
}

/* one that names a document of a collection */
static bool is_reference(raw v) {
  rest r = inside(v);
  field a, b;
  return r.end - r.at > 10 && r.at[0] == STRING && memcmp(r.at + 1, "$ref", 5) == 0 && next(&r, &a) == FOUND && next(&r, &b) == FOUND
    && b.name_size == 3 && memcmp(b.name, "$id", 3) == 0;
}

JSValue new_document(JSContext *ctx, source *s, raw at, enum kind kind) {
  JSValue v = JS_NewObjectProtoClass(ctx, this_script()->prototypes[kind], DOCUMENTS);
  document *d = js_malloc(ctx, sizeof *d);
  *d = (document){ .of = s, .at = at };
  s->users++;
  JS_SetOpaque(v, d);
  return v;
}

JSValue of_raw(JSContext *ctx, raw v, source *s, int level) {
  switch (v.type) {
  case DOUBLE: return JS_NewNumber(ctx, load_double(v.at));
  case INT32: return JS_NewInt32(ctx, (int32_t)load32(v.at));
  case SYMBOL: if (is_undefined(v)) return JS_UNDEFINED; /* fall through */
  case STRING: return JS_NewStringLen(ctx, (const char *)text(v), text_size(v));
  case BOOL: return JS_NewBool(ctx, *v.at);
  case NOTHING: return JS_NULL;
  case UNDEFINED: return JS_UNDEFINED;
  case DOCUMENT: return new_document(ctx, s, v, is_reference(v) ? REFERENCE : ORDINARY);
  case ARRAY: return list(ctx, v, s, level);
  case DATE: return JS_NewDate(ctx, (double)(int64_t)load64(v.at));
  case INT64: return box(ctx, LONG, INT64, v.at, 8);
  case DECIMAL: return box(ctx, DECIMAL128, DECIMAL, v.at, 16);
  case OBJECT_ID: return box(ctx, OBJECT, OBJECT_ID, v.at, 12);
  case BINARY: return box(ctx, BYTES, BINARY, v.at, v.size);
  case POINTER: return box(ctx, OBJECT, OBJECT_ID, v.at + v.size - 12, 12);
  case REGEX: return pattern(ctx, v);
  case TIMESTAMP: return stamp(ctx, v);
  case CODE: return code(ctx, v);
  case CODE_WITH_SCOPE: return without_scope(v, &v) ? code(ctx, v) : broken(ctx);
  case MIN_KEY: return JS_NewObjectProtoClass(ctx, this_script()->prototypes[SMALLEST], KEYS);
  case MAX_KEY: return JS_NewObjectProtoClass(ctx, this_script()->prototypes[GREATEST], KEYS);
  default: return broken(ctx);
  }
}

/* the first field with this name */
static int field_named(raw of, const char *name, size_t size, raw *v) {
  rest r = inside(of);
  for (uint32_t passed = 1; r.at < r.end; passed++) {
    if ((passed & 0xfff) == 0) burrow_look();
    const int type = *r.at++;
    const bytes end = (size_t)(r.end - r.at) > size && r.at[size] == 0 && memcmp(r.at, name, size) == 0 ? r.at + size : NULL, e = end ? end : zero(r.at, r.end);
    if (e >= r.end) return BROKEN;
    if (end) return found_at(v, type, e + 1, r.end);
    uint32_t n;
    if (!measure(type, e + 1, r.end, &n)) return BROKEN;
    r.at = e + 1 + n;
  }
  return r.at == r.end ? END : BROKEN;
}

bool burrow_is_readable(JSContext *ctx, JSValueConst obj) {
  const document *d = JS_GetOpaque(obj, DOCUMENTS);
  if (d->of->over) refuse(ctx, 2, "Attempt to access an invalidated BSON Object in JS scope");
  return !d->of->over;
}

bool burrow_may_change(JSContext *ctx, JSValueConst obj) {
  document *d = JS_GetOpaque(obj, DOCUMENTS);
  if (!burrow_is_readable(ctx, obj)) return false;
  if (d->of->is_fixed) refuse(ctx, 2, "Read only object");
  return d->has_changed = !d->of->is_fixed;
}

static int get_field(JSContext *ctx, JSPropertyDescriptor *desc, JSValueConst obj, JSAtom name) {
  field_name n;
  if (!burrow_name(ctx, name, &n)) return 0;
  if (!burrow_is_readable(ctx, obj)) { burrow_named(ctx, &n); return -1; }
  document *d = JS_GetOpaque(obj, DOCUMENTS);
  raw v;
  const int is = memchr(n.at, 0, n.size) ? END : field_named(d->at, n.at, n.size, &v);
  burrow_named(ctx, &n);
  burrow_worked(d->at.size >> 3);
  if (is == BROKEN) { broken(ctx); return -1; }
  if (is != FOUND) return 0;
  /* Also if nobody wants the value, for what is wrong with it is said then as well. */
  JSValue value = of_raw(ctx, v, d->of, 0);
  if (JS_IsException(value)) return -1;
  if (v.type == DOCUMENT || v.type == ARRAY) d->has_been_given = true;
  if (JS_IsObject(value) || (v.type == STRING && v.size > LONG_TEXT)) burrow_keep(ctx, obj, name, JS_DupValue(ctx, value));
  if (desc) *desc = (JSPropertyDescriptor){ .flags = JS_PROP_C_W_E, .value = value, .getter = JS_UNDEFINED, .setter = JS_UNDEFINED };
  else JS_FreeValue(ctx, value);
  return 1;
}

/* The bytes stay with it: when it comes back they say what was an int. */
int burrow_all_of(JSContext *ctx, JSValueConst obj, JSValueConst kept) {
  document *d = JS_GetOpaque(obj, DOCUMENTS);
  rest r = inside(d->at);
  field f;
  int is;
  while ((is = next(&r, &f)) == FOUND) {
    burrow_worked(64);
    if (f.value.type == DOCUMENT || f.value.type == ARRAY) d->has_been_given = true;
    JSAtom name = JS_NewAtomLen(ctx, (const char *)f.name, f.name_size);
    JSValue v = burrow_kept(ctx, kept, name);
    if (JS_IsUninitialized(v)) v = of_raw(ctx, f.value, d->of, 0);
    if (JS_IsException(v)) { JS_FreeAtom(ctx, name); return -1; }
    burrow_put_field(ctx, obj, name, v);
  }
  if (is == END) return 0;
  broken(ctx);
  return -1;
}

static void free_document(JSRuntime *rt, JSValueConst v) {
  document *d = JS_GetOpaque(v, DOCUMENTS);
  if (!d) return;
  if (--d->of->users == 0) js_free_rt(rt, d->of);
  js_free_rt(rt, d);
}

void define_documents(JSContext *ctx) {
  static JSClassExoticMethods asked = { .get_own_property = get_field };
  static const JSClassDef documents = { "BSON", .finalizer = free_document, .exotic = &asked }, values = { "BSONValue", .finalizer = free_box },
    keys = { "BSONKey", .call = call_key };
  JSRuntime *rt = JS_GetRuntime(ctx);
  JS_NewClass(rt, DOCUMENTS, &documents);
  JS_NewClass(rt, VALUES, &values);
  JS_NewClass(rt, KEYS, &keys);
}
