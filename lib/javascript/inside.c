/* The end of quickjs.c: what documents have to know of objects, see inside.h. Memory is always there, see machine.h, so nobody asks for it. */

#include "inside.h"

const JSClassID burrow_first_class = JS_CLASS_INIT_COUNT;

int *burrow_turns_left(JSContext *ctx) { return &ctx->interrupt_counter; }

/* A stack that is deeper than ever before gets its memory just then, which takes longer than all else that a call does: there is a look for every [STEP] of it,
   as QuickJS thinks that it is at the end of its stack. */
enum { STEP = 1 << 16 };

static bool burrow_is_too_deep(JSRuntime *rt, uintptr_t at) {
  const uintptr_t end = rt->stack_top - rt->stack_size;
  if (at < end) return true;
  rt->stack_limit = at - end > STEP ? at - STEP : end;
  burrow_look();
  return false;
}

bool burrow_name(JSContext *ctx, JSAtom atom, field_name *n) {
  n->copy = NULL;
  if (__JS_AtomIsTaggedInt(atom)) {
    n->size = u32toa(n->number, __JS_AtomToUInt32(atom));
    n->at = n->number;
    return true;
  }
  JSAtomStruct *p = ctx->rt->atom_array[atom];
  if (p->atom_type == JS_ATOM_TYPE_SYMBOL) return false;
  n->size = p->len;
  if (!p->is_wide_char) {
    const uint8_t *at = str8(p);
    uint8_t all = 0;
    for (size_t i = 0; i < n->size; i++) all |= at[i];
    if (all < 0x80) { n->at = (const char *)at; return true; }
  }
  n->at = n->copy = JS_AtomToCStringLen(ctx, &n->size, atom);
  mend((uint8_t *)n->copy, n->size);
  return true;
}

bool burrow_is_folded(JSValueConst obj) { JSObject *p = JS_VALUE_GET_OBJ(obj); return p->class_id == DOCUMENTS && p->is_exotic; }
bool burrow_has_kept(JSValueConst obj) { return JS_VALUE_GET_OBJ(obj)->shape->prop_count > 0; }

bool burrow_is_as_new(JSValueConst obj, JSValueConst prototype, int users) {
  JSObject *p = JS_VALUE_GET_OBJ(obj);
  return burrow_is_folded(obj) && !burrow_has_kept(obj) && p->extensible && !p->first_weak_ref && p->shape->proto == JS_VALUE_GET_OBJ(prototype)
         && JS_REF_COUNT(p) == users;
}

static void add(JSContext *ctx, JSValueConst obj, JSAtom name, JSValue v) {
  add_property(ctx, JS_VALUE_GET_OBJ(obj), name, JS_PROP_C_W_E)->u.value = v;
}

/* Code that stands in a document can do something while it is read, also with this object: read the same field, or change it. */
void burrow_keep(JSContext *ctx, JSValueConst obj, JSAtom name, JSValue v) {
  JSProperty *pr;
  if (burrow_is_folded(obj) && !find_own_property(&pr, JS_VALUE_GET_OBJ(obj), name)) add(ctx, obj, name, v);
  else JS_FreeValue(ctx, v);
}

JSAtom burrow_hidden_name(JSContext *ctx) {
  JSValue symbol = JS_NewSymbolFromAtom(ctx, JS_ATOM_empty_string, JS_ATOM_TYPE_PRIVATE);
  JSAtom name = JS_ValueToAtom(ctx, symbol);
  JS_FreeValue(ctx, symbol);
  return name;
}

void burrow_put_field(JSContext *ctx, JSValueConst obj, JSAtom name, JSValue v) {
  JSProperty *pr;
  if (find_own_property(&pr, JS_VALUE_GET_OBJ(obj), name)) JS_FreeValue(ctx, v); /* the first one of a name counts */
  else add(ctx, obj, name, v);
  JS_FreeAtom(ctx, name);
}

JSValue burrow_kept(JSContext *ctx, JSValueConst obj, JSAtom name) {
  JSProperty *pr;
  return find_own_property(&pr, JS_VALUE_GET_OBJ(obj), name) ? js_dup(pr->u.value) : JS_UNINITIALIZED;
}

static void exchange(JSObject *a, JSObject *b) {
  JSShape *shape = a->shape;
  JSProperty *fields = a->prop;
  a->shape = b->shape, a->prop = b->prop;
  b->shape = shape, b->prop = fields;
}

/* What was kept goes to another object for so long, so that it can come back in its place. If a field cannot be read, nothing has happened. */
int burrow_unfold(JSContext *ctx, JSValueConst obj) {
  if (!burrow_is_readable(ctx, obj)) return -1;
  JSObject *p = JS_VALUE_GET_OBJ(obj), *prototype = p->shape->proto;
  JSValue kept = JS_NewObjectProto(ctx, prototype ? JS_MKPTR(JS_TAG_OBJECT, prototype) : JS_NULL);
  exchange(p, JS_VALUE_GET_OBJ(kept));
  p->is_exotic = 0;
  const int is = burrow_all_of(ctx, obj, kept);
  if (is < 0) exchange(p, JS_VALUE_GET_OBJ(kept)), p->is_exotic = 1;
  JS_FreeValue(ctx, kept);
  return is;
}

int burrow_to_change(JSContext *ctx, JSValueConst obj) {
  if (!burrow_may_change(ctx, obj)) return -1;
  return burrow_is_folded(obj) ? burrow_unfold(ctx, obj) : 0;
}

JSValue burrow_list(JSContext *ctx, uint32_t size, JSValue **elements) {
  JSValue list = JS_NewArray(ctx);
  JSObject *p = JS_VALUE_GET_OBJ(list);
  if (size == 0) return list;
  expand_fast_array(ctx, p, size);
  *elements = p->u.array.u.values;
  for (uint32_t i = 0; i < size; i++) (*elements)[i] = JS_UNDEFINED;
  p->u.array.count = size;
  p->prop[0].u.value = js_int32(size);
  return list;
}

double burrow_time(JSValueConst date) { double ms = NAN; JSValue v = JS_VALUE_GET_OBJ(date)->u.object_data; JS_ToFloat64(NULL, &ms, v); return ms; }

int burrow_zone(char *to, size_t size, JSValueConst date) {
  const time_t at = (time_t)floor(burrow_time(date) / 1000);
  struct tm local;
  return localtime_r(&at, &local) ? (int)strftime(to, size, " (%Z)", &local) : 0;
}

int burrow_local_date(char *to, size_t size, bool has_day, bool has_time, const double *fields) {
  const int year = (int)fields[0], month = (int)fields[1], day = (int)fields[2], h = (int)fields[3], m = (int)fields[4], s = (int)fields[5];
  if (!has_time) return snprintf(to, size, "%02d/%02d/%d", month + 1, day, year);
  const int first = has_day ? snprintf(to, size, "%.3s %.3s %2d ", day_names + 3 * (int)fields[7], month_names + 3 * month, day) : 0;
  const int n = first + snprintf(to + first, size - (size_t)first, "%02d:%02d:%02d", h, m, s);
  return has_day ? n + snprintf(to + n, size - (size_t)n, " %d", year) : n;
}

/* like [obj.name = v] for an object that nobody else changes, but for nothing if it is that already */
void burrow_set(JSContext *ctx, JSValueConst obj, JSAtom name, JSValueConst v) {
  JSProperty *pr;
  JSShapeProperty *prs = find_own_property(&pr, JS_VALUE_GET_OBJ(obj), name);
  if (prs && (prs->flags & JS_PROP_TMASK) == JS_PROP_NORMAL && JS_VALUE_GET_TAG(pr->u.value) == JS_TAG_OBJECT
      && JS_VALUE_GET_OBJ(pr->u.value) == JS_VALUE_GET_OBJ(v)) return;
  JS_DefinePropertyValue(ctx, obj, name, js_dup(v), JS_PROP_C_W_E);
}
