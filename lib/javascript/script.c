/* The functions of a query, and how OCaml calls them. Between the two go only bytes: a machine can stop in the middle, and OCaml's values move. */

#define CAML_NAME_SPACE
#include "script.h"

#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* ---- the text of a function ------------------------------------------------------------------------ */

static bool is_space(uint8_t c) { return c == ' ' || (c >= 9 && c <= 13); }
static bool is_letter(uint8_t c) { return c == '_' || c == '$' || c >= 0x80 || (c >= '0' && c <= '9') || ((c | 32) >= 'a' && (c | 32) <= 'z'); }

/* [a] and [b] around it, or what is wrong with it */
static JSValue read_text(JSContext *ctx, const char *a, const uint8_t *text, size_t size, const char *insert, size_t at, const char *b, int flags) {
  const size_t n = strlen(a), k = strlen(insert), m = strlen(b);
  char *all = js_malloc(ctx, n + size + k + m + 1);
  memcpy(all, a, n);
  memcpy(all + n, text, at);
  memcpy(all + n + at, insert, k);
  memcpy(all + n + at + k, text + at, size - at);
  memcpy(all + n + k + size, b, m + 1);
  machine *it = this_machine();
  it->statement = it->expression = NULL;
  JSValue f = JS_Eval(ctx, all, n + k + size + m, "", JS_EVAL_TYPE_GLOBAL | flags);
  /* where the last statement begins, if it is only an expression */
  it->expression = it->statement && it->statement == it->expression ? (const char *)text + (it->statement - all - n) : NULL;
  js_free(ctx, all);
  return f;
}

static bool begins_with(const uint8_t *text, size_t size, const char *word) {
  const size_t n = strlen(word);
  return size > n && memcmp(text, word, n) == 0 && !is_letter(text[n]);
}

/* It is a function if it begins with that word and nothing comes behind it. Else it is what is in one, and the last statement is what that gives if it is an
   expression: what is wrong there has no place. */
JSValue function_of(JSContext *ctx, const uint8_t *text, size_t size, bool *has_place) {
  JSValue mistake = JS_UNDEFINED;
  *has_place = false;
  size_t from = 0;
  while (from < size && is_space(text[from])) from++;
  while (size > from && (is_space(text[size - 1]) || text[size - 1] == ';')) size--;
  if (size == from) return JS_ThrowTypeError(ctx, "can't access property \"type\", parseTree.body[lastStatement] is undefined");
  if (begins_with(text + from, size - from, "function") || begins_with(text + from, size - from, "async function")) {
    JSValue f = read_text(ctx, "(", text + from, size - from, "", 0, ")", 0);
    if (!JS_IsException(f)) return f;
    mistake = JS_GetException(ctx);
  }
  JSValue first = read_text(ctx, "(function() { ", text, size, "", 0, " })", JS_EVAL_FLAG_COMPILE_ONLY);
  const char *expression = this_machine()->expression;
  if (JS_IsException(first) && !JS_IsUndefined(mistake)) {
    JS_FreeValue(ctx, JS_GetException(ctx));
    *has_place = true;
    return JS_Throw(ctx, mistake);
  }
  JS_FreeValue(ctx, mistake);
  if (JS_IsException(first)) return first;
  JS_FreeValue(ctx, first);
  return read_text(ctx, "(function() { ", text, size, expression ? "return " : "", expression ? (size_t)(expression - (const char *)text) : 0, " })", 0);
}

/* ---- mistakes ---------------------------------------------------------------------------------------------- */

/* The places of a stack as MongoDB writes them: "f@:1:59" for "    at f (:1:59)". What is not from a function of somebody has none. */
static void put_places(JSContext *ctx, buffer *b, const char *at) {
  while (*at) {
    const char *end = strchr(at, '\n');
    if (!end) end = at + strlen(at);
    if (end - at > 7 && memcmp(at, "    at ", 7) == 0) {
      const char *name = at + 7, *open = end;
      while (open > name && *open != '(') open--;
      const bool has_name = open > name;
      const char *place = has_name ? open + 1 : name;
      if (*place == ':') {
        if (has_name && !(open - name == 12 && memcmp(name, "<anonymous> ", 12) == 0)) put_bytes(ctx, b, name, (size_t)(open - 1 - name));
        put_bytes(ctx, b, "@", 1), put_bytes(ctx, b, place, (size_t)(end - has_name - place)), put_bytes(ctx, b, "\n", 1);
      }
    }
    at = *end ? end + 1 : end;
  }
}

/* What throws something else when it is to be a text is told as that. */
static bool put_string(JSContext *ctx, buffer *b, JSValueConst v) {
  size_t size;
  const char *s = JS_ToCStringLen(ctx, &size, v);
  if (s) { put_bytes(ctx, b, s, size), JS_FreeCString(ctx, s); return true; }
  JSValue other = JS_GetException(ctx);
  s = JS_ToCStringLen(ctx, &size, other);
  b->size = 0;
  if (s) put_bytes(ctx, b, s, size), JS_FreeCString(ctx, s);
  else JS_FreeValue(ctx, JS_GetException(ctx));
  JS_FreeValue(ctx, other);
  return false;
}

static JSValue property(JSContext *ctx, JSValueConst of, const char *name) {
  JSValue v = JS_GetPropertyStr(ctx, of, name);
  if (JS_IsException(v)) { JS_FreeValue(ctx, JS_GetException(ctx)); return JS_UNDEFINED; }
  return v;
}

/* What was thrown, as the answer: by a function, or by what it gave back while that was read. */
static void say_mistake(JSContext *ctx, script *s, bool on_the_way_back, bool has_place) {
  JSValue e = JS_GetException(ctx);
  const int usual = on_the_way_back && !s->is_listing ? 1 : 139;
  s->out.size = 0;
  if (!JS_IsObject(e)) {
    s->code_of_mistake = on_the_way_back ? usual : 8;
    if (!on_the_way_back) put_bytes(ctx, &s->out, "uncaught exception: ", 20);
    if (!put_string(ctx, &s->out, e)) s->code_of_mistake = 139;
  } else if (on_the_way_back && !JS_IsError(e)) {
    s->code_of_mistake = usual;
    const char *const text = s->is_listing ? "Failure to enumerate object" : "Failed to get value on a JSObject";
    put_bytes(ctx, &s->out, text, strlen(text));
  } else {
    JSValue stack = property(ctx, e, "stack"), code = burrow_kept(ctx, e, s->number);
    int32_t n = 0;
    if (JS_IsNumber(code)) JS_ToInt32(ctx, &n, code);
    s->code_of_mistake = n > 0 ? n : usual;
    if (!JS_IsError(e)) put_bytes(ctx, &s->out, "uncaught exception: ", 20);
    if (!put_string(ctx, &s->out, e)) s->code_of_mistake = 1, has_place = false;
    else if (!JS_IsError(e)) put_bytes(ctx, &s->out, " :\nundefined", 12), has_place = false;
    else if (n > 0 && s->out.size > 7 && memcmp(s->out.at, "Error: ", 7) == 0) memmove(s->out.at, s->out.at + 7, s->out.size -= 7);
    if (has_place && JS_IsString(stack)) {
      const char *at = JS_ToCString(ctx, stack);
      const size_t before = s->out.size;
      put_bytes(ctx, &s->out, " :\n", 3);
      if (at) put_places(ctx, &s->out, at), JS_FreeCString(ctx, at);
      if (s->out.size == before + 3) s->out.size = before;
    }
    JS_FreeValue(ctx, stack);
  }
  mend(s->out.at, s->out.size);
  JS_FreeValue(ctx, e);
}

/* ---- the machine of a query -------------------------------------------------------------------------------------- */

static const char helpers[] =
#include "helpers.h"
;

/* They are read once in a process, for what comes of that is the same in every machine. Who finds nothing here makes it, which can end in the middle,
   and who is not the first one with it keeps nothing. */
typedef struct { size_t size; uint8_t bytes[]; } compiled;
static _Atomic(compiled *) helpers_read;

static void run_helpers(JSContext *ctx) {
  const compiled *all = atomic_load(&helpers_read);
  JSValue f = all ? JS_ReadObject(ctx, all->bytes, all->size, JS_READ_OBJ_BYTECODE)
    : JS_Eval(ctx, helpers, sizeof helpers - 1, "helpers", JS_EVAL_TYPE_GLOBAL | JS_EVAL_FLAG_COMPILE_ONLY);
  if (!all && !JS_IsException(f)) {
    size_t size;
    uint8_t *bytes = JS_WriteObject(ctx, &size, f, JS_WRITE_OBJ_BYTECODE | JS_WRITE_OBJ_STRIP_SOURCE);
    compiled *made = malloc(sizeof *made + size), *none = NULL;
    if (made) {
      made->size = size;
      memcpy(made->bytes, bytes, size);
      if (!atomic_compare_exchange_strong(&helpers_read, &none, made)) free(made);
    }
    js_free(ctx, bytes);
  }
  if (!JS_IsException(f)) f = JS_EvalFunction(ctx, f);
  if (JS_IsException(f)) burrow_broken();
  JS_FreeValue(ctx, f);
}

static void begin(machine *m) {
  JSRuntime *rt = m->runtime = JS_NewRuntime2(&burrow_memory, m);
  JSContext *ctx = m->context = JS_NewContextRaw(rt);
  m->left = burrow_turns_left(ctx);
  JS_UpdateStackTop(rt);
  JS_SetMaxStackSize(rt, STACK_SIZE - (1 << 20));
  JS_AddIntrinsicBaseObjects(ctx), JS_AddIntrinsicDate(ctx), JS_AddIntrinsicEval(ctx), JS_AddIntrinsicRegExp(ctx), JS_AddIntrinsicJSON(ctx);
  JS_AddIntrinsicProxy(ctx), JS_AddIntrinsicMapSet(ctx), JS_AddIntrinsicTypedArrays(ctx), JS_AddIntrinsicPromise(ctx), JS_AddIntrinsicBigInt(ctx);
  /* without WeakRef and FinalizationRegistry: nobody needs them for a query, and to give many of them back takes long */
  script *s = m->more = js_mallocz(ctx, sizeof *s);
  s->obj = JS_NewAtom(ctx, "obj");
  s->id = JS_NewAtom(ctx, "_id");
  s->emit_name = JS_NewAtom(ctx, "emit");
  s->number = burrow_hidden_name(ctx);
  s->root[0] = s->root[1] = JS_UNDEFINED;
  JSValue all = JS_GetGlobalObject(ctx);
  s->pattern = JS_GetPropertyStr(ctx, all, "RegExp");
  JS_FreeValue(ctx, all);
  define_documents(ctx);
  define_natives(ctx);
  run_helpers(ctx);
}

/* Whatever a function has promised to do later is done before the next one. */
static void run_jobs(JSContext *ctx) {
  JSContext *other;
  while (JS_IsJobPending(JS_GetRuntime(ctx))) if (JS_ExecutePendingJob(JS_GetRuntime(ctx), &other) < 0) JS_FreeValue(ctx, JS_GetException(ctx));
}

/* ---- what it is told ------------------------------------------------------------------------------------------------ */

static void add_function(machine *m) {
  JSContext *ctx = m->context;
  script *s = m->more;
  s->code_of_mistake = 0;
  uint8_t *text = js_malloc(ctx, s->text_size + 1);
  memcpy(text, s->text, s->text_size);
  bool has_place;
  /* its text is over with the first zero, as with a mongod */
  JSValue f = function_of(ctx, text, strnlen((const char *)text, s->text_size), &has_place);
  js_free(ctx, text);
  if (JS_IsException(f)) { say_mistake(ctx, s, false, has_place); return; }
  if (s->size == s->room) s->functions = js_realloc(ctx, s->functions, (s->room = 2 * s->room + 4) * sizeof *s->functions);
  s->functions[s->size++] = f;
}

/* The question is a document whose fields are to be known everywhere by their names. */
static void add_globals(machine *m) {
  JSContext *ctx = m->context;
  script *s = m->more;
  source *of = new_source(ctx, s->text, s->text_size);
  rest r = inside((raw){ (const uint8_t *)(of + 1), (uint32_t)s->text_size, DOCUMENT });
  JSValue all = JS_GetGlobalObject(ctx);
  field f;
  s->code_of_mistake = 0;
  while (!s->code_of_mistake && next(&r, &f) == FOUND) {
    JSValue v = of_raw(ctx, f.value, of, 0);
    if (JS_IsException(v)) { say_mistake(ctx, s, false, false); break; }
    JSAtom name = JS_NewAtomLen(ctx, (const char *)f.name, f.name_size);
    JS_DefinePropertyValue(ctx, all, name, v, JS_PROP_C_W_E);
    JS_FreeAtom(ctx, name);
  }
  JS_FreeValue(ctx, all);
  leave_source(ctx, of);
}

/* The document of a condition as an object, which is the last one again if nobody knows that but this and [known] others, and nothing was kept in it. */
static void put_root(JSContext *ctx, JSValue *root, raw at, bool is_fixed) {
  if (JS_IsObject(*root)) {
    document *d = JS_GetOpaque(*root, DOCUMENTS);
    d->of->over = d->has_changed = d->has_been_given = false;
    d->at = at;
    return;
  }
  source *of = new_source(ctx, NULL, 0);
  of->is_fixed = is_fixed;
  *root = new_document(ctx, of, at, ORDINARY);
  leave_source(ctx, of);
}

static void leave_root(JSContext *ctx, JSValue *root, int known) {
  document *d = JS_GetOpaque(*root, DOCUMENTS);
  d->of->over = true;
  if (d->of->users == 1 && burrow_is_as_new(*root, this_script()->prototypes[ORDINARY], 1 + known)) return;
  JS_FreeValue(ctx, *root);
  *root = JS_UNDEFINED;
}

/* A document is [this], and once more [obj], which cannot be changed. The answer is whether that is what somebody looks for. */
static void ask_condition(machine *m) {
  JSContext *ctx = m->context;
  script *s = m->more;
  uint8_t *copy = NULL;
  if (s->is_moving) {
    copy = js_malloc(ctx, s->text_size);
    memcpy(copy, s->text, s->text_size);
  }
  const raw at = { copy ? copy : s->text, (uint32_t)s->text_size, DOCUMENT };
  s->code_of_mistake = 0;
  s->holds = false;
  put_root(ctx, &s->root[0], at, false);
  put_root(ctx, &s->root[1], at, true);
  JSValue all = JS_GetGlobalObject(ctx);
  burrow_set(ctx, all, s->obj, s->root[1]);
  JS_FreeValue(ctx, all);
  JSValue v = JS_Call(ctx, s->functions[s->function], s->root[0], 0, NULL);
  if (JS_IsException(v)) say_mistake(ctx, s, false, true);
  else s->holds = JS_ToBool(ctx, v), JS_FreeValue(ctx, v);
  run_jobs(ctx);
  leave_root(ctx, &s->root[0], 0);
  leave_root(ctx, &s->root[1], 1);
  js_free(ctx, copy);
}

/* all that is in a list, to be given back with [leave_elements] */
static JSValue *elements_of(JSContext *ctx, JSValueConst list, int64_t *n) {
  *n = 0;
  JS_GetLength(ctx, list, n);
  JSValue *all = js_malloc(ctx, (size_t)(*n + 1) * sizeof *all);
  for (int64_t i = 0; i < *n; i++) all[i] = JS_GetPropertyInt64(ctx, list, i);
  return all;
}

static void leave_elements(JSContext *ctx, JSValue *all, int64_t n) {
  for (int64_t i = 0; i < n; i++) JS_FreeValue(ctx, all[i]);
  js_free(ctx, all);
}

/* The first one is what comes before the arguments of the first call, and the others are these. */
static JSValue fold(JSContext *ctx, JSValueConst f, JSValueConst this, JSValue *all, int64_t n) {
  JSValue state = JS_DupValue(ctx, all[0]);
  for (int64_t i = 1; i < n && !JS_IsException(state); i++) {
    int64_t m;
    JSValue *args = elements_of(ctx, all[i], &m), *each = js_malloc(ctx, (size_t)(m + 1) * sizeof *each);
    each[0] = state;
    memcpy(each + 1, args, (size_t)m * sizeof *args);
    JSValue next = JS_Call(ctx, f, this, (int)m + 1, each);
    JS_FreeValue(ctx, state);
    js_free(ctx, each);
    leave_elements(ctx, args, m);
    state = next;
  }
  return state;
}

static void run_function(machine *m) {
  JSContext *ctx = m->context;
  script *s = m->more;
  source *of = new_source(ctx, s->text, s->text_size);
  const raw all = { (const uint8_t *)(of + 1), (uint32_t)s->text_size, ARRAY };
  JSValue list = of_raw(ctx, all, of, 0), this = JS_NewObjectProto(ctx, s->prototypes[ORDINARY]), v = JS_EXCEPTION;
  s->code_of_mistake = 0;
  s->out.size = 0;
  bool on_the_way_back = false;
  if (!JS_IsException(list)) {
    int64_t n;
    JSValue *all = elements_of(ctx, list, &n), f = s->functions[s->function];
    v = s->is_fold ? fold(ctx, f, this, all, n) : JS_Call(ctx, f, this, (int)n, all);
    leave_elements(ctx, all, n);
  }
  if (!JS_IsException(v)) {
    const size_t at = begin_document(ctx, &s->out), before = s->out.size + 2;
    on_the_way_back = !put_result(ctx, &s->out, v) || !text_fits(ctx, v, s->out.size - before) || (JS_IsObject(v) && !document_fits(ctx, s->out.size - before));
    end_document(ctx, &s->out, at);
  }
  if (JS_IsException(v) || on_the_way_back) say_mistake(ctx, s, on_the_way_back, !on_the_way_back);
  JS_FreeValue(ctx, v), JS_FreeValue(ctx, list), JS_FreeValue(ctx, this);
  leave_source(ctx, of);
  run_jobs(ctx);
}

/* ---- what a function emits for a mapReduce ------------------------------------------------------------------------------- */

enum { MOST_EMITTED = 100 << 20 };

/* in [one], where nothing is yet */
static JSValue emit_in(JSContext *ctx, buffer *one, JSValueConst key, JSValueConst v) {
  buffer *all = &this_script()->emitted;
  put_bytes(ctx, one, "\3", 2);
  const size_t at = begin_document(ctx, one);
  one->keeps = false;
  if (!put_value(ctx, one, "k", 1, key)) return JS_EXCEPTION;
  const size_t behind_key = one->size;
  one->keeps = true;
  if (!put_value(ctx, one, "v", 1, v)) return JS_EXCEPTION;
  const size_t behind_value = one->size;
  end_document(ctx, one, at);
  /* before each of them are its type, its name and a zero */
  if (!document_fits(ctx, one->size - at) || !text_fits(ctx, key, behind_key - at - 7) || !text_fits(ctx, v, behind_value - behind_key - 3))
    return JS_EXCEPTION;
  if (all->size + one->size > MOST_EMITTED) return refuse(ctx, 31292, "Size of emitted values exceeds the set size limit of %d bytes", MOST_EMITTED);
  /* it does not count as memory of the functions */
  if (all->room - all->size < one->size) this_machine()->most += 2 * (all->size + one->size) - all->room;
  put_bytes(ctx, all, one->at, one->size);
  return JS_UNDEFINED;
}

/* A field that is asked for its value can emit something itself. */
static JSValue emit(JSContext *ctx, JSValueConst this, int argc, JSValueConst *argv) {
  script *s = this_script();
  if (!s->is_emitting) return refuse(ctx, 9712400, "Misplaced call to 'emit'");
  if (argc != 2) return refuse(ctx, 31220, "emit takes 2 args");
  if (s->is_putting) {
    buffer one = { 0 };
    const JSValue v = emit_in(ctx, &one, argv[0], argv[1]);
    s->out.has_kept |= one.has_kept;
    js_free(ctx, one.at);
    return v;
  }
  s->out.size = 0;
  s->is_putting = true;
  const JSValue v = emit_in(ctx, &s->out, argv[0], argv[1]);
  s->is_putting = false;
  return v;
}

/* The question is a document again, and what is emitted is one that has nothing but documents in it: the key and the value of each. */
static void run_map(machine *m) {
  JSContext *ctx = m->context;
  script *s = m->more;
  source *of = new_source(ctx, s->text, s->text_size);
  JSValue this = new_document(ctx, of, (raw){ (const uint8_t *)(of + 1), (uint32_t)s->text_size, DOCUMENT }, ORDINARY), all = JS_GetGlobalObject(ctx);
  if (!s->emitted.at) s->emit = JS_NewCFunction(ctx, emit, "emit", 2);
  burrow_set(ctx, all, s->emit_name, s->emit);
  s->code_of_mistake = 0;
  s->emitted.size = 0;
  begin_document(ctx, &s->emitted);
  s->is_emitting = true;
  JSValue v = JS_Call(ctx, s->functions[s->function], this, 0, NULL);
  s->is_emitting = false;
  if (JS_IsException(v)) say_mistake(ctx, s, false, true);
  JS_FreeValue(ctx, v), JS_FreeValue(ctx, all), JS_FreeValue(ctx, this);
  leave_source(ctx, of);
  end_document(ctx, &s->emitted, 0);
  run_jobs(ctx);
}

/* ---- for OCaml ---------------------------------------------------------------------------------------------------------- */

#define Machine_val(v) (*(machine **)Data_custom_val(v))

static void finalize(value v) { burrow_end(Machine_val(v)); }
static struct custom_operations operations = { "burrow.javascript", finalize, custom_compare_default, custom_hash_default, custom_serialize_default,
  custom_deserialize_default, custom_compare_ext_default, custom_fixed_length_default };

/* It counts as so much memory of OCaml's, so that one that nobody ended does not lie there for long. */
enum { USUAL_SIZE = 1 << 19 };

value burrow_javascript_begin(value most) {
  value v = caml_alloc_custom_mem(&operations, sizeof(machine *), USUAL_SIZE);
  Machine_val(v) = burrow_machine((size_t)Long_val(most));
  if (!Machine_val(v)) caml_raise_out_of_memory();
  burrow_work(Machine_val(v), begin);
  return v;
}

value burrow_javascript_end(value v) {
  burrow_end(Machine_val(v));
  Machine_val(v) = NULL;
  return Val_unit;
}

/* What came of it. */
enum outcome { NO, YES, MISTAKE, NOT_YET, NO_MEMORY, DEFECT };

static intnat outcome(machine *m, enum state state) {
  static const enum outcome of[] = { [STOPPED] = NOT_YET, [TOO_LARGE] = NO_MEMORY, [FAULTY] = DEFECT };
  const script *s = m->more;
  return state != READY ? of[state] : s->code_of_mistake ? MISTAKE : s->holds ? YES : NO;
}

intnat burrow_javascript_state(value v) { return outcome(Machine_val(v), Machine_val(v)->state); }
intnat burrow_javascript_go_on(value v) { return outcome(Machine_val(v), burrow_go_on(Machine_val(v))); }

/* The text is copied before anything can stop. */
static intnat with_text(machine *m, void (*work)(machine *), value text) {
  script *s = m->more;
  s->text = Bytes_val(text);
  s->text_size = caml_string_length(text);
  s->holds = false;
  return outcome(m, burrow_work(m, work));
}

intnat burrow_javascript_read(value v, value text) { return with_text(Machine_val(v), add_function, text); }
intnat burrow_javascript_know(value v, value document) { return with_text(Machine_val(v), add_globals, document); }

static intnat call(machine *m, intnat function, value args, bool is_kept, bool is_fold) {
  script *s = m->more;
  s->function = (uint32_t)function;
  s->is_fold = is_fold;
  s->out.keeps = is_kept;
  return with_text(m, run_function, args);
}

intnat burrow_javascript_call(value v, intnat function, value args, value is_kept) { return call(Machine_val(v), function, args, Bool_val(is_kept), false); }
intnat burrow_javascript_fold(value v, intnat function, value all, value is_kept) { return call(Machine_val(v), function, all, Bool_val(is_kept), true); }
value burrow_javascript_has_kept(value v) { return Val_bool(((script *)Machine_val(v)->more)->out.has_kept); }

intnat burrow_javascript_map(value v, intnat function, value document) {
  ((script *)Machine_val(v)->more)->function = (uint32_t)function;
  return with_text(Machine_val(v), run_map, document);
}

intnat burrow_javascript_ask(value v, intnat function, value document) {
  script *s = Machine_val(v)->more;
  s->function = (uint32_t)function;
  s->is_moving = true;
  return with_text(Machine_val(v), ask_condition, document);
}

/* of a document that stays where it is until the answer is there */
intnat burrow_javascript_ask_at(value v, intnat function, intnat at, intnat size) {
  machine *m = Machine_val(v);
  script *s = m->more;
  s->function = (uint32_t)function;
  s->is_moving = false;
  s->text = (const uint8_t *)at;
  s->text_size = (size_t)size;
  return outcome(m, burrow_work(m, ask_condition));
}

/* the one that was read last */
intnat burrow_javascript_last(value v) { return ((script *)Machine_val(v)->more)->size - 1; }
intnat burrow_javascript_code(value v) { return ((script *)Machine_val(v)->more)->code_of_mistake; }

value burrow_javascript_living(value unit) { return Val_long(burrow_machines()); }

static value bytes_of(const buffer *b) { return caml_alloc_initialized_string(b->size, (const char *)b->at); }
value burrow_javascript_answer(value v) { return bytes_of(&((script *)Machine_val(v)->more)->out); }
value burrow_javascript_emitted(value v) { return bytes_of(&((script *)Machine_val(v)->more)->emitted); }

/* the same with values of OCaml's all around, for bytecode */
value burrow_javascript_state_byte(value v) { return Val_long(burrow_javascript_state(v)); }
value burrow_javascript_go_on_byte(value v) { return Val_long(burrow_javascript_go_on(v)); }
value burrow_javascript_read_byte(value v, value text) { return Val_long(burrow_javascript_read(v, text)); }
value burrow_javascript_know_byte(value v, value document) { return Val_long(burrow_javascript_know(v, document)); }
value burrow_javascript_map_byte(value v, value function, value document) { return Val_long(burrow_javascript_map(v, Long_val(function), document)); }
value burrow_javascript_call_byte(value v, value function, value args, value is_kept) {
  return Val_long(burrow_javascript_call(v, Long_val(function), args, is_kept));
}
value burrow_javascript_fold_byte(value v, value function, value all, value is_kept) {
  return Val_long(burrow_javascript_fold(v, Long_val(function), all, is_kept));
}
value burrow_javascript_ask_byte(value v, value function, value document) { return Val_long(burrow_javascript_ask(v, Long_val(function), document)); }
value burrow_javascript_ask_at_byte(value v, value function, value at, value size) {
  return Val_long(burrow_javascript_ask_at(v, Long_val(function), Long_val(at), Long_val(size)));
}
value burrow_javascript_last_byte(value v) { return Val_long(burrow_javascript_last(v)); }
value burrow_javascript_code_byte(value v) { return Val_long(burrow_javascript_code(v)); }
