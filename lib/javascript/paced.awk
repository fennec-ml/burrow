# What is otherwise here than in quickjs-ng 0.18.0: every loop that can be long lets others go on now and then, and no mistake ends the process, see machine.h.
# It fails with a version that has these lines no more, or in another order.

# in the function that begins with [where], this instead of that
function change(where, from, to) {
  n++
  wheres[n] = where
  froms[n] = from
  tos[n] = to
}
function before(where, line, what) { change(where, line, what " " line) }

BEGIN {
  CALLED = "emit_source_loc_at(s, call_line ? call_line : first_line, call_line ? call_col : first_col); call_line = 0;"
  UNFOLD = "if (unlikely(p->is_exotic && p->class_id == JS_CLASS_INIT_COUNT) && burrow_unfold(ctx, JS_MKPTR(JS_TAG_OBJECT, p))) return -1;"
  CHANGE = "if (unlikely(p->class_id == JS_CLASS_INIT_COUNT) && burrow_to_change(ctx, JS_MKPTR(JS_TAG_OBJECT, p))) return -1;"
}

function changes_of(file) {
  if (file ~ /cutils\.h$/) {
    change("", "#include <unistd.h>", "#include <unistd.h>\n#include \"machine.h\"\n" \
           "#undef assert\n#define assert(it) ((it) ? (void)0 : burrow_broken())\n#define abort() burrow_broken()")
    before("static inline int utf8_scan(const char *buf, size_t buf_len, size_t *plen)\n", "len++;", "burrow_passed(len);")
    DECODE = "*dest, size_t dest_len, const char *src, size_t src_len)\n"
    before("static inline size_t utf8_decode_buf8(uint8_t " DECODE, "uint32_t c = *p++;", "burrow_passed(i);")
    before("static inline size_t utf8_decode_buf16(uint16_t " DECODE, "uint32_t c = *p++;", "burrow_passed(i);")
    before("static void heapsortx(", "swap(basep, basep + i, size);", "burrow_worked(64 * size);")
    before("static inline void rqsort(", "if (c == 0) {", "burrow_worked(16);")
    before("", "if (c == 0) {", "burrow_worked(16);")
  }

  if (file ~ /quickjs\.c$/) {
    change("", "#include \"quickjs.h\"", "#include \"quickjs.h\"\n#include \"inside.h\"")
    # how deep it may go is found out little by little, see inside.c
    DEEP = "static inline bool js_check_stack_overflow(JSRuntime *rt, size_t alloca_size)"
    before(DEEP "\n", DEEP, "static bool burrow_is_too_deep(JSRuntime *rt, uintptr_t at);\n")
    change("", "return unlikely(sp < rt->stack_limit);", "return unlikely(sp < rt->stack_limit) && burrow_is_too_deep(rt, sp);")
    change("static void update_stack_limit(", "rt->stack_limit = rt->stack_top - rt->stack_size;", "rt->stack_limit = rt->stack_top;")

    before("static int string_buffer_concat(StringBuffer *s, JSString *p,\n", "if (to <= from)", "burrow_worked(16 + (to > from ? to - from : 0));")
    before("static int string_buffer_fill(", "if (string_buffer_putc16(", "burrow_worked(8);")
    before("const char *JS_ToCStringLen2(", "c = src[pos];", "burrow_passed((size_t)pos);")
    before("", "c = src[pos++];", "burrow_passed((size_t)pos);")
    before("static int js_string_memcmp(JSString *p1, JSString *p2, int len)\n", "if (likely(!p1->is_wide_char)) {",
           "if (unlikely(len > 256)) burrow_worked(len);")

    before("static int js_string_memcmp_pos(", "if (likely(!p1->is_wide_char)) {", "if (unlikely(len > 256)) burrow_worked(len);")

    # millions of values that are given back, and the search for those that only know each other
    before("static void js_array_finalizer(JSRuntime *rt, JSValueConst val)\n", "JS_FreeValueRT(", "burrow_passed(i);")
    before("static void js_array_mark(JSRuntime *rt, JSValueConst val,\n", "JS_MarkValue(rt, p->u.array", "burrow_passed(i);")
    before("static void free_zero_refcount(", "free_gc_object(rt, p);", "burrow_worked(64);")
    before("static void gc_decref(JSRuntime *rt)\n", "mark_children(rt, p, gc_decref_child);", "burrow_worked(64);")
    before("static void gc_scan(", "mark_children(rt, p, gc_scan_incref_child);", "burrow_worked(64);")
    before("", "mark_children(rt, p, gc_scan_incref_child2);", "burrow_worked(64);")
    before("static void gc_free_cycles(", "free_gc_object(rt, p);", "burrow_worked(64);")
    before("", "js_free_rt(rt, p);", "burrow_worked(64);")

    # what is said about the mistakes that are made most, in the words of MongoDB's engine
    change("static JSValue JS_ThrowStackOverflow(JSContext *ctx)\n", "JS_ThrowRangeError(ctx, \"Maximum call stack size exceeded\")",
           "JS_ThrowInternalError(ctx, \"too much recursion\")")

    # It never says that this is to end, so nobody has to look at what comes of it.
    change("static no_inline __exception int __js_poll_interrupts(", "JS_INTERRUPT_COUNTER_INIT", "burrow_look()")

    change("static JSValue JS_GetPropertyInternal(", "cannot read property '%s' of null", "can't access property \\\"%s\\\" of null")
    change("", "cannot read property '%s' of undefined", "can't access property \\\"%s\\\" of undefined")

    # An object of a document has its fields in it when somebody changes it or wants to know all of them, see inside.h. And lists of any length do not have to
    # be there.
    before("static int __exception JS_GetOwnPropertyNamesInternal(JSContext *ctx,\n", "sh = p->shape;", UNFOLD)
    before("static int JS_TryGetPropertyInt64(", "if (likely(", "js_poll_interrupts(ctx);")
    before("JSValue JS_GetPropertyInt64(", "if (likely(", "js_poll_interrupts(ctx);")
    before("static int delete_property(JSContext *ctx, JSObject *p, JSAtom atom)\n", "sh = p->shape;", CHANGE)
    before("static int JS_SetPropertyInternal2(", "prs = find_own_property(&pr, p1, prop);",
           "if (unlikely(p1->class_id == JS_CLASS_INIT_COUNT) && burrow_to_change(ctx, JS_MKPTR(JS_TAG_OBJECT, p1))) goto fail;")
    before("int JS_SetPropertyInt64(", "if ((uint64_t)idx", "js_poll_interrupts(ctx);")
    before("static int JS_CreateProperty(JSContext *ctx, JSObject *p,\n", "if (p->is_exotic) {", CHANGE)
    before("int JS_DefineProperty(JSContext *ctx, JSValueConst this_obj,\n", "prs = find_own_property(&pr, p, prop);", CHANGE)
    before("int JS_DeletePropertyInt64(", "if ((uint64_t)idx", "js_poll_interrupts(ctx);")

    change("static JSValue JS_ToPrimitiveFree(JSContext *ctx, JSValue val, int hint)\n", "\"toPrimitive\"", "\"can't convert Object to string\"")
    change("", "\"toPrimitive\"", "\"can't convert Object to string\"")

    # numbers with a million bits
    before("static void js_mp_mul_basecase(", "r = js_mp_add_mul1(", "burrow_worked(8 * op1_size);")
    before("static void js_mp_divnorm(", "r = js_mp_sub_mul1(", "burrow_worked(8 * nb);")
    before("static JSBigInt *js_bigint_from_string(", "h = js_mp_mul1(", "burrow_worked(8 * len);")
    before("static JSValue js_bigint_to_string1(", "v = js_mp_div1(", "burrow_worked(8 * len);")
    change("static JSValue JS_ToNumberHintFree(JSContext *ctx, JSValue val,\n", "cannot convert BigInt", "can't convert BigInt")
    change("", "cannot convert symbol", "can't convert symbol")
    change("static JSValue JS_ToStringInternal(JSContext *ctx, JSValueConst val,\n", "cannot convert symbol", "can't convert symbol")

    # long texts and lists, wherever something is done with each part of them without asking JavaScript
    before("static JSValue JS_ToQuotedString(", "c = string_getc(p, &i);", "burrow_worked(8);")
    before("static __exception int js_append_enumerate(", "if (JS_DefinePropertyValueUint32(", "js_poll_interrupts(ctx);")
    before("", "value = JS_IteratorNext(", "js_poll_interrupts(ctx);")

    # what was read of a document and is kept with it is no field of it yet
    change("        CASE(OP_put_field):", "if (!prs)", "if (!prs || unlikely(p->class_id == JS_CLASS_INIT_COUNT))")
    # the way back out of very many calls
    before(" exception:", "if (needs_backtrace(rt->current_exception)", "burrow_worked(1 << 9);")

    # code with very many names
    before("static __exception int next_token(JSParseState *s)\n", "free_token(", "js_poll_interrupts(s->ctx);")
    # which was right behind a space only
    change("", "s->token.col_num = max_int(1, s->mark - s->eol);", "s->token.col_num = (int)(s->token.ptr - s->token.line_start) + 1;")
    before("static int json_parse_string(", "c = *p++;", "burrow_worked(16);")
    before("static int get_first_lexical_var(", "scope = ", "burrow_worked(16);")
    # The place of a mistake is that of its statement, or of the last function that was called in it: there it is the name of the function, or the [new] before
    # it, or the parenthesis if a name begins the statement and arguments follow.
    change("static __exception int js_parse_postfix_expr(JSParseState *s, int parse_flags)\n", "int import_line_num, import_col_num;",
           "int import_line_num, import_col_num, call_line = 0, call_col = 0; " \
           "const int first_line = s->token.line_num, first_col = s->token.col_num; const void *first_ptr = s->token.ptr;")
    change("            do_get_var:", "emit_source_loc_at(s, identifier_line_num, identifier_col_num);", "")
    change("    case TOK_NEW:", "emit_source_loc(s);", "")
    before("        parse_func_call:", "if (next_token(s))",
           "if (call_type == FUNC_CALL_NEW || " \
           "(get_prev_opcode(fd) == OP_scope_get_var && (first_ptr != this_machine()->begun || peek_token(s, false) == ')'))) call_line = 0; " \
           "else if (!call_line) call_line = s->token.line_num, call_col = s->token.col_num;")
    change("            parse_func_call2:", "emit_source_loc(s);", "")
    before("", "switch(opcode) {", CALLED)
    before("            emit_func_call:", "switch(opcode) {", CALLED)
    before("        parse_property:", "if (s->token.val == TOK_PRIVATE_NAME) {", "call_line = s->token.line_num, call_col = s->token.col_num;")
    change("static __exception int js_parse_expr_binary(", "emit_source_loc(s);", "")
    before("static __exception int js_parse_var(", "if (tok == TOK_VAR) {", "emit_source_loc(s);")
    before("static __exception int js_parse_statement_or_decl(JSParseState *s,\n", "switch(tok = s->token.val) {",
           "emit_source_loc(s); this_machine()->begun = s->token.ptr;")
    # where the last statement of a function begins, and whether that is only an expression: see script.c
    before("    hasexpr:", "emit_source_loc(s);",
           "if (s->cur_func->parent && !s->cur_func->parent->parent) this_machine()->expression = (const char *)s->token.ptr;")
    before("static __exception int js_parse_source_element(JSParseState *s)", "if (s->token.val == TOK_FUNCTION ||",
           "if (fd->parent && !fd->parent->parent) this_machine()->statement = (const char *)s->token.ptr;")

    before("static void free_bytecode_atoms(JSRuntime *rt,\n", "op = bc_buf[pos];", "burrow_worked(8);")
    before("static __exception int resolve_variables(", "op = bc_buf[pos];", "js_poll_interrupts(ctx);")
    before("static void compute_pc2line_info(", "uint32_t pc = ", "burrow_worked(8);")
    before("static __exception int resolve_labels(", "op = bc_buf[pos];", "js_poll_interrupts(ctx);")
    before("static __exception int compute_stack_size(", "op = bc_buf[pos];", "burrow_worked(8);")

    before("    if (s->token.val == TOK_ARROW) {", "if (js_parse_assign_expr(s))", "emit_source_loc(s);")

    before("static JSValue js_array_includes(", "if (js_strict_eq2(", "burrow_passed((size_t)n);")
    before("static JSValue js_array_indexOf(", "if (js_strict_eq2(", "burrow_passed((size_t)n);")
    before("static JSValue js_array_toReversed(", "*pval = js_dup(arrp[i]);", "burrow_passed((size_t)i),")
    before("static JSValue js_array_slice(", "if (JS_CreateDataPropertyUint32Const(", "burrow_passed((size_t)k);")

    # texts, where more is done with each character than to copy it, and one in another
    before("static int string_cmp(", "if (!p1->is_wide_char", "burrow_worked(16 + len);")
    before("static int string_indexof_char(", "if (str16(p)[i] == c)", "burrow_passed((size_t)i);")
    before("static JSValue js_string_isWellFormed(", "c = str16(p)[i];", "burrow_worked(8);")
    before("static JSValue js_string_toWellFormed(", "c = str16(p)[i];", "burrow_worked(8);")
    before("static JSValue js_string_split(", "e = string_indexof(", "js_poll_interrupts(ctx);")
    before("static int to_utf32_buf(", "b[j++] = string_getc(p, &i);", "burrow_passed((size_t)i),")
    before("static JSValue js_string_localeCompare(", "if (as[i] != bs[i])", "if (burrow_passed((size_t)i), as[i] == bs[i]) continue; else")
    before("static JSValue js_string_toLowerCase(", "c = string_getc(p, &i);", "burrow_worked(64);")
    before("int lre_check_timeout(", "return (", "burrow_look();")
    before("static JSValue json_parse_value(", "switch(s->token.val) {", "js_poll_interrupts(ctx);")
    before("static int js_json_to_str(", "indent1 = JS_UNDEFINED;", "js_poll_interrupts(ctx);")
    change("", "\"circular reference\"", "\"cyclic object value\"")
    change("", "BigInt are forbidden in JSON.stringify", "BigInt value can't be serialized in JSON")
    change("static JSValue JS_ThrowTypeErrorRevokedProxy(", "revoked proxy", "illegal operation attempted on a revoked proxy")
    before("static JSProxyData *get_proxy_method(", "if (js_check_stack_overflow(", "js_poll_interrupts(ctx);")
    before("static void delete_map_weak_ref(", "pwr = &wr->next_weak_ref;", "burrow_worked(64);")
    before("static JSValue js_map_clear(", "map_delete_record(", "burrow_worked(64);")
    before("static void js_map_finalizer(JSRuntime *rt, JSValueConst val)\n", "if (!mr->empty)", "burrow_worked(64);")
    before("", "if (!mr->empty) {", "burrow_worked(64);")
    before("static void js_map_mark(JSRuntime *rt, JSValueConst val,\n", "JS_MarkValue(rt, mr->key", "burrow_worked(16);")
    before("static JSValue js_global_decodeURI(", "c = string_get(p, k);", "burrow_worked(64);")
    before("static JSValue js_global_encodeURI(", "c = string_get(p, k);", "burrow_worked(64);")
    before("static JSValue js_global_escape(", "c = string_get(p, i);", "burrow_worked(64);")
    before("static JSValue js_global_unescape(", "c = string_get(p, i);", "burrow_worked(64);")

    # dates as MongoDB's engine writes them
    change("static JSValue get_date_string(", "Date value is NaN", "invalid date")
    change("", "\"Invalid Date\"", "fmt == 3 ? \"InvalidDate\" : \"Invalid Date\"")
    before("", "if (part & 1) {", "if (fmt == 3) pos = burrow_local_date(buf, sizeof buf, part & 1, part & 2, fields), part = 0;")
    change("", "/* XXX: tack the time zone code? */", "pos += burrow_zone(buf + pos, sizeof buf - (size_t)pos, this_val);")

    SCAN = "for (; k != stop; k += inc) {"
    for (i = 0; i < 11; i++) change(i ? "" : "static JSValue js_typed_array_indexOf(", SCAN, SCAN " burrow_passed((size_t)k);")
    TURN = "while (p1 < p2) {"
    for (i = 0; i < 4; i++) change(i ? "" : "static JSValue js_typed_array_reverse(", TURN, TURN " burrow_passed((size_t)p1);")
  }

  if (file ~ /libregexp\.c$/) {
    # From one question to the next it can go through the whole pattern, or a text that was there before.
    change("", "#define INTERRUPT_COUNTER_INIT 10000", "#define INTERRUPT_COUNTER_INIT s->turns")
    before("static int dbuf_insert(", "memmove(", "burrow_worked(s->size - pos);")
    before("static int re_string_list_canonicalize(", "if (", "burrow_worked(1 << 12);")
    before("static int re_parse_char_class(", "if (", "burrow_worked(1 << 12);")
    before("static bool re_need_check_adv_and_capture_init(", "need_check_adv = true;", "burrow_worked(2 * bc_buf_len);")
    before("static int re_parse_term(REParseState *s, bool is_backward_dir)\n", "last_atom_start = -1;", "burrow_worked(1 << 10);")
    before("static int re_parse_alternative(", "memmove(", "burrow_worked(end - start);")
    change("typedef struct {\n", "int interrupt_counter;", "int interrupt_counter, turns;")
    change("#define SAVE_CAPTURE_CHECK(", "break;", "{ s->interrupt_counter -= (int)((sp - sp1) >> 6); break; }")
    before("", "CHECK_STACK_SPACE(2);", "s->interrupt_counter -= (int)((sp - sp1) >> 6);")
    before("        case REOP_back_reference:", "for(i = 0; i < n; i++) {", "lre_poll_timeout(s);")
    before("", "cptr1 = cptr1_start;", "s->interrupt_counter -= (int)((cptr1_end - cptr1_start) >> 6);")
    before("int lre_exec(", "s->interrupt_counter = ", "s->turns = 1 + 1000000 / (get_u32(bc_buf + RE_HEADER_BYTECODE_LEN) + 100);")
  }

  if (file ~ /libunicode\.c$/) {
    TABLE = "burrow_worked(1 << 14);"
    # what is made of a table each time that a pattern names it
    before("int cr_op(CharRange *cr, const uint32_t *a_pt, int a_len,\n", "a_idx = 0;", "burrow_worked(8 * (size_t)(a_len + b_len));")
    before("static void sort_cc(", "buf[k + 1] = ch1;", "burrow_worked(8 * (j - k));")
    before("static void to_nfd_rec(", "c = src[i];", "burrow_worked(64);")
    before("int unicode_normalize(", "last_cc = unicode_get_cc(buf[i]);", "burrow_worked(64);")
    before("int unicode_script(", "p = unicode_script_table;", TABLE)
    before("static int unicode_general_category1(", "p = unicode_gc_table;", TABLE)
    before("static int unicode_prop1(", "p = unicode_prop_table[prop_idx];", TABLE)
    before("static int unicode_case1(", "for(i = 0; i < 3; i++) {", TABLE)
  }
}

BEGIN { changes_of(ARGV[1]); done = 1 }

{
  if (done <= n && !inside && (wheres[done] == "" || index($0 "\n", wheres[done]) == 1)) inside = 1
  if (inside && (at = index($0, froms[done]))) {
    $0 = substr($0, 1, at - 1) tos[done] substr($0, at + length(froms[done]))
    done++
    inside = 0
  }
  print
}

END { if (ARGV[1] ~ /quickjs\.c$/) print "#include \"inside.c\"" }
END { if (done <= n) { print ARGV[1] ": no \"" froms[done] "\" in " wheres[done] > "/dev/stderr"; exit 1 } }
