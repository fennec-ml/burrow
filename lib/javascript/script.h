/* Scripts of a query in a machine, and the values that go to them and come back: BSON on both sides, as it lies in a file. */

#ifndef BURROW_SCRIPT_H
#define BURROW_SCRIPT_H

#include <raw.h>

#include "inside.h"
#include "machine.h"

/* Kinds of values that JavaScript has not got, by their places among the prototypes. */
enum kind { LONG, INT, DECIMAL128, OBJECT, BYTES, STAMP, SMALLEST, GREATEST, REFERENCE, ORDINARY, SOURCE, PLACE, KINDS };

/* The code of one with a scope, unless its lengths say that this goes on behind it. Before it is the size of both, and behind it at least an empty document. */
static inline bool without_scope(raw v, raw *code) {
  const uint32_t size = v.size < 14 ? 0 : load32(v.at + 4);
  if (size < 1 || size > v.size - 13) return false;
  *code = (raw){ v.at + 4, size + 4, CODE };
  return true;
}

/* Where documents are read from: until the call is [over] that got them, or as long as somebody knows them, if the bytes behind this belong to it.
   Those of a source that [is_fixed] cannot be changed. */
typedef struct { uint32_t users; bool over, is_fixed; } source;

/* Where an object of a document has its fields. It is no more what is written there if somebody [has_changed] it, or [has_been_given] an object or a list
   out of it, and may have changed that. */
typedef struct { source *of; raw at; bool has_changed, has_been_given; } document;

/* one of these kinds, as BSON has it */
typedef struct { uint8_t type; uint32_t size; uint8_t at[]; } boxed;

/* What is undefined is null for all others. On its way through OCaml to another function it [keeps] what it is, though BSON has not got that any more: as a
   symbol that is no text in UTF-8, so that nobody else has one like it. */
typedef struct { uint8_t *at; size_t size, room; bool keeps, has_kept; } buffer;

#define UNDEFINED_BETWEEN "\x0b\0\0\0\xffundefined"
static inline bool is_undefined(raw v) { return v.type == SYMBOL && v.size == sizeof UNDEFINED_BETWEEN && !memcmp(v.at, UNDEFINED_BETWEEN, v.size); }

typedef struct {
  JSValue prototypes[KINDS], least, greatest, pattern, emit;
  JSAtom obj, id, number, emit_name;
  /* the document of a condition twice, as [this] and as [obj]: they are used again if nobody has kept them */
  JSValue root[2];
  JSValue *functions;
  uint32_t size, room;
  /* the question, whose bytes can be gone when the machine has stopped once if they are [moving] */
  const uint8_t *text;
  size_t text_size;
  bool is_moving, is_fold, is_emitting, is_putting, is_listing;
  uint32_t function;
  /* and the answer: bytes, or the text of a mistake with its number */
  buffer out, emitted;
  int code_of_mistake;
  bool holds;
} script;

static inline script *this_script(void) { return this_machine()->more; }

/* ---- documents.c ------------------------------------------------------------------------- */

void define_documents(JSContext *ctx);
JSValue of_raw(JSContext *ctx, raw v, source *s, int level);
JSValue unreadable(JSContext *ctx); /* for bytes that are no document */
JSValue new_document(JSContext *ctx, source *s, raw at, enum kind kind);
JSValue box(JSContext *ctx, enum kind kind, int type, const void *at, size_t size);
/* what it is, or NULL for others */
const boxed *unboxed(JSValueConst v);
static inline bool is_id(JSValueConst v) { const boxed *b = unboxed(v); return b && b->type == OBJECT_ID; }
source *new_source(JSContext *ctx, const uint8_t *bytes, size_t size);
void leave_source(JSContext *ctx, source *s);

/* ---- answers.c --------------------------------------------------------------------------- */

void put_bytes(JSContext *ctx, buffer *b, const void *at, size_t size);
/* A value as the field of a document with this name. Whether that went well: if not, there is an exception. */
bool put_value(JSContext *ctx, buffer *b, const char *name, size_t size, JSValueConst v);
/* An object as a document, also if it would be something else as a value. */
bool put_whole(JSContext *ctx, buffer *b, JSValueConst v);
/* The same for what a function gives back: a document that nobody changed is the same in every byte, and any other begins with its _id. */
bool put_result(JSContext *ctx, buffer *b, JSValueConst v);
/* Whether a mongod would take a document or list, or a text, that has so many bytes in BSON. If not, there is an exception. */
bool document_fits(JSContext *ctx, size_t size);
bool text_fits(JSContext *ctx, JSValueConst v, size_t size);
/* what goes around fields: the place of its size, which is known at the end */
size_t begin_document(JSContext *ctx, buffer *b);
void end_document(JSContext *ctx, buffer *b, size_t at);

/* ---- script.c ------------------------------------------------------------------------------ */

/* The function that a text is, or what it is the inside of. If it cannot be read there is an exception, which may know where that is. */
JSValue function_of(JSContext *ctx, const uint8_t *text, size_t size, bool *has_place);

/* ---- natives.c ----------------------------------------------------------------------------- */

void define_natives(JSContext *ctx);
/* Throws a mistake with a number of its own. */
JSValue refuse(JSContext *ctx, int code, const char *format, ...);

/* A timestamp is an object with two fields that anybody can change, so what they are is looked at when it is read again. Without an answer there is an
   exception. */
enum part { SECONDS, INCREMENT };
JSValue new_stamp(JSContext *ctx, uint32_t seconds, uint32_t increment);
bool part_of_stamp(JSContext *ctx, enum part part, JSValueConst v, uint32_t *n);

#endif
