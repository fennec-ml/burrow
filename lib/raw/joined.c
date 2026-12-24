/* See joined.mli. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>

#include "found.h"
#include "held.h"
#include "shown.h"

/* Joined.how and Joined.row, and what comes of a call */
#define All Val_int(0)
#define Each_or_none Val_int(2)
enum { FOUND_FOR, MADE };
enum { ROWS, ODD };

typedef struct { uint8_t *bytes; size_t size; item *items; size_t room; } joined;

/* the longest name of an element, with its type and the zero behind it */
enum { NUMBERED = 24 };

value burrow_joined_create(value unit) {
  joined *j = calloc(1, sizeof(joined));
  if (!j) caml_raise_out_of_memory();
  return caml_copy_nativeint((intnat)j);
}

value burrow_joined_close(value v) {
  joined *j = (joined *)Nativeint_val(v);
  free(j->bytes);
  free(j->items);
  free(j);
  return Val_unit;
}

/* What was there may go, for nobody needs it any more. */
static int make_room(joined *j, size_t size, size_t count) {
  if (size > j->size) {
    free(j->bytes);
    j->size = 0;
    if (!(j->bytes = malloc(size))) return 0;
    j->size = size;
  }
  if (count > j->room) {
    free(j->items);
    j->room = 0;
    if (!(j->items = malloc(count * sizeof(item)))) return 0;
    j->room = count;
  }
  return 1;
}

static inline uint8_t *put(uint8_t *at, const void *from, size_t size) {
  memcpy(at, from, size);
  return at + size;
}

static inline void put_size(uint8_t *begun, const uint8_t *end) {
  const uint32_t size = little32((uint32_t)(end - begun));
  memcpy(begun, &size, 4);
}

/* the documents side by side in an array */
static uint8_t *put_array(uint8_t *at, value found) {
  uint8_t *const begun = at;
  uintnat n = 0;
  at += 4;
  for (value l = found; l != Val_emptylist; l = Field(l, 1), n++) {
    const MDB_val document = item_of(Field(l, 0)).document;
    uint8_t name[NUMBERED], *const end = name + sizeof name, *from;
    end[-1] = 0;
    from = digits(end - 1, n);
    *--from = DOCUMENT;
    at = put(put(at, from, end - from), document.mv_data, document.mv_size);
  }
  *at++ = 0;
  put_size(begun, at);
  return at;
}

/* A document falls into what comes before the field and what comes behind it. If it is not there, it comes at the end. */
typedef struct { bytes at, before, behind, end; } around;

static int look_around(around *p, raw outer, value name, int must_go) {
  raw old;
  const int there = lookup(inside(outer), name, &old);
  p->at = outer.at;
  p->end = outer.at + outer.size;
  if (there == BROKEN) return 0;
  if (there == END) { p->before = p->behind = p->end - 1; return 1; }
  p->before = old.at - string_size(name) - 2;
  p->behind = old.at + old.size;
  /* it is there once, or all of them would have to go */
  return !must_go || lookup((rest){ p->behind, p->end - 1 }, name, &old) == END;
}

static void put_row(joined *j, size_t *used, size_t *count, const around *p, value name, value how, value found) {
  const size_t name_size = string_size(name) + 1;
  value l = found;
  do {
    uint8_t *const begun = j->bytes + *used, *at = put(begun, p->at, p->before - p->at);
    if (how == All || l != Val_emptylist) {
      *at++ = how == All ? ARRAY : DOCUMENT;
      at = put(at, String_val(name), name_size);
      if (how == All) at = put_array(at, l);
      else {
        const MDB_val document = item_of(Field(l, 0)).document;
        at = put(at, document.mv_data, document.mv_size);
        l = Field(l, 1);
      }
    }
    at = put(at, p->behind, p->end - p->behind);
    put_size(begun, at);
    j->items[(*count)++] = (item){ { 0, begun }, { at - begun, begun }, 1 };
    *used += at - begun;
  } while (how != All && l != Val_emptylist);
}

value burrow_joined_put(value handle, value name, value how, value rows) {
  CAMLparam1(rows);
  CAMLlocal1(made);
  joined *const j = (joined *)Nativeint_val(handle);
  size_t size = 0, count = 0, used = 0, given = 0;
  const size_t more = string_size(name) + 2 + 5;
  for (value l = rows; l != Val_emptylist; l = Field(l, 1)) {
    const value row = Field(l, 0);
    if (Tag_val(row) == MADE) {
      for (value l = Field(row, 0); l != Val_emptylist; l = Field(l, 1), count++) size += string_size(Field(l, 0));
      continue;
    }
    const size_t outer = item_of(Field(row, 0)).document.mv_size + more;
    size_t found = 0, n = 0;
    for (value l = Field(row, 1); l != Val_emptylist; l = Field(l, 1), n++) found += item_of(Field(l, 0)).document.mv_size;
    size += found + (how == All ? outer + n * NUMBERED : (n + 1) * outer);
    count += how == All ? 1 : n + 1;
  }
  if (!make_room(j, size, count)) caml_raise_out_of_memory();
  count = 0;
  for (value l = rows; l != Val_emptylist; l = Field(l, 1), given++) {
    const value row = Field(l, 0);
    if (Tag_val(row) == MADE) {
      for (value l = Field(row, 0); l != Val_emptylist; l = Field(l, 1)) {
        const value text = Field(l, 0);
        uint8_t *const begun = j->bytes + used;
        put(begun, String_val(text), string_size(text));
        j->items[count++] = (item){ { 0, begun }, { string_size(text), begun }, 1 };
        used += string_size(text);
      }
      continue;
    }
    const value found = Field(row, 1);
    const MDB_val outer = item_of(Field(row, 0)).document;
    const int is_none = found == Val_emptylist && how != All;
    around p;
    if (is_none && how != Each_or_none) continue;
    if (!look_around(&p, (raw){ outer.mv_data, (uint32_t)outer.mv_size, DOCUMENT }, name, is_none)) {
      made = caml_alloc_small(1, ODD);
      Field(made, 0) = Val_long(given);
      CAMLreturn(made);
    }
    put_row(j, &used, &count, &p, name, how, found);
  }
  made = raw_list(j->items, (uint32_t)count);
  value result = caml_alloc_1(ROWS, made);
  CAMLreturn(result);
}
