/* The documents of an answer, copied from where they lie into the array that they are sent as: each behind its type and its number, which is its name
   there. The array is in pieces, so nothing is copied twice when it grows. OCaml's collector has no work with them: they are given back when the answer
   is sent, and only what nobody sends waits for it. */

#include <caml/bigarray.h>
#include <caml/fail.h>

#include "found.h"
#include "memory.h"
#include "shown.h"

/* The collector frees it, but is not told how large it is, or it would hurry each time. */
value burrow_gathered_piece(value size) {
  intnat n = Long_val(size);
  void *at = malloc(n);
  if (!at) caml_raise_out_of_memory();
  value piece = caml_ba_alloc(CAML_BA_CHAR | CAML_BA_C_LAYOUT | CAML_BA_EXTERNAL, 1, at, &n);
  Caml_ba_array_val(piece)->flags |= CAML_BA_MANAGED;
  return piece;
}

/* What is left has no bytes: who comes too late, or once more, finds nothing. */
value burrow_gathered_free(value piece) {
  struct caml_ba_array *b = Caml_ba_array_val(piece);
  free(b->data);
  b->data = NULL;
  b->dim[0] = 0;
  return Val_unit;
}

/* Gathered.t */
enum { PIECE, TAKEN, DOCUMENTS, WEIGHT };

/* Where the next one goes, behind its type and its number, and where the piece ends. */
typedef struct { uint8_t *at; const uint8_t *end; } gap;

static inline gap gap_in(value t) {
  const struct caml_ba_array *piece = Caml_ba_array_val(Field(t, PIECE));
  uint8_t *const at = (uint8_t *)piece->data + Long_val(Field(t, TAKEN)), *const end = (uint8_t *)piece->data + piece->dim[0];
  uint8_t name[24], *const behind = name + sizeof name, *from;
  behind[-1] = 0;
  from = digits(behind - 1, Long_val(Field(t, DOCUMENTS)));
  *--from = DOCUMENT;
  if (end - at < behind - from) return (gap){ end, end };
  memcpy(at, from, behind - from);
  return (gap){ at + (behind - from), end };
}

/* and that it is there now */
static inline void add(value t, gap g, size_t size) {
  Field(t, TAKEN) = Val_long(g.at + size - (const uint8_t *)Caml_ba_data_val(Field(t, PIECE)));
  Field(t, DOCUMENTS) += 2; /* one more */
  Field(t, WEIGHT) = Val_long(Long_val(Field(t, WEIGHT)) + size);
}

static inline int put_one(value t, const void *document, size_t size) {
  const gap g = gap_in(t);
  if ((size_t)(g.end - g.at) < size) return 0;
  memcpy(g.at, document, size);
  add(t, g, size);
  return 1;
}

static inline int is_enough(value t, size_t size, value bytes) {
  return Field(t, DOCUMENTS) != Val_long(0) && Long_val(Field(t, WEIGHT)) + size > (size_t)Long_val(bytes);
}

/* A list of Raw.t, as many of them as the piece has room for, with no more than so many bytes in all, but for the first one: how many these are */
value burrow_gathered_add(value t, value raws, value most, value bytes) {
  intnat n = 0;
  for (; raws != Val_emptylist && n < Long_val(most); raws = Field(raws, 1), n++) {
    const item found = item_of(Field(raws, 0));
    const size_t size = found.document.mv_size;
    if (is_enough(t, size, bytes) || !put_one(t, found.document.mv_data, size)) break;
  }
  return Val_long(n);
}

/* ---- some of what is in them ------------------------------------------------------------------------------ */

/* After so many steps in one call the others have their turn. */
enum { ALL_STEPS = 1 << 18 };

/* The same with only what is shown of them, Shown.t. If it is none: whether the piece is full, or the first one is for OCaml. */
value burrow_gathered_pick(value t, value raws, value what, value most, value bytes) {
  shown s;
  size_t work = 0;
  intnat n = 0;
  if (!read_shown(&s, what)) return Val_long(NOT_HERE);
  for (; raws != Val_emptylist && n < Long_val(most) && work < ALL_STEPS; raws = Field(raws, 1), n++) {
    const item found = item_of(Field(raws, 0));
    const gap g = gap_in(t);
    intnat size = show(&s, document(&found), g.at, g.end, &work);
    /* it has no more than the document, unless the elements of an array had no numbers */
    if (size == NO_ROOM && (size_t)(g.end - g.at) >= found.document.mv_size) size = NOT_HERE;
    if (size < 0) return Val_long(n ? n : size);
    if (is_enough(t, size, bytes)) break;
    add(t, g, size);
  }
  return Val_long(n);
}

/* ---- and others ------------------------------------------------------------------------------------------------ */

value burrow_gathered_add_text(value t, value document) { return Val_bool(put_one(t, String_val(document), caml_string_length(document))); }

value burrow_gathered_address(value piece) { return Val_long((intnat)Caml_ba_data_val(piece)); }

value burrow_gathered_copy(value piece, value to, value at, value size) {
  memcpy(Bytes_val(to) + Long_val(at), Caml_ba_data_val(piece), Long_val(size));
  return Val_unit;
}
