/* The documents of an answer, copied from where they lie into the array that they are sent as: each behind its type and its number, which is its name
   there. The array is in pieces, so nothing is copied twice when it grows. OCaml's collector has no work with them: they are given back when the answer
   is sent, and only what nobody sends waits for it. */

#include <caml/bigarray.h>
#include <caml/fail.h>

#include "found.h"
#include "memory.h"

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

/* the number n, which ends at this place, and where it begins */
static inline uint8_t *digits(uint8_t *end, uintnat n) {
  do *--end = (uint8_t)('0' + n % 10); while (n /= 10);
  return end;
}

/* Puts one more into the piece, or says that it is full. */
static inline int put_one(value t, const void *document, size_t size) {
  const struct caml_ba_array *piece = Caml_ba_array_val(Field(t, PIECE));
  const intnat taken = Long_val(Field(t, TAKEN)), documents = Long_val(Field(t, DOCUMENTS));
  uint8_t name[24] = { 0 }, *const end = name + sizeof name, *const from = digits(end - 1, documents);
  const size_t named = end - from;
  if ((size_t)(piece->dim[0] - taken) < 1 + named + size) return 0;
  uint8_t *at = (uint8_t *)piece->data + taken;
  *at++ = DOCUMENT;
  memcpy(at, from, named);
  memcpy(at + named, document, size);
  Field(t, TAKEN) = Val_long(taken + 1 + named + size);
  Field(t, DOCUMENTS) = Val_long(documents + 1);
  Field(t, WEIGHT) = Val_long(Long_val(Field(t, WEIGHT)) + size);
  return 1;
}

/* A list of Raw.t, as many of them as the piece has room for, with fewer than so many bytes in all, but for the first one: how many these are */
value burrow_gathered_add(value t, value raws, value most, value bytes) {
  intnat n = 0;
  for (; raws != Val_emptylist && n < Long_val(most); raws = Field(raws, 1), n++) {
    const item found = item_of(Field(raws, 0));
    const size_t size = found.document.mv_size;
    if (Field(t, DOCUMENTS) != Val_long(0) && Long_val(Field(t, WEIGHT)) + size > (size_t)Long_val(bytes)) break;
    if (!put_one(t, found.document.mv_data, size)) break;
  }
  return Val_long(n);
}

value burrow_gathered_add_text(value t, value document) { return Val_bool(put_one(t, String_val(document), caml_string_length(document))); }

value burrow_gathered_copy(value piece, value to, value at, value size) {
  memcpy(Bytes_val(to) + Long_val(at), Caml_ba_data_val(piece), Long_val(size));
  return Val_unit;
}
