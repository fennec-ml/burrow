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

/* The place for one more in the piece, or NULL if it is full. */
static inline uint8_t *place_for(value t, size_t size) {
  const struct caml_ba_array *piece = Caml_ba_array_val(Field(t, PIECE));
  const intnat taken = Long_val(Field(t, TAKEN)), documents = Long_val(Field(t, DOCUMENTS));
  uint8_t name[24] = { 0 }, *const end = name + sizeof name, *const from = digits(end - 1, documents);
  const size_t named = end - from;
  if ((size_t)(piece->dim[0] - taken) < 1 + named + size) return NULL;
  uint8_t *at = (uint8_t *)piece->data + taken;
  *at++ = DOCUMENT;
  memcpy(at, from, named);
  Field(t, TAKEN) = Val_long(taken + 1 + named + size);
  Field(t, DOCUMENTS) = Val_long(documents + 1);
  Field(t, WEIGHT) = Val_long(Long_val(Field(t, WEIGHT)) + size);
  return at + named;
}

static inline int put_one(value t, const void *document, size_t size) {
  uint8_t *at = place_for(t, size);
  if (at) memcpy(at, document, size);
  return at != NULL;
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

/* ---- some of their fields ---------------------------------------------------------------------------------- */

/* So many names are looked for. A name is compared with each field, so the work is as the names times the bytes: more of it than ONE is not done for
   one document here, and no more than ALL in one call. */
enum { NAMES = 64, ONE = 1 << 20, ALL = 1 << 22 };
enum { IS_FULL = -1, NOT_HERE = -2 };

typedef struct { bytes at; size_t size; } part;

static inline int is_among(value names, const field *f) {
  for (; names != Val_emptylist; names = Field(names, 1))
    if (string_size(Field(names, 0)) == f->name_size && memcmp(String_val(Field(names, 0)), f->name, f->name_size) == 0) return 1;
  return 0;
}

/* Projection.copied */
enum { ONLY, WITHOUT };

/* The fields with these names, or what lies between them. As in OCaml, no more fields are looked for than there are names, so there can be one part more
   than that. How many there are, or -1 if the document is broken. */
static int find_parts(raw document, value names, int left, int without, part *parts) {
  rest r = inside(document);
  bytes from = r.at;
  field f;
  int n = 0, found = FOUND;
  while (left && (found = next(&r, &f)) == FOUND) {
    if (!is_among(names, &f)) continue;
    const bytes at = f.name - 1;
    if (!without) parts[n++] = (part){ at, r.at - at };
    else if (at > from) parts[n++] = (part){ from, at - from };
    from = r.at;
    left--;
  }
  if (found == BROKEN || r.at > r.end) return -1;
  if (without && r.end > from) parts[n++] = (part){ from, r.end - from };
  return n;
}

static void write_parts(uint8_t *at, const part *parts, int n, uint32_t size) {
  memcpy(at, &size, 4);
  at += 4;
  for (int i = 0; i < n; at += parts[i++].size) memcpy(at, parts[i].at, parts[i].size);
  *at = 0;
}

/* The same with only some of their fields. If it is none: whether the piece is full, or the first one is for OCaml. */
value burrow_gathered_pick(value t, value raws, value fields, value most, value bytes) {
  const value names = Field(fields, 0);
  const int without = Tag_val(fields) == WITHOUT;
  const uint32_t named = length(names);
  part parts[NAMES + 1];
  size_t work = 0;
  intnat n = 0;
  for (; raws != Val_emptylist && n < Long_val(most) && work < ALL; raws = Field(raws, 1), n++) {
    const item found = item_of(Field(raws, 0));
    const size_t its = found.document.mv_size * named;
    const int there = named > NAMES || its > ONE ? -1 : find_parts(document(&found), names, named, without, parts);
    if (there < 0) return Val_long(n ? n : NOT_HERE);
    size_t size = 5;
    for (int i = 0; i < there; i++) size += parts[i].size;
    if (is_enough(t, size, bytes)) break;
    uint8_t *at = place_for(t, size);
    if (!at) return Val_long(n ? n : IS_FULL);
    write_parts(at, parts, there, (uint32_t)size);
    work += its;
  }
  return Val_long(n);
}

/* ---- and others ------------------------------------------------------------------------------------------------ */

value burrow_gathered_add_text(value t, value document) { return Val_bool(put_one(t, String_val(document), caml_string_length(document))); }

value burrow_gathered_copy(value piece, value to, value at, value size) {
  memcpy(Bytes_val(to) + Long_val(at), Caml_ba_data_val(piece), Long_val(size));
  return Val_unit;
}
