/* What outside.h copies, and what gather.h and key.h say, for a test to look at. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <sys/mman.h>
#include <unistd.h>

#include "arena.h"
#include "collate.h"
#include "gather.h"
#include "key.h"
#include "outside.h"

/* The copy, which is good until the next one. [other] is where [known] was. */
value burrow_test_outside(value v, value known, value other) {
  static arena *kept = NULL;
  forget(kept);
  kept = NULL;
  return outside(v, known, other, &kept);
}

/* A copy of each document, so many bytes before memory that nobody may read, as if a file ended there. All of them stay. */
value burrow_test_at_the_end(value raws, value before) {
  CAMLparam1(raws);
  CAMLlocal3(all, raw, link);
  const size_t page = (size_t)sysconf(_SC_PAGESIZE);
  all = Val_emptylist;
  for (; raws != Val_emptylist; raws = Field(raws, 1)) {
    const item i = item_of(Field(raws, 0));
    const size_t size = i.document.mv_size, room = (size + (size_t)Long_val(before) + page - 1) / page * page;
    uint8_t *at = mmap(NULL, room + page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
    if (at == MAP_FAILED || mprotect(at + room, page, PROT_NONE)) caml_failwith("no memory");
    at += room - (size_t)Long_val(before) - size;
    memcpy(at, i.document.mv_data, size);
    raw = caml_alloc_tuple(5);
    Store_field(raw, 0, Val_long((intnat)at));
    Store_field(raw, 1, Val_long(size));
    Store_field(raw, 2, Val_long((intnat)at));
    Store_field(raw, 3, Val_long(size));
    Store_field(raw, 4, Val_false);
    link = caml_alloc_small(2, 0);
    Field(link, 0) = raw;
    Field(link, 1) = all;
    all = link;
  }
  CAMLreturn(all);
}

/* For each document in [raws] a list with what is at each of the paths: its type, how many names lead to it, and where it lies. The fields that do not decide are only
   filled for every [each]th document, and the others get none. There are few documents in the first batch, and more in each that follows. */
value burrow_test_gather(value paths, value deciding, value each, value raws) {
  CAMLparam1(raws);
  CAMLlocal4(all, of_one, cell, link);
  arena *kept = NULL;
  const uint32_t first = Int_val(deciding), fields = (uint32_t)Wosize_val(paths);
  gathering *g = gathering_of(outside(paths, 0, 0, &kept), first, &kept);
  if (!g) caml_raise_out_of_memory();
  static uint8_t room[GATHERED * 64][8];
  uint32_t used = 0, most = 3, before = 0;
  all = Val_emptylist;
  while (raws != Val_emptylist) {
    item documents[GATHERED];
    uint64_t chosen[WORDS] = { 0 };
    uint32_t n = 0;
    batch b = { 0 };
    for (; n < most && raws != Val_emptylist; raws = Field(raws, 1)) documents[n++] = item_of(Field(raws, 0));
    most = 3 * most < GATHERED ? 3 * most : GATHERED;
    if (!gather_rows(g, documents, n, &b)) caml_raise_out_of_memory();
    for (uint32_t row = 0; row < n; row++, before++) if (before % Int_val(each) == 0) set_bit(chosen, row);
    b.chosen = chosen;
    /* before the others are there, for they can go over it */
    slot *decided = malloc((size_t)first * n * sizeof(slot) + 1);
    for (uint32_t f = 0; f < first; f++) for (uint32_t row = 0; row < n; row++) decided[f * n + row] = slot_at(&b.fields[f], row);
    if (!gather_others(g, &b)) caml_raise_out_of_memory();
    for (uint32_t row = 0; row < n; row++) {
      of_one = Val_emptylist;
      for (uint32_t f = fields; f-- > 0;) {
        if (f >= first && !has_bit(chosen, row)) continue;
        const slot s = f < first ? decided[f * n + row] : slot_at(&b.fields[f], row);
        const raw v = as_raw(&s, room[used++ % (GATHERED * 64)]);
        cell = caml_alloc_tuple(4);
        Store_field(cell, 0, Val_int(s.type));
        Store_field(cell, 1, Val_int(s.names));
        Store_field(cell, 2, Val_long((intnat)v.at));
        Store_field(cell, 3, Val_long(v.size));
        link = caml_alloc_small(2, 0);
        Field(link, 0) = cell;
        Field(link, 1) = of_one;
        of_one = link;
      }
      link = caml_alloc_small(2, 0);
      Field(link, 0) = of_one;
      Field(link, 1) = all;
      all = link;
    }
    free(decided);
  }
  forget(kept);
  CAMLreturn(all);
}

/* the key of the first value in a document, or none if only OCaml can make it */
value burrow_test_key(value collation, value document) {
  buffer b = { 0 };
  field f;
  rest r = inside((raw){ (bytes)String_val(document), (uint32_t)caml_string_length(document), DOCUMENT });
  const int is_made = next(&r, &f) == FOUND && encode(&b, f.value, letters_of(collation));
  const value key = is_made ? caml_alloc_some(caml_alloc_initialized_string(b.size, (const char *)b.at)) : Val_none;
  free(b.at);
  return key;
}

/* where the value ends that begins there in these bytes, or -1 */
value burrow_test_behind(value key, value from, value turned) {
  const size_t size = caml_string_length(key);
  /* in a place of their own, so that a tool can tell if something behind them is read */
  uint8_t *copy = malloc(size ? size : 1);
  if (!copy) caml_raise_out_of_memory();
  memcpy(copy, String_val(key), size);
  bytes to = behind(copy + Long_val(from), copy + size, Bool_val(turned) ? 255 : 0);
  const long behind = to ? to - copy : -1;
  free(copy);
  return Val_long(behind);
}
