/* How a group finds its key, for test_hash.ml. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <sys/mman.h>
#include <unistd.h>

#include "alike.h"

/* This text as a key, right before memory that nobody may read. There is room for two. */
static slot at_an_end(value text, int which) {
  static uint8_t *ends[2];
  const size_t page = (size_t)sysconf(_SC_PAGESIZE), size = caml_string_length(text);
  if (!ends[which]) {
    uint8_t *at = mmap(NULL, 2 * page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
    if (at == MAP_FAILED || mprotect(at + page, page, PROT_NONE)) caml_failwith("no memory");
    ends[which] = at + page;
  }
  return (slot){ .type = STRING, .size = (uint32_t)size, .at = memcpy(ends[which] - size, String_val(text), size) };
}

value burrow_test_hash(value text) {
  const slot key = at_an_end(text, 0);
  return Val_long((intnat)hash_of(&key));
}

value burrow_test_is_same_key(value a, value b) {
  const slot x = at_an_end(a, 0), y = at_an_end(b, 1);
  return Val_bool(is_same_key(&x, &y));
}

/* The same for numbers: a decimal as its 16 bytes, and a double or an int64 as itself. */
static slot of_number(value v) {
  slot s = { .type = DECIMAL, .size = 16, .at = (bytes)String_val(v) };
  if (Tag_val(v) == Double_tag) s = (slot){ .type = DOUBLE, .size = 8, .real = Double_val(v) };
  if (Tag_val(v) == Custom_tag) s = (slot){ .type = INT64, .size = 8, .whole = Int64_val(v) };
  if (!as_key(&s, 0)) caml_failwith("no key");
  return s;
}

value burrow_test_hash_number(value v) {
  const slot key = of_number(v);
  return Val_long((intnat)hash_of(&key));
}

value burrow_test_is_same_number(value a, value b) {
  const slot x = of_number(a), y = of_number(b);
  return Val_bool(is_same_key(&x, &y));
}
