/* Documents that came from elsewhere: whether Codec would write the same bytes for what it reads there. */

#include "raw.h"

#include <caml/alloc.h>
#include <caml/memory.h>

/* what is deeper is left to Codec, and what is kept can have no more than 180 */
enum { DEEP = 100 };

/* the name that an element of an array has by its place */
static inline int is_place(const field *f, uint32_t place) {
  uint32_t n = 0;
  if (f->name_size == 0 || f->name_size > 9 || (f->name_size > 1 && *f->name == '0')) return 0;
  for (uint32_t i = 0; i < f->name_size; i++) {
    const uint8_t digit = f->name[i] - '0';
    if (digit > 9) return 0;
    n = 10 * n + digit;
  }
  return n == place;
}

/* no NaN and no infinity, and no more than 34 digits */
static inline int is_plain_decimal(bytes p) {
  const uint64_t high = load64(p + 8);
  if ((high >> 61 & 3) == 3) return 0;
  const unsigned __int128 digits = (unsigned __int128)(high & 0x1ffffffffffffull) << 64 | load64(p);
  return digits < (unsigned __int128)10000000000000000ull * 1000000000000000000ull;
}

static int is_usual(raw v, int levels) {
  switch (v.type) {
    case STRING: case SYMBOL: case CODE: return v.size >= 5 && v.at[v.size - 1] == 0;
    case BOOL: return *v.at <= 1;
    case BINARY: return v.at[4] != 2;
    case DECIMAL: return is_plain_decimal(v.at);
    case UNDEFINED: case REGEX: case POINTER: case CODE_WITH_SCOPE: return 0;
    case DOCUMENT: case ARRAY: break;
    default: return 1;
  }
  if (levels == 0) return 0;
  rest r = inside(v);
  field f;
  int found;
  for (uint32_t n = 0; (found = next(&r, &f)) == FOUND; n++)
    if ((v.type == ARRAY && !is_place(&f, n)) || !is_usual(f.value, levels - 1)) return 0;
  return found == END;
}

value burrow_sent_end_of(value s, value from) {
  const bytes start = (bytes)String_val(s), end = start + string_size(s);
  raw doc;
  if (found_at(&doc, DOCUMENT, start + Long_val(from), end) != FOUND || !is_usual(doc, DEEP)) return Val_long(0);
  return Val_long(doc.at + doc.size - start);
}

value burrow_sent_arranged(value s) {
  CAMLparam1(s);
  CAMLlocal1(made);
  const size_t size = string_size(s);
  const raw doc = { (bytes)String_val(s), (uint32_t)size, DOCUMENT };
  rest r = inside(doc);
  field f;
  size_t id = 0, behind = 0;
  int found;
  for (bytes at = r.at; (found = next(&r, &f)) == FOUND; at = r.at) {
    if (!is_usual(f.value, DEEP)) break;
    if (f.name_size == 3 && memcmp(f.name, "_id", 3) == 0) {
      if (id) break;
      id = at - doc.at;
      behind = r.at - doc.at;
    } else if (f.value.type == TIMESTAMP && load64(f.value.at) == 0) break; /* it stands for the time */
  }
  if (found != END || !id) CAMLreturn(caml_alloc_string(0));
  if (id == 4) CAMLreturn(s);
  made = caml_alloc_string(size);
  uint8_t *to = Bytes_val(made);
  const bytes from = (bytes)String_val(s);
  memcpy(to, from, 4);
  memcpy(to + 4, from + id, behind - id);
  memcpy(to + 4 + behind - id, from + 4, id - 4);
  memcpy(to + behind, from + behind, size - behind);
  CAMLreturn(made);
}
