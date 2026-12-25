/* What only OCaml knows, as it tells it: a list of Calculate.told. */

#ifndef BURROW_TOLD_H
#define BURROW_TOLD_H

#include "arena.h"
#include "batch.h"
#include "bson.h"

typedef struct { value left; arena **to; } told;

/* Calculate.told: Nothing, or No_element, or one of these */
enum { SIMPLE, WRITTEN_DOWN };

static inline slot told_number(int type, uint32_t size, int64_t whole) { return (slot){ .type = (uint8_t)type, .size = size, .whole = whole }; }

/* The next one. What it points to is there for as long as [to]. 0 without memory. */
static inline int next_told(told *t, slot *s) {
  *s = (slot){ .type = ABSENT, .at = (bytes) "" };
  if (!Is_block(t->left)) return 1;
  const value one = Field(t->left, 0);
  t->left = Field(t->left, 1);
  if (!Is_block(one)) { if (one != Val_long(0)) s->type = EMPTY; return 1; }
  const value v = Field(one, 0);
  if (Tag_val(one) == WRITTEN_DOWN) {
    const size_t size = string_size(v);
    const uint8_t *kept = keep(t->to, (bytes)String_val(v), size);
    if (!kept) return 0;
    rest r = inside((raw){ kept, (uint32_t)size, DOCUMENT });
    field f;
    if (next(&r, &f) == FOUND) *s = as_slot(f.value);
    return 1;
  }
  if (!Is_block(v)) { s->type = NOTHING; return 1; }
  const value of = Argument(v);
  switch (Tag_val(v)) {
    case Bool: *s = told_number(BOOL, 1, Bool_val(of)); break;
    case Int: { const intnat n = Long_val(of); *s = n == (int32_t)n ? told_number(INT32, 4, n) : told_number(INT64, 8, n); break; }
    case Int64: *s = told_number(INT64, 8, Int64_val(of)); break;
    case Date: *s = told_number(DATE, 8, Int64_val(of)); break;
    case Float: *s = (slot){ .type = DOUBLE, .size = 8, .real = Double_val(of) }; break;
    case String: {
      const size_t size = string_size(of);
      uint8_t *kept = allot(t->to, size + 5);
      if (!kept) return 0;
      const uint32_t n = little32((uint32_t)size + 1);
      memcpy(kept, &n, 4);
      memcpy(kept + 4, String_val(of), size + 1);
      *s = (slot){ .type = STRING, .size = (uint32_t)size + 5, .at = kept };
    }
  }
  return 1;
}

#endif
