/* Burrow_core.Bson.t as C sees it: the constructors with arguments in the order of their declaration, then those without. */

#ifndef BURROW_BSON_H
#define BURROW_BSON_H

#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <stddef.h>
#include <stdint.h>

#include "names.h"

enum {
  Bool, Int, Int64, Float, String, Document, Array, Object_id, Date, Timestamp, Binary, Regex, Decimal128, Code, Code_with_scope, Symbol
};
#define Null Val_int(0)
#define Min_key Val_int(1)
#define Max_key Val_int(2)

/* the only argument, or the first */
#define Argument(v) Field(v, 0)

/* of a list */
static inline uint32_t length(value l) {
  uint32_t n = 0;
  for (; l != Val_emptylist; l = Field(l, 1)) n++;
  return n;
}

/* caml_string_length, which is a call */
static inline size_t string_size(value s) {
  size_t last = Bosize_val(s) - 1;
  return last - Byte_u(s, last);
}

#endif
