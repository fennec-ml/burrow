#include "outside.h"

/* lists are long, and end in their last field: that is no call */
static int copy(value v, value known, value other, arena **all, value *to) {
  for (;;) {
    if (v == known) v = other;
    *to = v;
    if (Is_long(v) || v == other) return 1;
    const int tag = Tag_val(v);
    const mlsize_t words = Wosize_val(v);
    /* what was lazy and is computed: the GC puts the value in its place sooner or later */
    if (tag == Forward_tag) { v = Forward_val(v); continue; }
    if (tag >= Forcing_tag && tag <= Abstract_tag) { *to = Val_unit; return 1; }
    header_t *made = allot(all, (words + 1) * sizeof(value));
    if (!made) return 0;
    *made = Caml_out_of_heap_header(words, tag);
    value *fields = (value *)(made + 1);
    *to = (value)fields;
    if (tag > Abstract_tag) { memcpy(fields, (const void *)v, words * sizeof(value)); return 1; }
    if (words == 0) return 1;
    for (mlsize_t i = 0; i + 1 < words; i++)
      if (!copy(Field(v, i), known, other, all, &fields[i])) return 0;
    to = &fields[words - 1];
    v = Field(v, words - 1);
  }
}

value outside(value v, value known, value other, arena **all) {
  value made;
  return copy(v, known, other, all, &made) ? made : 0;
}
