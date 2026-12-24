/* What a formula has for the documents of a source that count. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>

#include "collate.h"
#include "desk.h"
#include "outside.h"

/* The type and the bytes of each value, for the last document first and of each the last expression first, and how often it has stopped: since it had worked for long
   enough, and since there was so much. That is soon the case, if it is not [patient]. Behind a gate that is not open there are no values. */
value burrow_test_compute(value from, value made, value fields, value collation, value patient) {
  CAMLparam1(collation);
  CAMLlocal3(all, link, one);
  arena *kept = NULL;
  source *s = Source_val(from);
  item *documents = malloc(ROWS * sizeof(item));
  made = outside(made, 0, 0, &kept);
  fields = outside(fields, 0, 0, &kept);
  const formula *p = formula_of(made, fields, &kept);
  desk *f = p ? desk_of(p, &kept) : NULL;
  uint32_t pauses = 0, parts = 0;
  size_t steps = 0;
  batch b;
  int rc;
  if (!f) caml_failwith("no memory");
  if (!Bool_val(patient)) { f->much_work = 2000; f->much_made = 4000; f->too_much_made = 50000; }
  all = Val_emptylist;
  while ((rc = s->next(s, &b)) == MDB_SUCCESS && (rc = s->fill(s, &b)) == MDB_SUCCESS) {
    uint32_t next = 0, until = 0;
    if (needs_documents(p) && !b.documents) {
      for_each_row(row, b.chosen, b.rows) s->document(s, row, &documents[row]);
      b.documents = documents;
    }
    if (!compute_for(f, &b, b.fields, b.chosen, NULL)) caml_failwith("no memory");
    while (next < b.rows) {
      const enum outcome o = compute(f, letters_of(collation), &until, &steps);
      if (o == PAUSE) { pauses++; continue; }
      if (o != DONE || until <= next || until > b.rows) caml_failwith("it does not go on");
      if (until < b.rows) parts++;
      for (; next < until; next++) {
        if (!has_bit(b.chosen, next)) continue;
        int is_open = 1;
        for (uint32_t k = 0; k < p->n_results; k++) {
          uint8_t room[8];
          const slot v = is_open ? slot_at(computed(f, k), next) : odd_value;
          const raw r = as_raw(&v, room);
          if (k < p->n_gates && v.type == BOOL && !v.whole) is_open = 0;
          one = caml_alloc_string(1 + (v.type == ODD ? 0 : r.size));
          Bytes_val(one)[0] = v.type;
          if (v.type != ODD && r.size) memcpy(Bytes_val(one) + 1, r.at, r.size);
          link = caml_alloc_small(2, 0);
          Field(link, 0) = one;
          Field(link, 1) = all;
          all = link;
        }
      }
    }
  }
  forget_desk(f);
  forget(kept);
  free(documents);
  if (rc != MDB_NOTFOUND) caml_failwith("the source failed");
  link = caml_alloc_tuple(3);
  Store_field(link, 0, all);
  Store_field(link, 1, Val_long(pauses));
  Store_field(link, 2, Val_long(parts));
  CAMLreturn(link);
}
