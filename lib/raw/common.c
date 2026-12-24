/* The same documents for several who calculate with them: each is gone through once, for all the fields that any of them asks for, and everybody gets a batch
   with those that are their own. */

#include <caml/alloc.h>
#include <caml/fail.h>

#include "found.h"
#include "gather.h"
#include "outside.h"

typedef struct {
  arena *all;
  gathering *gathering;
  item documents[GATHERED];
  uint64_t given; /* so many batches */
  batch now;      /* the last one, with the fields of all */
} common;

typedef struct {
  source source;
  const common *of;
  uint64_t taken;    /* that many of its batches */
  uint32_t n;
  uint32_t *numbers; /* of the own fields, among those of all */
  vector *fields;
} part;

#define Common_val(v) ((common *)Nativeint_val(v))

static int next_batch(source *s, batch *b) {
  part *p = (part *)s;
  const common *c = p->of;
  if (p->taken == c->given) return MDB_NOTFOUND;
  p->taken = c->given;
  for (uint32_t i = 0; i < p->n; i++) p->fields[i] = c->now.fields[p->numbers[i]];
  *b = c->now;
  b->fields = p->fields;
  return MDB_SUCCESS;
}

value burrow_common_begin(value paths) {
  arena *all = NULL;
  common *c = allot(&all, sizeof(common));
  if (!c) caml_raise_out_of_memory();
  memset(c, 0, sizeof(common));
  c->all = all;
  paths = outside(paths, 0, 0, &c->all);
  if (!paths || !(c->gathering = gathering_of(paths, 0, &c->all))) { forget(c->all); caml_raise_out_of_memory(); }
  return caml_copy_nativeint((intnat)c);
}

value burrow_common_close(value v) {
  arena *all = Common_val(v)->all;
  forget(all);
  return Val_unit;
}

/* a Source.t with the fields that have these numbers */
value burrow_common_part(value v, value numbers) {
  common *c = Common_val(v);
  const uint32_t n = (uint32_t)Wosize_val(numbers);
  part *p = allot(&c->all, sizeof(part));
  uint32_t *own = allot(&c->all, n * sizeof(uint32_t));
  vector *fields = allot(&c->all, n * sizeof(vector));
  if (!p || !own || !fields) caml_raise_out_of_memory();
  for (uint32_t i = 0; i < n; i++) own[i] = (uint32_t)Long_val(Field(numbers, i));
  *p = (part){ .source = { next_batch, NULL, NULL, NULL, 0 }, .of = c, .taken = c->given, .n = n, .numbers = own, .fields = fields };
  return caml_copy_nativeint((intnat)p);
}

/* As many of them as go into one batch, and gives back the others. They are what is looked for, so there is nothing to be sure of. */
value burrow_common_put(value v, value passing, value raws) {
  common *c = Common_val(v);
  const uint64_t first = c->now.first + c->now.rows;
  uint32_t n = 0;
  for (size_t size = 0; raws != Val_emptylist && n < GATHERED && size < BYTES; raws = Field(raws, 1), n++) {
    c->documents[n] = item_of(Field(raws, 0));
    size += c->documents[n].document.mv_size;
  }
  if (!gather_rows(c->gathering, c->documents, n, &c->now)) caml_raise_out_of_memory();
  c->now.first = first;
  c->now.passing = Bool_val(passing);
  c->given++;
  return raws;
}
