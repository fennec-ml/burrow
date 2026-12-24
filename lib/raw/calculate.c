/* A Calculation.t: batch after batch from its source, the rows that count, and the groups that they come to. What it asks is copied out of the heap when it
   begins. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <errno.h>

#include "collate.h"
#include "group.h"
#include "outside.h"
#include "portion.h"

/* the parts of a Calculation.t, and of a Collation.t */
enum { FIELDS, DECIDING, TEST, BY, FOLDS, ELEMENTS };
enum { LETTERS = 2, COLLATION = 3 };

typedef struct {
  arena *all;
  inquiry asked;
  value *letters;       /* where the test has those of the collation, which are good for the call that has set them, or NULL */
  int64_t times;
  portion portion;
  groups *groups;
  unwritten *unwritten; /* what OCaml was asked for last */
} calculation;

#define Calculation_val(v) ((calculation *)Nativeint_val(v))

static void forget_calculation(calculation *c) {
  forget_portion(&c->portion);
  forget_groups(c->groups);
  forget(c->all);
  free(c);
}

static int begin(calculation *c, value asked, value collation) {
  inquiry *q = &c->asked;
  /* the letters are looked at where OCaml has them, for it finds out about more of them meanwhile */
  value *known = NULL, *by = NULL;
  if (Is_some(collation)) {
    if (!(known = allot(&c->all, (COLLATION + 1) * sizeof(value)))) return 0;
    known[0] = (value)Caml_out_of_heap_header(COLLATION, 0);
    by = known + 1;
    for (int i = 0; i < COLLATION; i++) by[i] = Val_unit;
    c->letters = &by[LETTERS];
  }
  asked = outside(asked, Is_some(collation) ? Some_val(collation) : 0, (value)by, &c->all);
  if (!asked) return 0;
  const value keys = Field(asked, BY), folds = Field(asked, FOLDS), elements = Field(asked, ELEMENTS), test = Field(asked, TEST);
  const uint32_t n_folds = (uint32_t)Wosize_val(folds);
  fold *all = allot(&c->all, n_folds * sizeof(fold) + 1);
  q->fields = Field(asked, FIELDS);
  q->n_fields = (uint32_t)Wosize_val(q->fields);
  q->deciding = (uint32_t)Int_val(Field(asked, DECIDING));
  q->n_by = (uint32_t)Wosize_val(keys);
  q->by = allot(&c->all, q->n_by * sizeof(int) + 1);
  q->needs = allot(&c->all, q->n_fields + 1);
  if (!all || !q->by || !q->needs) return 0;
  memset(q->needs, 0, q->n_fields);
  for (uint32_t i = 0; i < q->n_by; i++) {
    q->by[i] = Int_val(Field(keys, i));
    q->needs[q->by[i]] = VALUES | OF_ARRAYS;
  }
  for (uint32_t i = 0; i < n_folds; i++) {
    all[i] = (fold){ Int_val(Field(Field(folds, i), 0)), Int_val(Field(Field(folds, i), 1)) };
    if (all[i].field == WHOLE) q->whole = 1;
    else q->needs[all[i].field] |= all[i].kind == TOTAL ? VALUES : VALUES | OF_ARRAYS;
  }
  if (Is_some(elements)) {
    /* its values go to the groups by themselves, as the only field of their rows */
    q->elements = Some_val(elements);
    q->element = q->by[0];
    q->needs[q->element] = VALUES;
    q->by[0] = 0;
  }
  if (Is_some(test) && !(q->condition = condition_of(Some_val(test), &c->all))) return 0;
  c->groups = groups_of(q->by, q->n_by, all, n_folds);
  return c->groups && begin_portion(&c->portion, q, &c->all);
}

value burrow_calculate_begin(value asked, value collation) {
  calculation *c = calloc(1, sizeof(calculation));
  if (!c) caml_raise_out_of_memory();
  if (!begin(c, asked, collation)) { forget_calculation(c); caml_raise_out_of_memory(); }
  return caml_copy_nativeint((intnat)c);
}

value burrow_calculate_close(value v) { forget_calculation(Calculation_val(v)); return Val_unit; }

static value begin_with(calculation *c, source *from, int64_t times) {
  c->times = times;
  read_from(&c->portion, from);
  return Val_unit;
}

/* What comes next: all documents that a scan leads to, or the rows of somebody else, or the documents of a list. */
value burrow_calculate_follow(value v, value scan) {
  documents *d = &Calculation_val(v)->portion.own;
  d->scan = scan_of(scan);
  d->passing = 0;
  return begin_with(Calculation_val(v), &d->source, 1);
}

value burrow_calculate_read(value v, value from) { return begin_with(Calculation_val(v), Source_val(from), 1); }

value burrow_calculate_give(value v, value times, value passing, value raws) {
  documents *d = &Calculation_val(v)->portion.own;
  const uint32_t n = length(raws);
  if (n > d->room) {
    item *more = realloc(d->given, n * sizeof(item));
    if (!more) caml_raise_out_of_memory();
    d->given = more;
    d->room = n;
  }
  for (uint32_t i = 0; i < n; i++, raws = Field(raws, 1)) d->given[i] = item_of(Field(raws, 0));
  d->scan = NULL;
  d->at = 0;
  d->count = n;
  d->passing = Bool_val(passing);
  return begin_with(Calculation_val(v), &d->source, Long_val(times));
}

static enum next take_and_go_on(calculation *c, value letters, int *rc) {
  portion *p = &c->portion;
  size_t steps = 0;
  for (;;) {
    const enum next todo = bring_on(p, letters, &steps, rc);
    c->unwritten = &p->keys.unwritten;
    if (todo != TO_GROUP) return todo;
    switch (group_rows(c->groups, p->ready, &p->keys, p->rows, c->times, letters)) {
      case ASKS: c->unwritten = unwritten_in(c->groups); return UNWRITTEN;
      case NO_MEMORY: *rc = ENOMEM; return MORE;
      case DONE: rows_are_grouped(p); steps += p->ready->rows / 4; break;
      default: return MORE;
    }
  }
}

value burrow_calculate_go_on(value v, value collation) {
  calculation *c = Calculation_val(v);
  const value letters = letters_of(collation);
  int rc = MDB_SUCCESS;
  if (c->letters) *c->letters = letters;
  const enum next todo = take_and_go_on(c, letters, &rc);
  if (rc == ENOMEM) caml_raise_out_of_memory();
  check(rc);
  return Val_int(todo);
}

value burrow_calculate_doubted(value v) { return list_doubted(&Calculation_val(v)->portion); }
value burrow_calculate_let_in(value v, value number) { let_in(&Calculation_val(v)->portion, Long_val(number)); return Val_unit; }
value burrow_calculate_odd(value v) { return list_odd(&Calculation_val(v)->portion); }

value burrow_calculate_known(value v, value written) {
  if (!take_known(&Calculation_val(v)->portion, written)) caml_raise_out_of_memory();
  return Val_unit;
}

value burrow_calculate_unwritten(value v) { return list_unwritten(Calculation_val(v)->unwritten); }

value burrow_calculate_write(value v, value keys) {
  if (!write_them(Calculation_val(v)->unwritten, keys)) caml_raise_out_of_memory();
  return Val_unit;
}

value burrow_calculate_arrived(value v) { return Val_long(Calculation_val(v)->portion.arrived); }
value burrow_calculate_next(value v) { return next_groups(Calculation_val(v)->groups); }
