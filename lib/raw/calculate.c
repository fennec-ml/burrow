/* A Calculation.t: batch after batch from its source, the rows that count, and the groups that they come to. What it asks is copied out of the heap when it
   begins, so that several threads can go by it. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/signals.h>
#include <errno.h>

#include "collate.h"
#include "disk.h"
#include "many.h"
#include "outside.h"

/* the parts of a Calculation.t, and of a Collation.t */
enum { FIELDS, DECIDING, TEST, BY, FOLDS, ELEMENTS, COMPUTED };
enum { LETTERS = 2, COLLATION = 3 };

/* so many nanoseconds say what most of the work is */
enum { A_MOMENT = 200 * 1000 };

typedef struct {
  arena *all;
  inquiry asked;
  value *letters;       /* where the test has those of the collation, which are good for the call that has set them, or NULL */
  int64_t times;
  fold *folds;
  uint32_t n_folds;
  int is_used;          /* something has come to it, */
  uint32_t helpers;     /* and so many can help with that, until they are called, */
  int is_worth_it;      /* whatever OCaml has to do */
  size_t steps;         /* what was done alone, */
  uint64_t asked_at, here, there; /* and how long it took here lately, and OCaml to say what only it knows */
  portion portion;
  groups *groups;
  many *many;           /* these have done it instead, or NULL */
  unwritten *unwritten; /* what OCaml was asked for last */
  int is_at_end;        /* there is nothing left but what groups begin with, if only OCaml knows it */
} calculation;

#define Calculation_val(v) ((calculation *)Nativeint_val(v))

static void forget_calculation(calculation *c) {
  forget_many(c->many);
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
  const value keys = Field(asked, BY), folds = Field(asked, FOLDS), elements = Field(asked, ELEMENTS), test = Field(asked, TEST), made = Field(asked, COMPUTED);
  const uint32_t n_folds = c->n_folds = (uint32_t)Wosize_val(folds);
  fold *all = c->folds = allot(&c->all, n_folds * sizeof(fold) + 1);
  q->fields = Field(asked, FIELDS);
  q->n_fields = (uint32_t)Wosize_val(q->fields);
  q->deciding = (uint32_t)Int_val(Field(asked, DECIDING));
  if (Is_some(made) && !(q->formula = formula_of(Field(Some_val(made), 0), q->fields, &c->all))) return 0;
  q->n_columns = q->n_fields + (q->formula ? count_results(q->formula) : 0);
  q->whole = q->formula && needs_documents(q->formula);
  q->n_by = (uint32_t)Wosize_val(keys);
  q->by = allot(&c->all, q->n_by * sizeof(int) + 1);
  q->needs = allot(&c->all, q->n_columns + 1);
  if (!all || !q->by || !q->needs) return 0;
  memset(q->needs, 0, q->n_columns);
  for (uint32_t i = 0; i < q->n_by; i++) {
    q->by[i] = Int_val(Field(keys, i));
    q->needs[q->by[i]] = VALUES | OF_ARRAYS;
  }
  for (uint32_t i = 0; i < n_folds; i++) {
    all[i] = (fold){ Int_val(Field(Field(folds, i), 0)), Int_val(Field(Field(folds, i), 1)) };
    if (all[i].field == WHOLE) q->whole = 1;
    else if (all[i].kind == FIRST && all[i].field >= (int)q->n_fields) q->needs[all[i].field] |= OF_FIRSTS;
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
  c->groups = groups_of(q->by, q->n_by, all, n_folds, 0);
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
  c->is_used = 1;
  c->is_at_end = 0;
  c->helpers = 0;
  c->times = times;
  read_from(&c->portion, from);
  return Val_unit;
}

/* What comes next: all documents that a scan leads to, or the rows of somebody else, or the documents of a list. */
value burrow_calculate_follow(value v, value scan, value helpers, value always) {
  calculation *c = Calculation_val(v);
  documents *d = &c->portion.own;
  const int is_first = !c->is_used;
  d->scan = scan_of(scan);
  d->passing = 0;
  begin_with(c, &d->source, 1);
  if (is_first && !c->letters) c->helpers = (uint32_t)Long_val(helpers);
  c->is_worth_it = Bool_val(always);
  return Val_unit;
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

static enum next take_and_go_on(calculation *c, value letters, size_t *steps, int *rc) {
  portion *p = &c->portion;
  for (;;) {
    const enum next todo = bring_on(p, letters, steps, rc);
    c->unwritten = &p->keys.unwritten;
    if (todo != TO_GROUP) return todo;
    switch (group_rows(c->groups, p->ready, &p->keys, p->rows, c->times, letters)) {
      case ASKS: c->unwritten = unwritten_in(c->groups); return UNWRITTEN;
      case NO_MEMORY: *rc = ENOMEM; return MORE;
      case DONE: rows_are_grouped(p); *steps += p->ready->rows / 4; break;
      default: return MORE;
    }
  }
}

/* When so much is done that others can help if there is much more, it begins anew for them: what one alone has found by now is little. But they cannot do what
   is OCaml's, and where that is most of the work they would only wait for who can. So they are called as soon as it is not. */
static void share(calculation *c) {
  const int is_worth_it = c->is_worth_it || c->there / 2 <= c->here;
  if (!c->many) c->many = many_of(&c->asked, c->folds, c->n_folds, c->portion.own.scan, c->helpers);
  if (c->many && is_worth_it) call_others(c->many);
  if (!c->many || is_worth_it) c->helpers = 0;
  c->here = c->there = 0;
}

static int is_time_to_share(const calculation *c) {
  return c->helpers > 0 && !c->is_at_end && (c->many ? c->here + c->there >= A_MOMENT : c->steps >= STEPS);
}

/* Until they are called a clock runs, but not where there is little to do: that says 0. */
static uint64_t now(const calculation *c) { return c->helpers > 0 && c->steps > STEPS / 2 ? burrow_disk_clock() : 0; }
static void is_answered(calculation *c) { if (c->asked_at) c->there += burrow_disk_clock() - c->asked_at; }

/* Nobody else is at it any more. */
value burrow_calculate_rest(value v) {
  if (Calculation_val(v)->many) end_reading(Calculation_val(v)->many);
  return Val_unit;
}

value burrow_calculate_was_shared(value v) { return Val_bool(Calculation_val(v)->many != NULL); }

static groups *const *groups_of_all(const calculation *c, uint32_t *n) {
  if (c->many) return groups_in(c->many, n);
  *n = 1;
  return &c->groups;
}

static enum next go_on(calculation *c, value collation, int *rc) {
  const value letters = letters_of(collation);
  enum next todo;
  if (c->is_at_end) return AT_END;
  if (c->letters) *c->letters = letters;
  if (!c->many) {
    size_t steps = 0;
    todo = take_and_go_on(c, letters, &steps, rc);
    c->steps += steps;
    return todo;
  }
  caml_enter_blocking_section();
  todo = go_on_with_many(c->many, rc);
  caml_leave_blocking_section();
  if (todo == UNWRITTEN) c->unwritten = unwritten_in_question(c->many);
  return todo;
}

value burrow_calculate_go_on(value v, value collation) {
  calculation *c = Calculation_val(v);
  int rc = MDB_SUCCESS;
  uint32_t n;
  if (is_time_to_share(c)) share(c);
  const uint64_t came = now(c);
  enum next todo = go_on(c, collation, &rc);
  c->asked_at = came ? now(c) : 0;
  c->here += c->asked_at - came;
  if (rc == ENOMEM) caml_raise_out_of_memory();
  check(rc);
  if ((c->is_at_end = todo == AT_END)) { groups *const *all = groups_of_all(c, &n); if (are_waiting(all, n)) todo = ODD_VALUES; }
  return Val_int(todo);
}

/* of which something is asked */
static portion *portion_of(value v) {
  calculation *c = Calculation_val(v);
  return c->many ? portion_in_question(c->many) : &c->portion;
}

value burrow_calculate_doubted(value v) { return list_doubted(portion_of(v)); }

value burrow_calculate_let_in(value v, value counts) {
  calculation *c = Calculation_val(v);
  let_in(portion_of(v), counts);
  is_answered(c);
  return Val_unit;
}

value burrow_calculate_odd(value v) {
  const calculation *c = Calculation_val(v);
  uint32_t n;
  if (!c->is_at_end) return list_odd(portion_of(v));
  groups *const *all = groups_of_all(c, &n);
  return list_waiting(all, n, c->folds);
}

value burrow_calculate_known(value v, value written) {
  calculation *c = Calculation_val(v);
  uint32_t n;
  if (!(c->is_at_end ? take_firsts(groups_of_all(c, &n)[0], written) : take_known(portion_of(v), written))) caml_raise_out_of_memory();
  is_answered(c);
  return Val_unit;
}

value burrow_calculate_unwritten(value v) { return list_unwritten(Calculation_val(v)->unwritten); }

value burrow_calculate_write(value v, value keys) {
  calculation *c = Calculation_val(v);
  if (!write_them(c->unwritten, keys)) caml_raise_out_of_memory();
  is_answered(c);
  return Val_unit;
}

/* OCaml keeps a mistake if this says so, until it is told WRONG. */
value burrow_calculate_comes_later(value v) {
  const calculation *c = Calculation_val(v);
  return Val_bool(c->many && !c->is_at_end && answer_is_mistake(c->many));
}

value burrow_calculate_arrived(value v) {
  const calculation *c = Calculation_val(v);
  return Val_long(c->many ? arrived_in(c->many) : c->portion.arrived);
}

value burrow_calculate_next(value v) {
  uint32_t n;
  groups *const *all = groups_of_all(Calculation_val(v), &n);
  return next_groups(all, n);
}
