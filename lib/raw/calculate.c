/* A Calculation.t: batch after batch from its source, the rows that count, and the groups that they come to, or their order. What it asks is copied out
   of the heap when it begins, so that several threads can go by it. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/signals.h>
#include <errno.h>

#include "collate.h"
#include "disk.h"
#include "many.h"
#include "ordered.h"
#include "outside.h"
#include "stored.h"

/* the parts of a Calculation.t, of its result, and of a Collation.t */
enum { FIELDS, DECIDING, TEST, OWN, COMPUTED, RESULT, UNWOUND };
enum { AN_ARRAY, NAMES, KEEPS, WITHIN, FIELDS_THERE, PLACES, COMPUTED_THERE }; /* a Calculation.unwound */
enum { GROUPS, SOME_ROWS };
enum { BY, FOLDS, ELEMENTS, OUTPUTS };
enum { LETTERS = 2, COLLATION = 3 };

/* so many nanoseconds say what most of the work is */
enum { A_MOMENT = 200 * 1000 };

/* so much memory has room for all that few documents need, also for what follows here */
enum { FOR_FEW = (1 << 13) - sizeof(arena) };

typedef struct {
  arena *all;
  inquiry asked;
  value *letters;       /* where the test has those of the collation, which are good for the call that has set them, or NULL */
  int64_t times;
  fold *folds;
  uint32_t n_folds;
  int is_used;          /* something has come to it, */
  uint32_t helpers;     /* and so many can help with that, until they are called, */
  int is_worth_it;      /* whatever OCaml has to do, */
  int is_shared;        /* and they were */
  size_t steps;         /* what was done alone, */
  uint64_t asked_at, here, there; /* and how long it took here lately, and OCaml to say what only it knows */
  portion portion;
  groups *groups;       /* one of these, */
  ordered *ordered;     /* or neither, */
  int are_groups;       /* and the rows of that are the groups of another one, or else documents that an index of columns has */
  many *many;           /* these have done it instead, or NULL */
  unwritten *unwritten; /* what OCaml was asked for last */
  uint32_t sifted;      /* there is room to say of so many whether they count */
  uint64_t looked_up;   /* so many documents, for what an index of columns does not have */
  int is_at_end;
  tour tour;            /* through the groups, first for those that wait because only OCaml knows what they begin with */
  uint32_t n_by;        /* so many keys has each group that comes of it, */
  value outputs;        /* this is what it becomes, */
  grouped *found;       /* once somebody asks */
} calculation;

#define Calculation_val(v) ((calculation *)Nativeint_val(v))

static void forget_calculation(calculation *c) {
  arena *all = c->all;
  forget_grouped(c->found);
  forget_many(c->many);
  forget_portion(&c->portion);
  forget_groups(c->groups);
  forget_ordered(c->ordered);
  forget(all);
}

/* Calculation.rank, or None */
static int read_rank(calculation *c, rank *to, value v) {
  if (!Is_some(v)) return 1;
  const value order = Field(Some_val(v), 1);
  const uint32_t n = (uint32_t)Wosize_val(order);
  rank_part *parts = allot(&c->all, n * sizeof(rank_part) + 1);
  if (!parts) return 0;
  for (uint32_t k = 0; k < n; k++) {
    parts[k] = (rank_part){ Int_val(Field(Field(order, k), 0)), Bool_val(Field(Field(order, k), 1)) };
    if (parts[k].field == WHOLE) c->asked.whole = 1;
    else c->asked.needs[parts[k].field] |= VALUES | OF_ARRAYS;
  }
  *to = (rank){ (uint64_t)Long_val(Field(Some_val(v), 0)), parts, n };
  return 1;
}

static int begin_groups(calculation *c, value of) {
  inquiry *q = &c->asked;
  const value keys = Field(of, BY), folds = Field(of, FOLDS), elements = Field(of, ELEMENTS);
  const uint32_t n_folds = c->n_folds = (uint32_t)Wosize_val(folds);
  fold *all = c->folds = allot(&c->all, n_folds * sizeof(fold));
  c->outputs = Field(of, OUTPUTS);
  c->n_by = q->n_by = (uint32_t)Wosize_val(keys);
  q->by = allot(&c->all, q->n_by * sizeof(int));
  if (!all || !q->by) return 0;
  for (uint32_t i = 0; i < q->n_by; i++) {
    q->by[i] = Int_val(Field(keys, i));
    q->needs[q->by[i]] = VALUES | OF_ARRAYS;
  }
  for (uint32_t i = 0; i < n_folds; i++) {
    all[i] = (fold){ .kind = Int_val(Field(Field(folds, i), 0)), .field = Int_val(Field(Field(folds, i), 1)) };
    if (!read_rank(c, &all[i].rank, Field(Field(folds, i), 2))) return 0;
    if (all[i].field == WHOLE) q->whole = 1;
    else if (all[i].kind == FIRST && all[i].field >= (int)q->n_fields && !q->above) q->needs[all[i].field] |= OF_FIRSTS;
    else q->needs[all[i].field] |= all[i].kind == TOTAL || all[i].kind == MOMENTS || all[i].kind == ALL_NUMBERS ? VALUES : VALUES | OF_ARRAYS;
  }
  if (Is_some(elements)) {
    /* its values go to the groups by themselves, as the only field of their rows */
    q->elements = Some_val(elements);
    q->element = q->by[0];
    q->needs[q->element] = VALUES;
    q->by[0] = 0;
  }
  return (c->groups = groups_of(q->by, q->n_by, all, n_folds, 0, &c->all)) != NULL;
}

/* What is asked of the rows of one level, but for what the groups need. [made] is a Calculation.computed. */
static int begin_level(calculation *c, inquiry *q, value fields, value made) {
  q->fields = fields;
  q->n_fields = (uint32_t)Wosize_val(fields);
  if (Is_some(made) && !(q->formula = formula_of(Field(Some_val(made), 0), fields, &c->all))) return 0;
  q->n_columns = q->n_fields + (q->formula ? count_results(q->formula) : 0);
  q->n_gates = q->formula ? count_gates(q->formula) : 0;
  q->whole = q->formula && needs_documents(q->formula);
  if (!(q->needs = allot(&c->all, q->n_columns + 1))) return 0;
  memset(q->needs, 0, q->n_columns);
  memset(q->needs + q->n_fields, VALUES, q->n_gates);
  return 1;
}

/* And those of their elements. Whoever makes these needs the arrays, and all that is computed, for it can fail. A field that goes on as it is has what only OCaml
   knows of it there as well. */
static int begin_elements_of(calculation *c, inquiry *q, value unwound) {
  inquiry *above = keep(&c->all, q, sizeof(inquiry));
  if (!above) return 0;
  const int array = Int_val(Field(unwound, AN_ARRAY));
  above->is_above = 1;
  memset(above->needs + above->n_fields, VALUES, above->n_columns - above->n_fields);
  above->needs[array] = VALUES;
  *q = (inquiry){ .above = above };
  q->unwinding = (unwinding){ array, (uint32_t)Int_val(Field(unwound, NAMES)), Bool_val(Field(unwound, KEEPS)), Field(unwound, WITHIN), Field(unwound, PLACES) };
  return begin_level(c, q, Field(unwound, FIELDS_THERE), Field(unwound, COMPUTED_THERE));
}

static const inquiry *first_level(const calculation *c) { const inquiry *q = &c->asked; while (q->above) q = q->above; return q; }

static int begin(calculation *c, value asked, value collation, value series) {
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
  const value test = Field(asked, TEST), result = Field(asked, RESULT);
  if (!begin_level(c, q, Field(asked, FIELDS), Field(asked, COMPUTED))) return 0;
  q->deciding = (uint32_t)Int_val(Field(asked, DECIDING));
  if (Is_some(series) && !(q->series = outside(Some_val(series), 0, 0, &c->all))) return 0;
  q->n_own = (uint32_t)Int_val(Field(asked, OWN));
  if (Is_some(test) && !(q->condition = condition_of(Some_val(test), &c->all))) return 0;
  for (value left = Field(asked, UNWOUND); Is_block(left); left = Field(left, 1)) if (!begin_elements_of(c, q, Field(left, 0))) return 0;
  if (Is_long(result)) q->is_number = 1;
  else if (Tag_val(result) == GROUPS ? !begin_groups(c, result) : !(c->ordered = ordered_of(result, &c->all))) return 0;
  return begin_portion(&c->portion, q, &c->all);
}

value burrow_calculate_begin(value asked, value collation, value series) {
  arena *all = arena_of(FOR_FEW);
  if (!all) caml_raise_out_of_memory();
  calculation *c = allot(&all, sizeof(calculation));
  *c = (calculation){ .all = all };
  if (!begin(c, asked, collation, series)) { forget_calculation(c); caml_raise_out_of_memory(); }
  return caml_copy_nativeint((intnat)c);
}

value burrow_calculate_close(value v) { forget_calculation(Calculation_val(v)); return Val_unit; }

static void raise_if(int rc) {
  if (rc == ENOMEM) caml_raise_out_of_memory();
  check(rc);
}

static value begin_with(calculation *c, source *from, int64_t times) {
  c->is_used = 1;
  c->is_at_end = 0;
  c->helpers = 0;
  c->times = times;
  read_from(&c->portion, from, NULL);
  return Val_unit;
}

/* What comes next: all documents that a scan leads to, or the rows of somebody else, or the documents of a list, or what the groups of another one become. */
value burrow_calculate_follow(value v, value scan, value begun, value helpers, value always) {
  calculation *c = Calculation_val(v);
  documents *d = documents_of(&c->portion);
  const int is_first = !c->is_used;
  d->scan = scan_of(scan);
  d->begun = Bool_val(begun) ? items_of(scan) : NULL;
  d->passing = 0;
  begin_with(c, &d->source, 1);
  if (is_first && !c->letters) c->helpers = (uint32_t)Long_val(helpers);
  c->is_worth_it = Bool_val(always);
  return Val_unit;
}

value burrow_calculate_read(value v, value from) { return begin_with(Calculation_val(v), Source_val(from), 1); }

value burrow_calculate_columns(value v, value txn, value table, value documents, value numbers) {
  calculation *c = Calculation_val(v);
  const inquiry *asked = first_level(c);
  source *from;
  int *fields = allot(&c->all, asked->n_fields * sizeof(int));
  if (!fields) caml_raise_out_of_memory();
  for (uint32_t i = 0; i < asked->n_fields; i++) fields[i] = Int_val(Field(numbers, i));
  const index_of_columns index = { (MDB_txn *)Nativeint_val(txn), Int_val(table), Int_val(documents) };
  raise_if(stored_of(&from, index, asked->fields, asked->deciding, fields, &c->looked_up, &c->all));
  return begin_with(c, from, 1);
}

value burrow_calculate_looked_up(value v) { return Val_long(Calculation_val(v)->looked_up); }

value burrow_calculate_give(value v, value times, value passing, value raws) {
  calculation *c = Calculation_val(v);
  documents *d = documents_of(&c->portion);
  const uint32_t n = length(raws);
  if (n > d->room) {
    const uint32_t room = n > 2 * d->room ? n : 2 * d->room;
    if (!(d->given = allot(&c->all, room * sizeof(item)))) { d->room = 0; caml_raise_out_of_memory(); }
    d->room = room;
  }
  for (uint32_t i = 0; i < n; i++, raws = Field(raws, 1)) d->given[i] = item_of(Field(raws, 0));
  d->scan = NULL;
  d->at = 0;
  d->count = n;
  d->passing = Bool_val(passing);
  return begin_with(c, &d->source, Long_val(times));
}

/* The same for a number, and nothing that came before matters any more: there is a byte for each of them, which is 1 once that one counts. */
value burrow_calculate_sift(value v, value raws) {
  calculation *c = Calculation_val(v);
  portion *p = &c->portion;
  const uint32_t n = length(raws);
  if (n > c->sifted) {
    c->sifted = 0;
    if (!(p->counting = allot(&c->all, 2 * (size_t)n))) caml_raise_out_of_memory();
    c->sifted = 2 * n;
  }
  memset(p->counting, 0, n);
  p->own.first = 0;
  return burrow_calculate_give(v, Val_long(1), Val_false, raws);
}

/* What it says of these. */
value burrow_calculate_sifted(value v) {
  const portion *p = &Calculation_val(v)->portion;
  return caml_alloc_initialized_string(p->own.count, (const char *)p->counting);
}

static groups *const *groups_of_all(const calculation *c, uint32_t *n) {
  if (c->many) return groups_in(c->many, n);
  *n = c->groups ? 1 : 0;
  return &c->groups;
}

/* At the end, and once: its groups as documents, of which these fields are asked for. */
static grouped *found_by(calculation *c, value paths, uint32_t deciding) {
  uint32_t n;
  groups *const *all = groups_of_all(c, &n);
  if (!c->ordered && !begin_tour(&c->tour, all, n, 0, &c->all)) caml_raise_out_of_memory();
  sequence *way = c->ordered ? in_order(c->ordered) : &c->tour.groups;
  if (!(c->found = grouped_of(way, c->n_by, c->outputs, paths, deciding, &c->all))) caml_raise_out_of_memory();
  return c->found;
}

value burrow_calculate_take(value v, value of) {
  calculation *c = Calculation_val(v), *before = Calculation_val(of);
  grouped *from = found_by(before, first_level(c)->fields, first_level(c)->deciding);
  if (c->ordered) {
    c->are_groups = 1;
    c->n_by = before->n_by;
    c->outputs = before->outputs;
  }
  return begin_with(c, source_of(from), 1);
}

static enum next take_and_go_on(calculation *c, value letters, size_t *steps, int *rc) {
  portion *p = &c->portion;
  for (;;) {
    const enum next todo = bring_on(p, letters, steps, rc);
    c->unwritten = &p->keys.unwritten;
    if (todo != TO_GROUP) return todo;
    if (c->ordered) switch (order_rows(c->ordered, p->ready, p->rows, p->from, letters, rc)) {
      case ASKS: return UNSORTED;
      case DONE:
        rows_are_grouped(p);
        if (has_enough(c->ordered)) leave_others(p);
        *steps += p->ready->rows / 4;
        continue;
      default: return MORE;
    }
    switch (group_rows(c->groups, p->ready, &p->keys, p->rows, c->times, letters)) {
      case ASKS: c->unwritten = unwritten_in(c->groups); return UNWRITTEN;
      case TOO_LARGE: return TOO_MUCH_IN_ONE;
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
  if (!c->many) c->many = many_of(&c->asked, c->folds, c->n_folds, documents_of(&c->portion)->scan, c->helpers);
  if (c->many && is_worth_it) { call_others(c->many); c->is_shared = 1; }
  if (!c->many || is_worth_it) c->helpers = 0;
  c->here = c->there = 0;
}

static int is_time_to_share(const calculation *c) {
  return c->helpers > 0 && (c->many ? c->here + c->there >= A_MOMENT : c->steps >= STEPS);
}

/* Until they are called a clock runs, but not where there is little to do: that says 0. */
static uint64_t now(const calculation *c) { return c->helpers > 0 && c->steps > STEPS / 2 ? burrow_disk_clock() : 0; }
static void is_answered(calculation *c) { if (c->asked_at) c->there += burrow_disk_clock() - c->asked_at; }

/* Nobody else is at it any more. */
value burrow_calculate_rest(value v) {
  if (Calculation_val(v)->many) end_reading(Calculation_val(v)->many);
  return Val_unit;
}

value burrow_calculate_was_shared(value v) { return Val_bool(Calculation_val(v)->is_shared); }

static enum next go_on(calculation *c, value collation, int *rc) {
  const value letters = letters_of(collation);
  enum next todo;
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
  if (!c->is_at_end) {
    if (is_time_to_share(c)) share(c);
    const uint64_t came = now(c);
    const enum next todo = go_on(c, collation, &rc);
    c->asked_at = came ? now(c) : 0;
    c->here += c->asked_at - came;
    raise_if(rc);
    if (todo != AT_END) return Val_int(todo);
    uint32_t n;
    groups *const *all = groups_of_all(c, &n);
    c->is_at_end = 1;
    if (!begin_tour(&c->tour, all, n, 1, &c->all)) caml_raise_out_of_memory();
  }
  if (c->ordered && !pass_over(c->ordered)) return Val_int(MORE);
  return Val_int(c->tour.left > 0 ? ODD_VALUES : AT_END);
}

/* of which something is asked */
static portion *portion_of(value v) {
  calculation *c = Calculation_val(v);
  return c->many ? portion_in_question(c->many) : who_asks(&c->portion);
}

value burrow_calculate_doubted(value v) { return list_doubted(portion_of(v)); }

value burrow_calculate_let_in(value v, value counts) {
  calculation *c = Calculation_val(v);
  let_in(portion_of(v), counts);
  is_answered(c);
  return Val_unit;
}

value burrow_calculate_odd(value v) {
  calculation *c = Calculation_val(v);
  uint32_t n;
  return c->is_at_end ? list_waiting(&c->tour, groups_of_all(c, &n)[0], c->folds) : list_odd(portion_of(v));
}

/* How many levels are above the one that asks, and which elements these are. */
value burrow_calculate_places(value v) {
  CAMLparam0();
  CAMLlocal1(places);
  const portion *p = portion_of(v);
  value all;
  long level = 0;
  for (const portion *q = p; q->above; q = q->above) level++;
  places = level > 0 ? list_places(p) : Val_emptylist;
  all = caml_alloc_small(2, 0);
  Field(all, 0) = Val_long(level);
  Field(all, 1) = places;
  CAMLreturn(all);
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

/* The rows whose place in the order only OCaml knows. */
value burrow_calculate_unsorted(value v) {
  calculation *c = Calculation_val(v);
  return list_documents(&c->portion, rows_in_question(c->ordered));
}

value burrow_calculate_sort(value v, value texts) {
  calculation *c = Calculation_val(v);
  raise_if(take_texts(c->ordered, c->portion.ready, c->portion.from, texts));
  return Val_unit;
}

/* One of the documents that OCaml is asked about has a mistake. If something comes before that, OCaml keeps it until it is told WRONG. */
value burrow_calculate_ends_before(value v, value number) {
  const calculation *c = Calculation_val(v);
  if (!c->is_at_end) end_before(portion_of(v), (uint32_t)Long_val(number));
  return Val_bool(!c->is_at_end);
}

/* of a time series */
value burrow_calculate_opened(value v) {
  const calculation *c = Calculation_val(v);
  return Val_long(c->many ? so_many_buckets_of_all(c->many) : so_many_buckets(&c->portion));
}

value burrow_calculate_arrived(value v, value level, value through) {
  const calculation *c = Calculation_val(v);
  const inquiry *q = first_level(c);
  const uint32_t gates = (uint32_t)Long_val(through) + (Long_val(level) == 0 ? q->n_own : 0);
  for (long left = Long_val(level); left > 0; left--) {
    const inquiry *next = &c->asked;
    while (next->above != q) next = next->above;
    q = next;
  }
  return Val_long(c->many ? so_many_through_all(c->many, q, gates) : so_many_through(&c->portion, q, gates));
}

value burrow_calculate_count(value v) {
  const calculation *c = Calculation_val(v);
  uint32_t n;
  size_t count = c->ordered ? so_many_rows(c->ordered) : 0;
  groups *const *all = groups_of_all(c, &n);
  while (n > 0) count += so_many_groups(all[--n]);
  return Val_long(count);
}

/* the next of the documents that are its rows, which lie in the collection */
static value next_rows_of(calculation *c, int only_keys, long most) {
  bytes kept[GIVEN];
  item found[GIVEN];
  uint32_t n = 0;
  while (n < GIVEN && n < most && (kept[n] = next_kept(c->ordered))) n++;
  raise_if(stored_documents(c->portion.from, kept, n, only_keys, found));
  return raw_list(found, n);
}

/* The next ones that the groups become, or those; none at the end. */
value burrow_calculate_documents(value v, value only_keys, value most) {
  calculation *c = Calculation_val(v);
  if (c->ordered && !c->are_groups) return next_rows_of(c, Bool_val(only_keys), Long_val(most));
  grouped *of = c->found ? c->found : found_by(c, 0, 0);
  item found[GIVEN];
  uint32_t n;
  const int is_long = have_arrays(of);
  if (is_long) caml_enter_blocking_section();
  const int rc = next_written(of, found, &n);
  if (is_long) caml_leave_blocking_section();
  raise_if(rc);
  return raw_list(found, n);
}
