/* A Calculation.t: batch after batch from its source, the rows that count, and the groups that they come to. What it asks is copied out of the heap when it
   begins. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <errno.h>

#include "arena.h"
#include "collate.h"
#include "condition.h"
#include "gather.h"
#include "group.h"
#include "held.h"
#include "outside.h"
#include "scan.h"

/* the parts of a Calculation.t, and of a Collation.t */
enum { FIELDS, DECIDING, TEST, BY, FOLDS, ELEMENTS };
enum { LETTERS = 2, COLLATION = 3 };

/* documents that OCaml has found, or those that a scan does */
typedef struct {
  source source;
  gathering *gathering;
  scan *scan;
  item *given;
  uint32_t at, count, room;
  int passing;
  uint64_t first, sure[WORDS];
} documents;

/* what is to be done next, with all rows of the batch or with those from [done] on */
enum stage { READ, DECIDE, FILL, GROUP, OVER };

typedef struct {
  arena *asked;
  const condition *condition; /* or NULL: every row counts */
  value letters;              /* of the collation, or 0: good for the call that has set it */
  value *of_test;             /* and where the test has them */
  value elements;             /* a path, or 0, and its field */
  int of_elements;
  documents own;
  source *from;               /* that, or one that somebody else has */
  item *found;                /* the documents of a batch, ROWS of them, if somebody asks for them who has none */
  int whole;                  /* there are folds of them */
  groups *groups;
  uint32_t folds;             /* and fields to group by */
  int64_t times;
  enum stage stage;
  batch now;
  uint32_t done, at_once;
  size_t in_row;              /* what is done of a row with many elements, see values_in_part */
  slot *values;               /* ROWS of them, once there are such rows */
  uint32_t n_values;
  enum outcome of_values;
  uint64_t chosen[WORDS], doubted[WORDS];
  size_t arrived;
} calculation;

#define Calculation_val(v) ((calculation *)Nativeint_val(v))

/* ---- documents ------------------------------------------------------------------------------------------- */

static int next_batch(source *s, batch *b) {
  documents *d = (documents *)s;
  const item *next;
  uint32_t n = 0;
  if (d->scan) {
    const items *found;
    const int rc = next_documents(d->scan, GATHERED, &found);
    if (rc) return rc;
    next = found->items;
    n = found->count;
  } else {
    if (d->at == d->count) return MDB_NOTFOUND;
    next = d->given + d->at;
    for (size_t size = 0; n < GATHERED && d->at < d->count && size < BYTES; n++) size += d->given[d->at++].document.mv_size;
  }
  if (!gather_rows(d->gathering, next, n, b)) return ENOMEM;
  memset(d->sure, 0, sizeof d->sure);
  for (uint32_t i = 0; i < n; i++) if (next[i].sure) set_bit(d->sure, i);
  b->passing = d->passing;
  b->first = d->first;
  b->chosen = NULL;
  b->sure = d->sure;
  d->first += n;
  return MDB_SUCCESS;
}

static int fill_batch(source *s, batch *b) { return gather_others(((documents *)s)->gathering, b) ? MDB_SUCCESS : ENOMEM; }

/* ---- one batch --------------------------------------------------------------------------------------------- */

/* the documents of these rows, each in its place, from the batch or from its source */
static int find_documents(calculation *c, const uint64_t *rows) {
  if (!c->found && !(c->found = malloc(ROWS * sizeof(item)))) return ENOMEM;
  for_each_row(row, rows, c->now.rows) {
    if (c->now.documents) { c->found[row] = c->now.documents[row]; continue; }
    const int rc = c->from->document(c->from, row, &c->found[row]);
    if (rc != MDB_SUCCESS) return rc;
  }
  return MDB_SUCCESS;
}

/* the rows from [done] on, so many at most, of those that have a bit */
static void window(const calculation *c, uint32_t some, const uint64_t *of, uint64_t *rows) {
  const uint32_t from = c->done, to = from + some;
  for (uint32_t w = 0; w < words(c->now.rows); w++) {
    const uint32_t first = 64 * w;
    uint64_t in = to <= first || from >= first + 64 ? 0 : ~0ull;
    if (in && from > first) in &= ~0ull << (from - first);
    if (in && to < first + 64) in &= (1ull << (to - first)) - 1;
    rows[w] = of[w] & in;
  }
}

/* A condition can be much work, and it is that for all rows of a window until OCaml can go on again. So the next one is smaller, and if it was too much
   for one it begins anew. */
static size_t decide(calculation *c) {
  uint64_t open[WORDS], passed[WORDS], maybe[WORDS];
  size_t work = 0;
  const uint32_t left = c->now.rows - c->done, some = c->at_once < left ? c->at_once : left;
  window(c, some, c->chosen, open);
  for (uint32_t w = 0; w < words(c->now.rows); w++) if (c->now.sure) open[w] &= ~c->now.sure[w];
  ask_rows(c->condition, c->now.fields, c->now.rows, open, passed, maybe, &work);
  if (work > TOO_MUCH / 2) c->at_once = some / 8 + 1;
  else if (c->at_once < ROWS) c->at_once *= 2;
  if (work > TOO_MUCH && some > 1) return work;
  for (uint32_t w = 0; w < words(c->now.rows); w++) {
    c->chosen[w] &= ~open[w] | passed[w];
    c->doubted[w] |= maybe[w];
  }
  c->done += some;
  return work;
}

/* These rows of a batch with one field, in which the values of a distinct are. */
static enum outcome group_these(calculation *c, const vector *v, const uint64_t *rows, uint32_t n) {
  const batch b = { .rows = n, .passing = c->now.passing, .fields = v };
  return group_rows(c->groups, &b, rows, 1, c->letters);
}

static enum outcome group_values(calculation *c) {
  const vector v = { .form = SLOTS, .slots = c->values };
  const uint32_t n = c->n_values;
  uint64_t all[WORDS];
  set_all(all, n);
  c->n_values = 0;
  return group_these(c, &v, all, n);
}

static int visit(void *context, raw v) {
  calculation *c = context;
  if (v.type == ABSENT || v.type == EMPTY) return 1;
  c->values[c->n_values++] = as_slot(v);
  return c->n_values < ROWS || (c->of_values = group_values(c)) == DONE;
}

/* All values that the rows have, in their order. Mostly each has one. But some can have an array with up to a million of them, and then all values become rows
   of batches of their own. */
static enum outcome group_elements(calculation *c) {
  const vector *v = &c->now.fields[c->of_elements];
  size_t size = 0;
  if (c->done == 0 && !c->in_row) {
    const uint64_t types = types_in(v, c->chosen, c->now.rows);
    if (!(types & (ONE_TYPE(ARRAY) | ONE_TYPE(INSIDE) | ONE_TYPE(ODD)))) {
      uint64_t rows[WORDS], here = ~ONE_TYPE(ABSENT);
      for (uint32_t w = 0; w < words(c->now.rows); w++) {
        slot made[64];
        rows[w] = types & ~here && c->chosen[w] ? c->chosen[w] & of_types(here, word_of(v, w, c->chosen[w], made), rows_in(w, c->now.rows)) : c->chosen[w];
      }
      c->done = c->now.rows;
      return group_these(c, v, rows, c->now.rows);
    }
  }
  if (!c->values && !(c->values = malloc(ROWS * sizeof(slot)))) return NO_MEMORY;
  c->of_values = DONE;
  for (; c->done < c->now.rows && size < PART; c->done++) {
    if (!has_bit(c->chosen, c->done)) continue;
    const slot s = slot_at(v, c->done);
    uint8_t room[8];
    value path = 0;
    if (s.type == ODD) return NOT_KNOWN;
    if (s.type == INSIDE) {
      path = c->elements;
      for (uint32_t names = s.names; names > 0; names--) path = rest_of(path);
    }
    if (s.type != INSIDE && s.type != ARRAY) { if (!visit(c, as_raw(&s, room))) return c->of_values; continue; }
    if (!values_in_part(path, (raw){ s.at, s.size, ARRAY }, &c->in_row, visit, c)) return c->of_values == DONE ? NOT_KNOWN : c->of_values;
    if (c->in_row) break;
    size += s.size;
  }
  return c->n_values ? group_values(c) : DONE;
}

static enum outcome group_some(calculation *c) {
  uint64_t rows[WORDS];
  if (c->elements) return group_elements(c);
  const size_t each = (c->now.size / c->now.rows + 1) * (c->folds + 1), most = 4 * (size_t)BYTES / each + 1;
  const uint32_t left = c->now.rows - c->done, some = most < left ? (uint32_t)most : left;
  window(c, some, c->chosen, rows);
  c->done += some;
  return group_rows(c->groups, &c->now, rows, c->times, c->letters);
}

/* ---- the whole ----------------------------------------------------------------------------------------------- */

/* for OCaml: all is done, there is more to do, it is to say which of the doubted documents count, or it has to do it all */
enum { AT_END, MORE, IN_DOUBT, GIVEN_UP };

static int go_on(calculation *c, int *rc) {
  source *from = c->from;
  size_t steps = 0;
  while (steps < STEPS) switch (c->stage) {
    case READ:
      *rc = from->next(from, &c->now);
      if (*rc == MDB_NOTFOUND) { *rc = MDB_SUCCESS; c->stage = OVER; break; }
      if (*rc != MDB_SUCCESS) return GIVEN_UP;
      steps += c->now.rows + c->now.size / (BYTES / STEPS) + 1;
      if (c->now.rows == 0) break;
      if (c->now.chosen) memcpy(c->chosen, c->now.chosen, words(c->now.rows) * 8);
      else set_all(c->chosen, c->now.rows);
      memset(c->doubted, 0, sizeof c->doubted);
      c->done = 0;
      c->stage = c->condition ? DECIDE : FILL;
      break;
    case DECIDE:
      steps += decide(c) / A_STEP;
      if (c->done < c->now.rows) break;
      c->stage = FILL;
      if (count_bits(c->doubted, c->now.rows) > 0) return IN_DOUBT;
      break;
    case FILL:
      c->now.chosen = c->chosen;
      c->arrived += count_bits(c->chosen, c->now.rows);
      if (from->fill && (*rc = from->fill(from, &c->now)) != MDB_SUCCESS) return GIVEN_UP;
      if (c->whole && !c->now.documents) {
        if ((*rc = find_documents(c, c->chosen)) != MDB_SUCCESS) return GIVEN_UP;
        c->now.documents = c->found;
      }
      c->done = 0;
      c->in_row = 0;
      c->stage = GROUP;
      break;
    case GROUP: {
      const enum outcome o = group_some(c);
      if (o != DONE) { if (o == NO_MEMORY) *rc = ENOMEM; return GIVEN_UP; }
      steps += c->now.rows / 4;
      if (c->in_row) return MORE;
      if (c->done == c->now.rows) c->stage = READ;
      break;
    }
    case OVER: return AT_END;
  }
  return MORE;
}

/* ---- for OCaml ----------------------------------------------------------------------------------------------- */

static void forget_calculation(calculation *c) {
  free(c->own.given);
  free(c->found);
  free(c->values);
  forget_groups(c->groups);
  forget(c->asked);
  free(c);
}

static int begin(calculation *c, value asked, value collation) {
  /* the letters are looked at where OCaml has them, for it finds out about more of them meanwhile */
  value *known = NULL, *by = NULL;
  if (Is_some(collation)) {
    if (!(known = allot(&c->asked, (COLLATION + 1) * sizeof(value)))) return 0;
    known[0] = (value)Caml_out_of_heap_header(COLLATION, 0);
    by = known + 1;
    for (int i = 0; i < COLLATION; i++) by[i] = Val_unit;
    c->of_test = &by[LETTERS];
  }
  asked = outside(asked, Is_some(collation) ? Some_val(collation) : 0, (value)by, &c->asked);
  if (!asked) return 0;
  const value fields = Field(asked, FIELDS), keys = Field(asked, BY), folds = Field(asked, FOLDS);
  const uint32_t n_by = (uint32_t)Wosize_val(keys), n_folds = (uint32_t)Wosize_val(folds);
  int *by_fields = allot(&c->asked, n_by * sizeof(int) + 1);
  fold *all = allot(&c->asked, n_folds * sizeof(fold) + 1);
  if (!by_fields || !all) return 0;
  for (uint32_t i = 0; i < n_by; i++) by_fields[i] = Int_val(Field(keys, i));
  for (uint32_t i = 0; i < n_folds; i++) {
    all[i] = (fold){ Int_val(Field(Field(folds, i), 0)), Int_val(Field(Field(folds, i), 1)) };
    c->whole |= all[i].field == WHOLE;
  }
  c->folds = n_by + n_folds;
  if (Is_some(Field(asked, ELEMENTS))) {
    c->elements = Some_val(Field(asked, ELEMENTS));
    c->of_elements = by_fields[0];
    by_fields[0] = 0; /* see group_these */
  }
  if (Is_some(Field(asked, TEST)) && !(c->condition = condition_of(Some_val(Field(asked, TEST)), &c->asked))) return 0;
  c->own.source = (source){ next_batch, fill_batch, NULL };
  c->own.gathering = gathering_of(fields, Int_val(Field(asked, DECIDING)), &c->asked);
  c->groups = groups_of(by_fields, n_by, all, n_folds);
  return c->own.gathering && c->groups;
}

value burrow_calculate_begin(value asked, value collation) {
  calculation *c = calloc(1, sizeof(calculation));
  if (!c) caml_raise_out_of_memory();
  c->stage = OVER;
  c->at_once = ROWS;
  if (!begin(c, asked, collation)) { forget_calculation(c); caml_raise_out_of_memory(); }
  return caml_copy_nativeint((intnat)c);
}

value burrow_calculate_close(value v) { forget_calculation(Calculation_val(v)); return Val_unit; }

static void begin_with(calculation *c, source *from, int64_t times) {
  c->from = from;
  c->times = times;
  c->stage = READ;
}

/* What comes next: all documents that a scan leads to, or the rows of somebody else, or the documents of a list. */
value burrow_calculate_follow(value v, value scan) {
  calculation *c = Calculation_val(v);
  c->own.scan = scan_of(scan);
  c->own.passing = 0;
  begin_with(c, &c->own.source, 1);
  return Val_unit;
}

value burrow_calculate_read(value v, value from) { begin_with(Calculation_val(v), Source_val(from), 1); return Val_unit; }

value burrow_calculate_give(value v, value times, value passing, value raws) {
  calculation *c = Calculation_val(v);
  documents *d = &c->own;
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
  begin_with(c, &d->source, Long_val(times));
  return Val_unit;
}

value burrow_calculate_go_on(value v, value collation) {
  calculation *c = Calculation_val(v);
  int rc = MDB_SUCCESS;
  c->letters = letters_of(collation);
  if (c->of_test) *c->of_test = c->letters;
  const int state = go_on(c, &rc);
  if (rc == ENOMEM) caml_raise_out_of_memory();
  check(rc);
  return Val_int(state);
}

/* the documents that are in doubt, and that the one with this number among them counts */
value burrow_calculate_doubted(value v) {
  calculation *c = Calculation_val(v);
  uint32_t n = 0;
  const int rc = find_documents(c, c->doubted);
  if (rc == ENOMEM) caml_raise_out_of_memory();
  check(rc);
  for_each_row(row, c->doubted, c->now.rows) c->found[n++] = c->found[row];
  return raw_list(c->found, n);
}

value burrow_calculate_let_in(value v, value number) {
  calculation *c = Calculation_val(v);
  intnat left = Long_val(number);
  for_each_row(row, c->doubted, c->now.rows) if (left-- == 0) { set_bit(c->chosen, row); return Val_unit; }
  return Val_unit;
}

value burrow_calculate_arrived(value v) { return Val_long(Calculation_val(v)->arrived); }
value burrow_calculate_next(value v) { return next_groups(Calculation_val(v)->groups); }
