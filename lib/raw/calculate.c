/* A Calculation.t: batch after batch from its source, the rows that count, and the groups that they come to. What it asks is copied out of the heap when it
   begins. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <errno.h>

#include "arena.h"
#include "buffer.h"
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

/* What is to be done next, with all rows of the batch or with those from [done] on. LOOK: for values that only OCaml knows. UNWIND: the next values of a distinct,
   of which a row can have many. */
enum stage { READ, DECIDE, FILL, LOOK, UNWIND, GROUP, OVER };

/* What the groups need to know of a field: its values, and also what it is where there is an array on the way. */
enum { VALUES = 1, OF_ARRAYS = 2 };

/* For a distinct: each value at the path is a row, and so many of them are [grouped]. */
typedef struct {
  value path;
  int field;
  trail *trail; /* through the arrays of row [done] if [is_open] */
  int is_open;
  slot *slots; /* ROWS of them, once a row has more than one */
  vector values;
  batch rows;
  uint32_t grouped;
  uint64_t all[WORDS];
} each;

/* The rows of a field of which only OCaml knows what they have there. */
typedef struct { uint32_t field; uint64_t rows[WORDS]; } odd_ones;

typedef struct {
  arena *asked;
  const condition *condition; /* or NULL: every row counts */
  value letters;              /* of the collation, or 0: good for the call that has set it */
  value *of_test;             /* and where the test has them */
  uint32_t fields;
  value *paths;
  uint8_t *needs;             /* of each field */
  documents own;
  source *from;               /* that, or one that somebody else has */
  item *found;                /* the documents of a batch, ROWS of them, if somebody asks for them who has none */
  int whole;                  /* there are folds of them */
  groups *groups;
  each *each;                 /* or NULL */
  int64_t times;
  enum stage stage;
  batch now;
  uint32_t done, at_once, together; /* so many rows are decided at once at most, and grouped */
  uint64_t chosen[WORDS], doubted[WORDS];
  size_t arrived;
  int is_known;               /* OCaml has said all of the batch that only it knows */
  odd_ones *odd;              /* that of each field that has some, */
  uint32_t n_odd;
  uint64_t asking[WORDS];     /* and the rows of which it is asked */
  vector *vectors;            /* those of the batch, with [slots] of fields of which OCaml has said something */
  slot **slots;
  arena *made;                /* what these have, for this batch */
  buffer room;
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

/* The documents of these rows, each in its place, from the batch or from its source. Once they have [most] bytes the others leave the rows. */
static int find_documents(calculation *c, uint64_t *rows, size_t most) {
  size_t size = 0;
  if (!c->found && !(c->found = malloc(ROWS * sizeof(item)))) return ENOMEM;
  for_each_row(row, rows, c->now.rows) {
    if (size >= most) { rows[row / 64] &= ~(1ull << row % 64); continue; }
    if (c->now.documents) c->found[row] = c->now.documents[row];
    else {
      const int rc = c->from->document(c->from, row, &c->found[row]);
      if (rc != MDB_SUCCESS) return rc;
    }
    size += c->found[row].document.mv_size;
  }
  return MDB_SUCCESS;
}

/* Those of the rows, one after the other. */
static value list_of_documents(calculation *c, uint64_t *rows, size_t most) {
  uint32_t n = 0;
  const int rc = find_documents(c, rows, most);
  if (rc == ENOMEM) caml_raise_out_of_memory();
  check(rc);
  for_each_row(row, rows, c->now.rows) c->found[n++] = c->found[row];
  return raw_list(c->found, n);
}

/* some of these [n] rows, from this one on, of those that have a bit */
static void window(uint32_t from, uint32_t some, uint32_t n, const uint64_t *of, uint64_t *rows) {
  const uint32_t to = from + some;
  for (uint32_t w = 0; w < words(n); w++) {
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
  window(c->done, some, c->now.rows, c->chosen, open);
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

/* ---- what only OCaml knows ------------------------------------------------------------------------------------ */

static const slot nothing = { .type = ABSENT, .at = (bytes) "" };

/* The slots of a field in which something else can be put than its source has there, for as long as the batch is there. NULL without memory. */
static slot *own_slots(calculation *c, uint32_t field) {
  if (!c->slots) {
    const size_t size = c->fields * sizeof(slot *);
    if (!(c->vectors = allot(&c->asked, c->fields * sizeof(vector))) || !(c->slots = allot(&c->asked, size))) return NULL;
    memset(c->slots, 0, size);
  }
  if (!c->slots[field] && !(c->slots[field] = allot(&c->asked, ROWS * sizeof(slot)))) return NULL;
  if (c->now.fields != c->vectors) c->now.fields = memcpy(c->vectors, c->now.fields, c->fields * sizeof(vector));
  vector *v = &c->vectors[field];
  slot *own = c->slots[field];
  if (v->slots == own) return own;
  for_each_row(row, c->chosen, c->now.rows) own[row] = slot_at(v, row);
  *v = (vector){ .form = SLOTS, .passing = 1, .slots = own };
  return own;
}

/* Where there is an array on the way to a field, that has one with all that is in it at the rest of the path. PAUSE: there are more of them. */
static enum outcome make_arrays(calculation *c, uint32_t field, size_t *work) {
  slot *own = own_slots(c, field);
  if (!own) return NO_MEMORY;
  for_each_row(row, c->chosen, c->now.rows) {
    slot *s = &own[row];
    value path = c->paths[field];
    if (s->type != INSIDE) continue;
    if (*work > BYTES) return PAUSE;
    *work += s->size;
    for (uint32_t names = s->names; names > 0; names--) path = rest_of(path);
    c->room.size = 0;
    if (!more(&c->room, s->size)) return NO_MEMORY;
    const uint32_t size = values_inside(path, (raw){ s->at, s->size, ARRAY }, c->room.at);
    const uint8_t *at = size ? keep(&c->made, c->room.at, size) : nothing.at;
    if (!at) return NO_MEMORY;
    *s = (slot){ .type = size ? ARRAY : ODD, .size = size, .at = at };
  }
  return DONE;
}

/* What only OCaml knows, of all fields at once, for it is slow to read a document and is to do it once. */
static enum outcome look(calculation *c) {
  const uint32_t n = c->now.rows;
  size_t work = 0;
  c->n_odd = 0;
  memset(c->asking, 0, sizeof c->asking);
  for (uint32_t i = 0; i < c->fields; i++) {
    uint64_t any = 0, types = c->needs[i] ? types_in(&c->now.fields[i], c->chosen, n) : 0;
    if (c->needs[i] & OF_ARRAYS && types & ONE_TYPE(INSIDE)) {
      const enum outcome o = make_arrays(c, i, &work);
      if (o != DONE) return o;
      types = types_in(&c->now.fields[i], c->chosen, n);
    }
    if (!(types & ONE_TYPE(ODD))) continue;
    if (!c->odd && !(c->odd = allot(&c->asked, c->fields * sizeof(odd_ones)))) return NO_MEMORY;
    odd_ones *o = &c->odd[c->n_odd];
    for (uint32_t w = 0; w < words(n); w++) {
      slot made[64];
      o->rows[w] = c->chosen[w] ? c->chosen[w] & of_types(ONE_TYPE(ODD), word_of(&c->now.fields[i], w, c->chosen[w], made), rows_in(w, n)) : 0;
      c->asking[w] |= o->rows[w];
      any |= o->rows[w];
    }
    if (!any) continue;
    o->field = i;
    c->n_odd++;
  }
  return c->n_odd > 0 ? ASKS : DONE;
}

static int have_the_same_odd(const calculation *c, uint32_t a, uint32_t b) {
  for (uint32_t i = 0; i < c->n_odd; i++) if (has_bit(c->odd[i].rows, a) != has_bit(c->odd[i].rows, b)) return 0;
  return 1;
}

/* ---- the values of a distinct ----------------------------------------------------------------------------------- */

/* Mostly each row has one value, and then they are it already, but for the rows that have none. */
static void begin_each(calculation *c) {
  each *e = c->each;
  const vector *v = &c->now.fields[e->field];
  const uint64_t types = types_in(v, c->chosen, c->now.rows);
  e->rows = (batch){ .rows = 0 };
  e->grouped = 0;
  e->is_open = 0;
  if (types & (ONE_TYPE(ARRAY) | ONE_TYPE(INSIDE))) return;
  for (uint32_t w = 0; w < words(c->now.rows); w++) {
    slot made[64];
    e->all[w] = c->chosen[w];
    if (types & ONE_TYPE(ABSENT) && e->all[w]) e->all[w] &= ~of_types(ONE_TYPE(ABSENT), word_of(v, w, e->all[w], made), rows_in(w, c->now.rows));
  }
  e->rows = (batch){ .rows = c->now.rows, .passing = c->now.passing, .fields = v };
  c->done = c->now.rows;
}

/* The next ones, as many as there is room for. ASKS: only OCaml knows what is in row [done]. */
static enum outcome next_ones(calculation *c) {
  each *e = c->each;
  uint32_t n = 0;
  if (!e->slots && !(e->slots = allot(&c->asked, ROWS * sizeof(slot)))) return NO_MEMORY;
  for (uint32_t steps = 0; steps < STEPS && n < ROWS && c->done < c->now.rows; steps++) {
    raw v;
    if (!e->is_open) {
      const slot s = has_bit(c->chosen, c->done) ? slot_at(&c->now.fields[e->field], c->done) : nothing;
      value path = 0;
      if (s.type == ODD) { if (n > 0) break; return ASKS; }
      if (s.type != INSIDE && s.type != ARRAY) {
        if (s.type != ABSENT) e->slots[n++] = s;
        c->done++;
        continue;
      }
      if (s.type == INSIDE) {
        path = e->path;
        for (uint32_t names = s.names; names > 0; names--) path = rest_of(path);
      }
      begin_trail(e->trail, path, (raw){ s.at, s.size, ARRAY });
      e->is_open = 1;
    }
    const int found = next_value(e->trail, &v);
    if (found == FOUND) {
      if (v.type != ABSENT) e->slots[n++] = as_slot(v);
      continue;
    }
    e->is_open = 0;
    if (found == END) { c->done++; continue; }
    slot *own = own_slots(c, (uint32_t)e->field);
    if (!own) return NO_MEMORY;
    own[c->done].type = ODD;
  }
  e->values = (vector){ .form = SLOTS, .passing = c->now.fields[e->field].passing, .slots = e->slots };
  e->rows = (batch){ .rows = n, .passing = c->now.passing, .fields = &e->values };
  e->grouped = 0;
  set_all(e->all, n);
  return DONE;
}

/* ---- the groups --------------------------------------------------------------------------------------------------- */

/* The next rows of a batch from [*done] on. */
static enum outcome group_some(calculation *c, const batch *b, const uint64_t *chosen, uint32_t *done) {
  uint64_t rows[WORDS];
  const uint32_t left = b->rows - *done, some = c->together < left ? c->together : left;
  window(*done, some, b->rows, chosen, rows);
  const enum outcome o = group_rows(c->groups, b, rows, c->times, c->letters);
  if (o == DONE) *done += some;
  if (o == TOO_LARGE) c->together = some / 2;
  return o;
}

/* ---- the whole ----------------------------------------------------------------------------------------------- */

/* For OCaml: all is done, there is more to do, or it is to say which of the doubted documents count, what the odd rows have, or what the keys of some values are.
   Or the keys of one row are larger than any document. */
enum { AT_END, MORE, IN_DOUBT, ODD_VALUES, UNWRITTEN, TOO_MUCH_FOR_ONE };

static int go_on(calculation *c, int *rc) {
  source *from = c->from;
  size_t steps = 0;
  while (steps < STEPS) switch (c->stage) {
    case READ:
      forget(c->made);
      c->made = NULL;
      *rc = from->next(from, &c->now);
      if (*rc == MDB_NOTFOUND) { *rc = MDB_SUCCESS; c->stage = OVER; break; }
      if (*rc != MDB_SUCCESS) return MORE;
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
      if (from->fill && (*rc = from->fill(from, &c->now)) != MDB_SUCCESS) return MORE;
      c->done = 0;
      c->is_known = c->now.plain;
      if (c->together < ROWS) c->together += c->together / 4 + 1;
      c->stage = LOOK;
      break;
    case LOOK:
      if (!c->is_known) switch (look(c)) {
        case ASKS: return ODD_VALUES;
        case NO_MEMORY: *rc = ENOMEM; return MORE;
        case PAUSE: return MORE;
        default: break;
      }
      if (c->whole && !c->now.documents) {
        if ((*rc = find_documents(c, c->chosen, SIZE_MAX)) != MDB_SUCCESS) return MORE;
        c->now.documents = c->found;
      }
      if (c->each) begin_each(c);
      c->stage = c->done < c->now.rows && c->each ? UNWIND : GROUP;
      break;
    case UNWIND: {
      const enum outcome o = next_ones(c);
      steps += ROWS / 4;
      if (o == NO_MEMORY) { *rc = ENOMEM; return MORE; }
      if (o == ASKS) { c->is_known = 0; c->stage = LOOK; }
      else if (c->each->rows.rows > 0) c->stage = GROUP;
      else if (c->done == c->now.rows) c->stage = READ;
      break;
    }
    case GROUP: {
      each *e = c->each;
      const batch *b = e ? &e->rows : &c->now;
      uint32_t *done = e ? &e->grouped : &c->done;
      switch (group_some(c, b, e ? e->all : c->chosen, done)) {
        case DONE: break;
        case PAUSE: return MORE;
        case ASKS: return UNWRITTEN;
        case TOO_LARGE: return c->together > 0 ? MORE : TOO_MUCH_FOR_ONE;
        case NO_MEMORY: *rc = ENOMEM; return MORE;
      }
      steps += b->rows / 4;
      if (*done == b->rows) c->stage = !e || c->done == c->now.rows ? READ : UNWIND;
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
  forget_groups(c->groups);
  forget(c->made);
  free(c->room.at);
  forget(c->asked);
  free(c);
}

/* its values go to the groups by themselves, as the only field of their rows */
static each *each_of(calculation *c, value path, int *by) {
  each *e = allot(&c->asked, sizeof(each));
  if (!e) return NULL;
  *e = (each){ .path = path, .field = by[0], .trail = allot(&c->asked, size_of_trail(path)) };
  c->needs[by[0]] = VALUES;
  by[0] = 0;
  return e->trail ? e : NULL;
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
  c->fields = (uint32_t)Wosize_val(fields);
  c->paths = Op_val(fields);
  c->needs = allot(&c->asked, c->fields + 1);
  if (!by_fields || !all || !c->needs) return 0;
  memset(c->needs, 0, c->fields);
  for (uint32_t i = 0; i < n_by; i++) {
    by_fields[i] = Int_val(Field(keys, i));
    c->needs[by_fields[i]] = VALUES | OF_ARRAYS;
  }
  for (uint32_t i = 0; i < n_folds; i++) {
    all[i] = (fold){ Int_val(Field(Field(folds, i), 0)), Int_val(Field(Field(folds, i), 1)) };
    if (all[i].field == WHOLE) c->whole = 1;
    else c->needs[all[i].field] |= all[i].kind == TOTAL ? VALUES : VALUES | OF_ARRAYS;
  }
  if (Is_some(Field(asked, ELEMENTS)) && !(c->each = each_of(c, Some_val(Field(asked, ELEMENTS)), by_fields))) return 0;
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
  c->at_once = c->together = ROWS;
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
value burrow_calculate_doubted(value v) { calculation *c = Calculation_val(v); return list_of_documents(c, c->doubted, SIZE_MAX); }

value burrow_calculate_let_in(value v, value number) {
  calculation *c = Calculation_val(v);
  intnat left = Long_val(number);
  for_each_row(row, c->doubted, c->now.rows) if (left-- == 0) { set_bit(c->chosen, row); return Val_unit; }
  return Val_unit;
}

static value pair(value a, value b) {
  CAMLparam2(a, b);
  value p = caml_alloc_small(2, 0);
  Field(p, 0) = a;
  Field(p, 1) = b;
  CAMLreturn(p);
}

/* The documents of which only OCaml knows something, as many as can be read at once, and of each the numbers of the fields where that is: the same list if
   those are the same as in the next one. */
value burrow_calculate_odd(value v) {
  CAMLparam0();
  CAMLlocal3(documents, fields, of_one);
  calculation *c = Calculation_val(v);
  uint32_t rows[ROWS], n = 0;
  const uint32_t all = count_bits(c->asking, c->now.rows);
  documents = list_of_documents(c, c->asking, BYTES);
  fields = of_one = Val_emptylist;
  for_each_row(row, c->asking, c->now.rows) rows[n++] = row;
  c->is_known = n == all;
  for (uint32_t k = n; k-- > 0; fields = pair(of_one, fields)) {
    if (k + 1 < n && have_the_same_odd(c, rows[k], rows[k + 1])) continue;
    of_one = Val_emptylist;
    for (uint32_t i = c->n_odd; i-- > 0;) if (has_bit(c->odd[i].rows, rows[k])) of_one = pair(Val_long(c->odd[i].field), of_one);
  }
  CAMLreturn(pair(documents, fields));
}

/* What they have there, one after the other: the fields of these documents. One that has a name is no value. */
value burrow_calculate_known(value v, value written) {
  calculation *c = Calculation_val(v);
  rest r = inside((raw){ (bytes) "\5\0\0\0", 5, DOCUMENT });
  for (uint32_t i = 0; i < c->n_odd; i++) if (!own_slots(c, c->odd[i].field)) caml_raise_out_of_memory();
  for_each_row(row, c->asking, c->now.rows)
    for (uint32_t i = 0; i < c->n_odd; i++) {
      field f = { .name_size = 1 };
      if (!has_bit(c->odd[i].rows, row)) continue;
      while (next(&r, &f) != FOUND && Is_block(written)) {
        const size_t size = string_size(Field(written, 0));
        uint8_t *kept = allot(&c->made, size);
        if (!kept) caml_raise_out_of_memory();
        r = inside((raw){ memcpy(kept, String_val(Field(written, 0)), size), (uint32_t)size, DOCUMENT });
        written = Field(written, 1);
      }
      c->slots[c->odd[i].field][row] = f.name_size == 0 ? as_slot(f.value) : nothing;
    }
  return Val_unit;
}

value burrow_calculate_unwritten(value v) { return unwritten(Calculation_val(v)->groups); }

value burrow_calculate_write(value v, value keys) {
  if (!write_them(Calculation_val(v)->groups, keys)) caml_raise_out_of_memory();
  return Val_unit;
}

value burrow_calculate_arrived(value v) { return Val_long(Calculation_val(v)->arrived); }
value burrow_calculate_next(value v) { return next_groups(Calculation_val(v)->groups); }
