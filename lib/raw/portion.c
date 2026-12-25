#include "portion.h"

#include <caml/fail.h>
#include <errno.h>

#include "heap.h"
#include "told.h"

/* ---- documents ------------------------------------------------------------------------------------------- */

static int next_batch(source *s, batch *b) {
  documents *d = (documents *)s;
  if (d->buckets) {
    const int rc = next_measurements(d->buckets, b, d->made);
    /* documents of these are made, and go with the batch */
    b->passing = d->passing || d->makes;
    b->first = d->first;
    d->first += b->rows;
    if (rc != MDB_SUCCESS || b->rows > 0) return rc;
  }
  const item *next;
  uint32_t n = 0;
  if (d->scan) {
    const items *found = d->begun;
    const int rc = found ? MDB_SUCCESS : next_documents(d->scan, GATHERED, &found);
    d->begun = NULL;
    if (rc) return rc;
    next = found->items;
    n = found->count;
  } else {
    if (d->at == d->count) return MDB_NOTFOUND;
    next = d->given + d->at;
    for (size_t size = 0; n < GATHERED && d->at < d->count && size < BYTES; n++) size += d->given[d->at++].document.mv_size;
  }
  if (d->buckets) { begin_buckets(d->buckets, next, n); return MDB_SUCCESS; }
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

static int fill_batch(source *s, batch *b) {
  documents *d = (documents *)s;
  return d->buckets ? fill_measurements(d->buckets, b, d->made) : gather_others(d->gathering, b) ? MDB_SUCCESS : ENOMEM;
}

/* a batch has the others */
static int measurement_as_document(source *s, uint32_t row, item *to) { documents *d = (documents *)s; return find_measurement(d->buckets, row, to, d->made); }

/* ---- one batch --------------------------------------------------------------------------------------------- */

static void make_room_for(portion *p, uint32_t rows) {
  if (rows <= p->room_rows) return;
  p->room_rows = room_for(rows);
  p->found = p->listed = NULL;
  if (p->slots) memset(p->slots, 0, p->asked->n_fields * sizeof(slot *));
}

/* that of a row, from the batch or from its source */
static int find_document(const portion *p, uint32_t row, item *to) {
  for (; p->above; p = p->above) row = row_above(p->unwound, row);
  if (!p->now.documents) return p->from->document(p->from, row, to);
  *to = p->now.documents[row];
  return MDB_SUCCESS;
}

/* Those of all rows that count, for somebody who asks the batch for them. */
static int find_documents(portion *p) {
  if (!p->found && !(p->found = allot(p->all, p->room_rows * sizeof(item)))) return ENOMEM;
  for_each_row(row, p->chosen, p->now.rows) {
    const int rc = find_document(p, row, &p->found[row]);
    if (rc != MDB_SUCCESS) return rc;
  }
  p->now.documents = p->found;
  return MDB_SUCCESS;
}

/* Once they have [most] bytes only those of the last document follow: rows that are its elements are read with it. */
static value list_of_documents(portion *p, uint64_t *rows, size_t most) {
  const void *last = NULL;
  uint32_t n = 0;
  size_t size = 0;
  if (!p->listed && !(p->listed = allot(p->all, p->room_rows * sizeof(item)))) caml_raise_out_of_memory();
  for_each_row(row, rows, p->now.rows) {
    item *found = &p->listed[n];
    if (size >= most && !p->above) { rows[row / 64] &= ~(1ull << row % 64); continue; }
    const int rc = find_document(p, row, found);
    if (rc == ENOMEM) caml_raise_out_of_memory();
    check(rc);
    if (found->document.mv_data != last) {
      if (size >= most) { rows[row / 64] &= ~(1ull << row % 64); continue; }
      size += found->document.mv_size;
      last = found->document.mv_data;
    }
    n++;
  }
  return raw_list(p->listed, n);
}

/* A condition can be much work, and it is that for all rows of a window until OCaml can go on again. So the next one is smaller, and if it was too much
   for one it begins anew. */
static size_t decide(portion *p) {
  uint64_t open[WORDS], passed[WORDS], maybe[WORDS];
  size_t work = 0;
  const uint32_t left = p->now.rows - p->done, some = p->at_once < left ? p->at_once : left;
  some_rows(p->done, some, p->now.rows, p->chosen, open);
  for (uint32_t w = 0; w < words(p->now.rows); w++) if (p->now.sure) open[w] &= ~p->now.sure[w];
  ask_rows(p->asked->condition, p->now.fields, p->now.rows, open, passed, maybe, &work);
  if (work > TOO_MUCH / 2) p->at_once = some / 8 + 1;
  else if (p->at_once < ROWS) p->at_once *= 2;
  if (work > TOO_MUCH && some > 1) return work;
  for (uint32_t w = 0; w < words(p->now.rows); w++) {
    p->chosen[w] &= ~open[w] | passed[w];
    p->doubted[w] |= maybe[w];
  }
  p->done += some;
  return work;
}

/* ---- what only OCaml knows ------------------------------------------------------------------------------------ */

static const slot nothing = { .type = ABSENT, .at = (bytes) "" };

/* The vectors of the batch, in which something else can be put than its source has there, and behind them there is room for the computed ones. 0 without memory. */
static int own_vectors(portion *p) {
  const inquiry *q = p->asked;
  if (!p->slots) {
    if (!(p->vectors = allot(p->all, q->n_columns * sizeof(vector) + 1)) || !(p->slots = allot(p->all, q->n_fields * sizeof(slot *) + 1))) return 0;
    memset(p->slots, 0, q->n_fields * sizeof(slot *));
  }
  if (p->now.fields != p->vectors) {
    memcpy(p->vectors, p->now.fields, q->n_fields * sizeof(vector));
    p->now.fields = p->vectors;
  }
  return 1;
}

/* The same for the slots of one of them. NULL without memory. */
static slot *own_slots(portion *p, uint32_t field) {
  if (!own_vectors(p)) return NULL;
  vector *v = &p->vectors[field];
  /* those that are computed are nobody else's */
  if (field >= p->asked->n_fields) return (slot *)v->slots;
  if (!p->slots[field] && !(p->slots[field] = allot(p->all, p->room_rows * sizeof(slot)))) return NULL;
  slot *own = p->slots[field];
  if (v->slots == own) return own;
  for_each_row(row, p->chosen, p->now.rows) own[row] = slot_at(v, row);
  *v = (vector){ .form = SLOTS, .passing = 1, .slots = own };
  return own;
}

/* Where there is an array on the way to a field, that has one with all that is in it at the rest of the path. PAUSE: there are more of them. */
static enum outcome make_arrays(portion *p, uint32_t field, size_t *work) {
  slot *own = own_slots(p, field);
  if (!own) return NO_MEMORY;
  for_each_row(row, p->chosen, p->now.rows) {
    slot *s = &own[row];
    value path = Field(p->asked->fields, field);
    if (s->type != INSIDE) continue;
    if (*work > BYTES) return PAUSE;
    *work += s->size;
    for (uint32_t names = s->names; names > 0; names--) path = rest_of(path);
    p->room.size = 0;
    if (!more(&p->room, s->size)) return NO_MEMORY;
    const uint32_t size = values_inside(path, (raw){ s->at, s->size, ARRAY }, p->room.at);
    const uint8_t *at = size ? keep(&p->made, p->room.at, size) : nothing.at;
    if (!at) return NO_MEMORY;
    *s = (slot){ .type = size ? ARRAY : ODD, .size = size, .at = at };
  }
  return DONE;
}

/* Those of the rows that have an ODD value. */
static int find_odd(const vector *v, const uint64_t *rows, uint32_t n, uint64_t odd[WORDS]) {
  memset(odd, 0, WORDS * sizeof(uint64_t));
  return find_types(ONE_TYPE(ODD), v, rows, n, odd);
}

/* What only OCaml knows of these rows, in all columns from the first one until the last one at once, for it is slow to read a document and is to do it once. */
static enum outcome look(portion *p, uint32_t first, uint32_t last, const uint64_t *rows) {
  const uint32_t n = p->now.rows;
  size_t work = 0;
  p->n_odd = 0;
  memset(p->asking, 0, sizeof p->asking);
  for (uint32_t i = first; i < last; i++) {
    const uint8_t needs = p->asked->needs[i];
    uint64_t types = needs & VALUES ? types_in(&p->now.fields[i], rows, n) : 0;
    if (needs & OF_ARRAYS && types & ONE_TYPE(INSIDE)) {
      const enum outcome o = make_arrays(p, i, &work);
      if (o != DONE) return o;
      types = types_in(&p->now.fields[i], rows, n);
    }
    if (!(types & ONE_TYPE(ODD))) continue;
    if (!p->odd && !(p->odd = allot(p->all, p->asked->n_columns * sizeof(odd_ones)))) return NO_MEMORY;
    odd_ones *o = &p->odd[p->n_odd];
    if (!find_odd(&p->now.fields[i], rows, n, o->rows)) continue;
    for (uint32_t w = 0; w < words(n); w++) p->asking[w] |= o->rows[w];
    o->column = i;
    p->n_odd++;
  }
  return p->n_odd > 0 ? ASKS : DONE;
}

/* Rows for which a gate is not open count no more. But one that only OCaml knows comes first, whatever those behind it say. */
static void close_gates(portion *p) {
  const inquiry *q = p->asked;
  for (uint32_t w = 0; w < words(p->now.rows); w++) {
    const uint32_t n = rows_in(w, p->now.rows);
    uint64_t open = p->rows[w], doubted = 0;
    for (uint32_t i = 0; i < q->n_gates && open; i++) {
      const slot *v = p->vectors[q->n_fields + i].slots + 64 * w;
      const uint64_t odd = open & of_types(ONE_TYPE(ODD), v, n);
      uint64_t yes = 0;
      for_each_bit(k, open) yes |= (uint64_t)(v[k].type == BOOL && v[k].whole) << k;
      p->closed[i] += (size_t)__builtin_popcountll(open & ~yes & ~odd);
      doubted |= odd;
      open &= yes;
    }
    p->chosen[w] &= ~p->rows[w] | open | doubted;
    p->rows[w] = open | doubted;
  }
}

/* See OF_FIRSTS. */
static int leave_documents(portion *p, const uint64_t *rows) {
  const inquiry *q = p->asked;
  for (uint32_t i = q->n_fields; i < q->n_columns; i++) {
    uint64_t odd[WORDS];
    if (q->needs[i] != OF_FIRSTS || !find_odd(&p->vectors[i], rows, p->now.rows, odd)) continue;
    slot *own = own_slots(p, i);
    if (!own) return ENOMEM;
    for_each_row(row, odd, p->now.rows) {
      item found;
      const int rc = find_document(p, row, &found);
      if (rc != MDB_SUCCESS) return rc;
      const raw doc = document(&found);
      own[row] = (slot){ .type = ODD, .size = doc.size, .at = doc.at };
    }
  }
  return MDB_SUCCESS;
}

static int have_the_same_odd(const portion *p, uint32_t a, uint32_t b) {
  for (uint32_t i = 0; i < p->n_odd; i++) if (has_bit(p->odd[i].rows, a) != has_bit(p->odd[i].rows, b)) return 0;
  return 1;
}

/* ---- the values of a distinct ----------------------------------------------------------------------------------- */

/* Mostly each row has one value, and then they are it already, but for the rows that have none. */
static void begin_each(portion *p) {
  each *e = p->each;
  const vector *v = &p->now.fields[p->asked->element];
  const uint64_t types = types_in(v, p->chosen, p->now.rows);
  e->rows = (batch){ .rows = 0 };
  e->is_open = 0;
  if (types & (ONE_TYPE(ARRAY) | ONE_TYPE(INSIDE))) return;
  for (uint32_t w = 0; w < words(p->now.rows); w++) {
    slot made[64];
    e->all[w] = p->chosen[w];
    if (types & ONE_TYPE(ABSENT) && e->all[w]) e->all[w] &= ~of_types(ONE_TYPE(ABSENT), word_of(v, w, e->all[w], made), rows_in(w, p->now.rows));
  }
  e->rows = (batch){ .rows = p->now.rows, .passing = p->now.passing, .fields = v };
  p->done = p->now.rows;
}

/* The next ones, as many as there is room for. ASKS: only OCaml knows what is in row [done]. */
static enum outcome next_ones(portion *p) {
  each *e = p->each;
  uint32_t n = 0;
  if (!e->slots && !(e->slots = allot(p->all, ROWS * sizeof(slot)))) return NO_MEMORY;
  for (uint32_t steps = 0; steps < STEPS && n < ROWS && p->done < p->now.rows; steps++) {
    raw v;
    if (!e->is_open) {
      const slot s = has_bit(p->chosen, p->done) ? slot_at(&p->now.fields[p->asked->element], p->done) : nothing;
      value path = 0;
      if (s.type == ODD) { if (n > 0) break; return ASKS; }
      if (s.type != INSIDE && s.type != ARRAY) {
        if (s.type != ABSENT) e->slots[n++] = s;
        p->done++;
        continue;
      }
      if (s.type == INSIDE) {
        path = p->asked->elements;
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
    if (found == END) { p->done++; continue; }
    slot *own = own_slots(p, (uint32_t)p->asked->element);
    if (!own) return NO_MEMORY;
    own[p->done].type = ODD;
  }
  e->values = (vector){ .form = SLOTS, .passing = p->now.fields[p->asked->element].passing, .slots = e->slots };
  e->rows = (batch){ .rows = n, .passing = p->now.passing, .fields = &e->values };
  set_all(e->all, n);
  return DONE;
}

/* ---- what is computed ------------------------------------------------------------------------------------------------ */

static int begin_computing(portion *p) {
  const inquiry *q = p->asked;
  if (!own_vectors(p) || !compute_for(p->desk, &p->now, p->came, p->chosen, p->kept)) return 0;
  for (uint32_t i = q->n_fields; i < q->n_columns; i++) p->vectors[i] = *computed(p->desk, i - q->n_fields);
  return 1;
}

/* ---- from one stage to the next ------------------------------------------------------------------------------------- */

/* Of these nobody asks for more than whether they count. */
static void rows_count(portion *p, const uint64_t *rows) {
  if (p->counting) for_each_row(row, rows, p->now.rows) p->counting[p->now.first + row] = 1;
}

static enum stage after_rows(const portion *p) {
  return p->grouped < p->until ? KEYS : p->until < p->ready->rows ? COMPUTE : p->done < p->now.rows ? UNWIND : READ;
}

/* The rows of a batch are grouped, all or some at once, as far as they have all that is asked for. */
static enum stage begin_rows(portion *p, const batch *b, uint32_t until) {
  p->ready = b;
  p->grouped = 0;
  p->until = until;
  return after_rows(p);
}

/* Which rows count and what they have is known of all of them. */
static enum stage begin_known(portion *p) {
  if (p->each) begin_each(p);
  else p->done = p->now.rows;
  const batch *b = p->each ? &p->each->rows : &p->now;
  return begin_rows(p, b, b->rows);
}

void rows_are_grouped(portion *p) {
  p->grouped += p->some;
  p->stage = after_rows(p);
}

/* The next elements, for which other rows above can have to be brought on. TO_GROUP: there are some. */
static enum next next_of_unwound(portion *p, value letters, size_t *steps, int *rc) {
  p->above_asks = 0;
  for (;;) {
    if (!next_unwound(p->unwound, &p->now)) { *rc = ENOMEM; return MORE; }
    if (p->now.rows > 0) return TO_GROUP;
    if (p->above->stage == TAKE) rows_are_grouped(p->above);
    const enum next todo = bring_on(p->above, letters, steps, rc);
    if (todo != TO_GROUP) { p->above_asks = 1; return todo; }
    begin_unwound(p->unwound, p->above->ready, p->above->rows);
  }
}

enum next bring_on(portion *p, value letters, size_t *steps, int *rc) {
  source *from = p->from;
  while (*steps < STEPS) switch (p->stage) {
    case READ:
      if (p->is_wrong) return WRONG;
      if (p->kept) hand_over(&p->made, p->kept);
      forget(p->made);
      p->made = NULL;
      if (p->desk) end_computing(p->desk);
      if (p->above) {
        const enum next todo = next_of_unwound(p, letters, steps, rc);
        if (todo != TO_GROUP) return todo;
      } else *rc = from->next(from, &p->now);
      if (*rc == MDB_NOTFOUND) { *rc = MDB_SUCCESS; p->stage = OVER; break; }
      if (*rc != MDB_SUCCESS) return MORE;
      *steps += p->now.rows + p->now.size / (BYTES / STEPS) + 1;
      if (p->now.rows == 0) break;
      make_room_for(p, p->now.rows);
      if (p->now.chosen) memcpy(p->chosen, p->now.chosen, words(p->now.rows) * 8);
      else set_all(p->chosen, p->now.rows);
      memset(p->doubted, 0, sizeof p->doubted);
      p->done = 0;
      p->stage = p->asked->condition ? DECIDE : FILL;
      break;
    case DECIDE:
      *steps += decide(p) / A_STEP;
      if (p->done < p->now.rows) break;
      p->stage = FILL;
      if (count_bits(p->doubted, p->now.rows) > 0) return IN_DOUBT;
      break;
    case FILL:
      p->now.chosen = p->chosen;
      p->arrived += count_bits(p->chosen, p->now.rows);
      p->is_computed = !p->desk;
      if (p->asked->is_number && p->is_computed) { rows_count(p, p->chosen); p->stage = READ; break; }
      if (from && from->fill && (*rc = from->fill(from, &p->now)) != MDB_SUCCESS) return MORE;
      p->came = p->now.fields;
      p->is_known = p->now.plain;
      if (p->together < ROWS) p->together += p->together / 4 + 1;
      p->done = 0;
      p->stage = LOOK;
      break;
    case LOOK:
      if (!p->is_known) switch (look(p, 0, p->asked->n_fields, p->chosen)) {
        case ASKS: return ODD_VALUES;
        case NO_MEMORY: *rc = ENOMEM; return MORE;
        case PAUSE: return MORE;
        default: break;
      }
      if (p->asked->whole && !p->now.documents && (*rc = find_documents(p)) != MDB_SUCCESS) return MORE;
      if (p->is_computed) { p->stage = begin_known(p); break; }
      if (!begin_computing(p)) { *rc = ENOMEM; return MORE; }
      if (!p->each) p->done = p->now.rows;
      p->stage = begin_rows(p, &p->now, 0);
      break;
    case COMPUTE: {
      const enum outcome o = compute(p->desk, letters, &p->until, steps);
      if (o == NO_MEMORY) *rc = ENOMEM;
      if (o != DONE) return MORE;
      p->is_known = 0;
      p->stage = CHECK;
      break;
    }
    case CHECK:
      some_rows(p->grouped, p->until - p->grouped, p->now.rows, p->chosen, p->rows);
      if (p->asked->n_gates > 0) close_gates(p);
      if (!p->is_known) switch (look(p, p->asked->n_fields, p->asked->n_columns, p->rows)) {
        case ASKS: return ODD_VALUES;
        case NO_MEMORY: *rc = ENOMEM; return MORE;
        default: break;
      }
      if ((*rc = leave_documents(p, p->rows)) != MDB_SUCCESS) return MORE;
      p->is_computed = p->until == p->now.rows;
      if (p->asked->is_number) rows_count(p, p->rows);
      /* nothing else is done with them, or not before that is known of all */
      if (p->asked->is_number || p->each) p->grouped = p->until;
      p->stage = p->each && p->is_computed ? begin_known(p) : after_rows(p);
      break;
    case UNWIND: {
      const enum outcome o = next_ones(p);
      *steps += ROWS / 4;
      if (o == NO_MEMORY) { *rc = ENOMEM; return MORE; }
      if (o == ASKS) { p->is_known = 0; p->stage = LOOK; }
      else p->stage = begin_rows(p, &p->each->rows, p->each->rows.rows);
      break;
    }
    case KEYS: {
      const uint32_t left = p->until - p->grouped;
      p->some = p->together < left ? p->together : left;
      some_rows(p->grouped, p->some, p->ready->rows, p->each ? p->each->all : p->chosen, p->rows);
      if (count_bits(p->rows, p->ready->rows) == 0) { rows_are_grouped(p); break; }
      if (p->asked->is_above) { p->stage = TAKE; return TO_GROUP; }
      switch (make_keys(&p->keys, p->ready, p->rows, letters)) {
        case ASKS: return UNWRITTEN;
        case TOO_LARGE: p->together = p->some / 2; return p->together > 0 ? MORE : TOO_MUCH_FOR_ONE;
        case NO_MEMORY: *rc = ENOMEM; return MORE;
        default: break;
      }
      p->stage = TAKE;
      return TO_GROUP;
    }
    case TAKE: return TO_GROUP;
    case OVER: return AT_END;
  }
  return MORE;
}

/* ---- the whole ------------------------------------------------------------------------------------------------------- */

int begin_portion(portion *p, const inquiry *asked, arena **all) {
  p->asked = asked;
  p->all = all;
  p->at_once = p->together = ROWS;
  p->stage = OVER;
  p->keys = (keys){ .by = asked->by, .n_by = asked->n_by, .all = all };
  p->own.source = (source){ next_batch, fill_batch, NULL, NULL, 0 };
  if (asked->above) {
    if (!(p->above = allot(all, sizeof(portion)))) return 0;
    memset(p->above, 0, sizeof(portion));
    if (!begin_portion(p->above, asked->above, all) || !(p->unwound = unwound_of(&asked->unwinding, all))) return 0;
  } else if (asked->series) {
    if (!(p->own.buckets = buckets_of(asked->series, asked->fields, asked->deciding, all))) return 0;
    p->own.source.document = measurement_as_document;
    p->own.made = &p->made;
    p->own.makes = asked->whole;
    for (uint32_t i = asked->n_fields; i < asked->n_columns; i++) p->own.makes |= asked->needs[i] == OF_FIRSTS;
  } else if (!(p->own.gathering = gathering_of(asked->fields, asked->deciding, all))) return 0;
  if (asked->formula && !(p->desk = desk_of(asked->formula, all))) return 0;
  if (!(p->closed = allot(all, asked->n_gates * sizeof(size_t)))) return 0;
  memset(p->closed, 0, asked->n_gates * sizeof(size_t));
  if (!asked->elements) return 1;
  if (!(p->each = allot(all, sizeof(each)))) return 0;
  *p->each = (each){ .trail = allot(all, size_of_trail(asked->elements)) };
  return p->each->trail != NULL;
}

documents *documents_of(portion *p) { while (p->above) p = p->above; return &p->own; }

size_t so_many_buckets(const portion *p) {
  while (p->above) p = p->above;
  return p->own.buckets ? so_many_opened(p->own.buckets) : 0;
}

size_t so_many_through(const portion *p, const inquiry *level, uint32_t gates) {
  while (p && p->asked != level) p = p->above;
  if (!p || !p->closed) return 0;
  size_t n = p->arrived;
  for (uint32_t i = 0; i < gates; i++) n -= p->closed[i];
  return n;
}

void forget_portion(portion *p) {
  if (p->above) forget_portion(p->above);
  free(p->room.at);
  forget_made_keys(&p->keys);
  forget_desk(p->desk);
  forget(p->made);
}

void read_from(portion *p, source *from, arena **kept) {
  if (p->above) read_from(p->above, from, kept);
  p->from = p->above ? NULL : from;
  p->kept = kept;
  p->above_asks = 0;
  p->stage = READ;
  p->is_wrong = 0;
}

/* ---- what only OCaml says ---------------------------------------------------------------------------------------------- */

value list_documents(portion *p, uint64_t *rows) { return list_of_documents(p, rows, BYTES); }
value list_doubted(portion *p) { return list_of_documents(p, p->doubted, SIZE_MAX); }

void let_in(portion *p, value counts) {
  for_each_row(row, p->doubted, p->now.rows) {
    if (Bool_val(Field(counts, 0))) set_bit(p->chosen, row);
    counts = Field(counts, 1);
  }
}

value list_odd(portion *p) {
  CAMLparam0();
  CAMLlocal3(documents, fields, of_one);
  uint32_t rows[ROWS], n = 0;
  heap h;
  const uint32_t all = count_bits(p->asking, p->now.rows);
  documents = list_documents(p, p->asking);
  fields = of_one = Val_emptylist;
  for_each_row(row, p->asking, p->now.rows) rows[n++] = row;
  p->is_known = n == all;
  begin(&h, 3 * (size_t)n + 3);
  for (uint32_t k = n; k-- > 0; fields = cell(&h, of_one, fields, k)) {
    if (k + 1 < n && have_the_same_odd(p, rows[k], rows[k + 1])) continue;
    of_one = Val_emptylist;
    for (uint32_t i = p->n_odd; i-- > 0;) if (has_bit(p->odd[i].rows, rows[k])) of_one = cell(&h, Val_long(p->odd[i].column), of_one, k);
  }
  CAMLreturn(cell(&h, documents, fields, 0));
}

int take_known(portion *p, value written) {
  told t = { written, &p->made };
  for (uint32_t i = 0; i < p->n_odd; i++) if (!(p->odd[i].to = own_slots(p, p->odd[i].column))) return 0;
  for_each_row(row, p->asking, p->now.rows)
    for (uint32_t i = 0; i < p->n_odd; i++) if (has_bit(p->odd[i].rows, row) && !next_told(&t, &p->odd[i].to[row])) return 0;
  return 1;
}

value list_places(const portion *p) {
  CAMLparam0();
  CAMLlocal2(all, of_one);
  uint32_t rows[ROWS], n = 0;
  heap h;
  all = of_one = Val_emptylist;
  for_each_row(row, p->asking, p->now.rows) rows[n++] = row;
  begin(&h, 6 * (size_t)n);
  while (n-- > 0) {
    uint32_t numbers[LEVELS], row = rows[n], levels = 0;
    for (const portion *q = p; q->above; q = q->above) {
      numbers[levels++] = number_there(q->unwound, row);
      row = row_above(q->unwound, row);
    }
    for (of_one = Val_emptylist; levels > 0;) of_one = cell(&h, Val_long(numbers[--levels]), of_one, n);
    all = cell(&h, of_one, all, n);
  }
  CAMLreturn(all);
}

/* the row that has the bit with this number */
static uint32_t nth_row(const uint64_t *rows, uint32_t n, uint32_t number) {
  for_each_row(row, rows, n) if (number-- == 0) return row;
  return n;
}

void end_before(portion *p, uint32_t number) {
  uint64_t *asked = p->stage == FILL ? p->doubted : p->asking;
  const uint32_t n = p->now.rows, row = nth_row(asked, n, number);
  some_rows(0, row, n, p->chosen, p->chosen);
  some_rows(0, row, n, asked, asked);
  p->is_wrong = 1;
}
