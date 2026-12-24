#include "portion.h"

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <errno.h>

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
static int find_documents(portion *p, uint64_t *rows, size_t most) {
  size_t size = 0;
  if (!p->found && !(p->found = malloc(ROWS * sizeof(item)))) return ENOMEM;
  for_each_row(row, rows, p->now.rows) {
    if (size >= most) { rows[row / 64] &= ~(1ull << row % 64); continue; }
    if (p->now.documents) p->found[row] = p->now.documents[row];
    else {
      const int rc = p->from->document(p->from, row, &p->found[row]);
      if (rc != MDB_SUCCESS) return rc;
    }
    size += p->found[row].document.mv_size;
  }
  return MDB_SUCCESS;
}

/* Those of the rows, one after the other. */
static value list_of_documents(portion *p, uint64_t *rows, size_t most) {
  uint32_t n = 0;
  const int rc = find_documents(p, rows, most);
  if (rc == ENOMEM) caml_raise_out_of_memory();
  check(rc);
  for_each_row(row, rows, p->now.rows) p->found[n++] = p->found[row];
  return raw_list(p->found, n);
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
static size_t decide(portion *p) {
  uint64_t open[WORDS], passed[WORDS], maybe[WORDS];
  size_t work = 0;
  const uint32_t left = p->now.rows - p->done, some = p->at_once < left ? p->at_once : left;
  window(p->done, some, p->now.rows, p->chosen, open);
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

/* The slots of a field in which something else can be put than its source has there, for as long as the batch is there. NULL without memory. */
static slot *own_slots(portion *p, uint32_t field) {
  const uint32_t fields = p->asked->n_fields;
  if (!p->slots) {
    if (!(p->vectors = allot(p->all, fields * sizeof(vector))) || !(p->slots = allot(p->all, fields * sizeof(slot *)))) return NULL;
    memset(p->slots, 0, fields * sizeof(slot *));
  }
  if (!p->slots[field] && !(p->slots[field] = allot(p->all, ROWS * sizeof(slot)))) return NULL;
  if (p->now.fields != p->vectors) p->now.fields = memcpy(p->vectors, p->now.fields, fields * sizeof(vector));
  vector *v = &p->vectors[field];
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

/* What only OCaml knows, of all fields at once, for it is slow to read a document and is to do it once. */
static enum outcome look(portion *p) {
  const uint32_t n = p->now.rows;
  size_t work = 0;
  p->n_odd = 0;
  memset(p->asking, 0, sizeof p->asking);
  for (uint32_t i = 0; i < p->asked->n_fields; i++) {
    const uint8_t needs = p->asked->needs[i];
    uint64_t any = 0, types = needs ? types_in(&p->now.fields[i], p->chosen, n) : 0;
    if (needs & OF_ARRAYS && types & ONE_TYPE(INSIDE)) {
      const enum outcome o = make_arrays(p, i, &work);
      if (o != DONE) return o;
      types = types_in(&p->now.fields[i], p->chosen, n);
    }
    if (!(types & ONE_TYPE(ODD))) continue;
    if (!p->odd && !(p->odd = allot(p->all, p->asked->n_fields * sizeof(odd_ones)))) return NO_MEMORY;
    odd_ones *o = &p->odd[p->n_odd];
    for (uint32_t w = 0; w < words(n); w++) {
      slot made[64];
      o->rows[w] = p->chosen[w] ? p->chosen[w] & of_types(ONE_TYPE(ODD), word_of(&p->now.fields[i], w, p->chosen[w], made), rows_in(w, n)) : 0;
      p->asking[w] |= o->rows[w];
      any |= o->rows[w];
    }
    if (!any) continue;
    o->field = i;
    p->n_odd++;
  }
  return p->n_odd > 0 ? ASKS : DONE;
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

/* ---- from one stage to the next ------------------------------------------------------------------------------------- */

static enum stage after_rows(const portion *p) { return p->grouped < p->ready->rows ? KEYS : p->done < p->now.rows ? UNWIND : READ; }

/* The rows of a batch are grouped, all or some at once. */
static enum stage begin_rows(portion *p, const batch *b) {
  p->ready = b;
  p->grouped = 0;
  return after_rows(p);
}

void rows_are_grouped(portion *p) {
  p->grouped += p->some;
  p->stage = after_rows(p);
}

enum next bring_on(portion *p, value letters, size_t *steps, int *rc) {
  source *from = p->from;
  while (*steps < STEPS) switch (p->stage) {
    case READ:
      if (p->kept) hand_over(&p->made, p->kept);
      forget(p->made);
      p->made = NULL;
      *rc = from->next(from, &p->now);
      if (*rc == MDB_NOTFOUND) { *rc = MDB_SUCCESS; p->stage = OVER; break; }
      if (*rc != MDB_SUCCESS) return MORE;
      *steps += p->now.rows + p->now.size / (BYTES / STEPS) + 1;
      if (p->now.rows == 0) break;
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
      if (from->fill && (*rc = from->fill(from, &p->now)) != MDB_SUCCESS) return MORE;
      p->is_known = p->now.plain;
      if (p->together < ROWS) p->together += p->together / 4 + 1;
      p->done = 0;
      p->stage = LOOK;
      break;
    case LOOK:
      if (!p->is_known) switch (look(p)) {
        case ASKS: return ODD_VALUES;
        case NO_MEMORY: *rc = ENOMEM; return MORE;
        case PAUSE: return MORE;
        default: break;
      }
      if (p->asked->whole && !p->now.documents) {
        if ((*rc = find_documents(p, p->chosen, SIZE_MAX)) != MDB_SUCCESS) return MORE;
        p->now.documents = p->found;
      }
      if (p->each) begin_each(p);
      else p->done = p->now.rows;
      p->stage = begin_rows(p, p->each ? &p->each->rows : &p->now);
      break;
    case UNWIND: {
      const enum outcome o = next_ones(p);
      *steps += ROWS / 4;
      if (o == NO_MEMORY) { *rc = ENOMEM; return MORE; }
      if (o == ASKS) { p->is_known = 0; p->stage = LOOK; }
      else p->stage = begin_rows(p, &p->each->rows);
      break;
    }
    case KEYS: {
      const uint32_t left = p->ready->rows - p->grouped;
      p->some = p->together < left ? p->together : left;
      window(p->grouped, p->some, p->ready->rows, p->each ? p->each->all : p->chosen, p->rows);
      if (count_bits(p->rows, p->ready->rows) == 0) { rows_are_grouped(p); break; }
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
  p->keys.by = asked->by;
  p->keys.n_by = asked->n_by;
  p->own.source = (source){ next_batch, fill_batch, NULL };
  if (!(p->own.gathering = gathering_of(asked->fields, asked->deciding, all))) return 0;
  if (!asked->elements) return 1;
  if (!(p->each = allot(all, sizeof(each)))) return 0;
  *p->each = (each){ .trail = allot(all, size_of_trail(asked->elements)) };
  return p->each->trail != NULL;
}

void forget_portion(portion *p) {
  free(p->own.given);
  free(p->found);
  free(p->room.at);
  forget_made_keys(&p->keys);
  forget(p->made);
}

void read_from(portion *p, source *from) {
  p->from = from;
  p->stage = READ;
}

/* ---- what only OCaml says ---------------------------------------------------------------------------------------------- */

value list_doubted(portion *p) { return list_of_documents(p, p->doubted, SIZE_MAX); }

void let_in(portion *p, intnat number) {
  for_each_row(row, p->doubted, p->now.rows) if (number-- == 0) { set_bit(p->chosen, row); return; }
}

static value pair(value a, value b) {
  CAMLparam2(a, b);
  value p = caml_alloc_small(2, 0);
  Field(p, 0) = a;
  Field(p, 1) = b;
  CAMLreturn(p);
}

value list_odd(portion *p) {
  CAMLparam0();
  CAMLlocal3(documents, fields, of_one);
  uint32_t rows[ROWS], n = 0;
  const uint32_t all = count_bits(p->asking, p->now.rows);
  documents = list_of_documents(p, p->asking, BYTES);
  fields = of_one = Val_emptylist;
  for_each_row(row, p->asking, p->now.rows) rows[n++] = row;
  p->is_known = n == all;
  for (uint32_t k = n; k-- > 0; fields = pair(of_one, fields)) {
    if (k + 1 < n && have_the_same_odd(p, rows[k], rows[k + 1])) continue;
    of_one = Val_emptylist;
    for (uint32_t i = p->n_odd; i-- > 0;) if (has_bit(p->odd[i].rows, rows[k])) of_one = pair(Val_long(p->odd[i].field), of_one);
  }
  CAMLreturn(pair(documents, fields));
}

int take_known(portion *p, value written) {
  rest r = inside((raw){ (bytes) "\5\0\0\0", 5, DOCUMENT });
  for (uint32_t i = 0; i < p->n_odd; i++) if (!own_slots(p, p->odd[i].field)) return 0;
  for_each_row(row, p->asking, p->now.rows)
    for (uint32_t i = 0; i < p->n_odd; i++) {
      field f = { .name_size = 1 };
      if (!has_bit(p->odd[i].rows, row)) continue;
      while (next(&r, &f) != FOUND && Is_block(written)) {
        const size_t size = string_size(Field(written, 0));
        uint8_t *kept = allot(&p->made, size);
        if (!kept) return 0;
        r = inside((raw){ memcpy(kept, String_val(Field(written, 0)), size), (uint32_t)size, DOCUMENT });
        written = Field(written, 1);
      }
      p->slots[p->odd[i].field][row] = f.name_size == 0 ? as_slot(f.value) : nothing;
    }
  return 1;
}
