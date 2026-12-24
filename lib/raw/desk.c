#include "desk.h"

/* ---- one node ------------------------------------------------------------------------------------------------------- */

/* About so much work is one that somebody computes, beside its rows. */
enum { A_NODE = 8 };

static inline state *state_of(desk *f, uint32_t which) {
  state *s = &f->states[which];
  if (__builtin_expect(s->turn != *s->now, 0)) {
    s->turn = *s->now;
    s->known = s->types = s->decided = s->yes = s->unsure = 0;
    s->at = s->own;
  }
  return s;
}

static inline int may_go_on(desk *f, uint64_t rows) {
  if (f->work > f->much_work) return stop(f, PAUSE);
  f->work += A_NODE + (uint32_t)__builtin_popcountll(rows);
  return 1;
}

uint8_t *make_room_at(desk *f, int level, size_t size) {
  rows_of_level *l = &f->levels[level < 0 ? 0 : level];
  uint8_t *at = NULL;
  if (f->size + size > f->too_much_made) stop(f, TOO_LARGE);
  else if (!(at = allot(level < 0 ? f->all : &l->made, size))) stop(f, NO_MEMORY);
  else if (level >= 0) {
    l->size += size;
    f->size += size;
  }
  f->work += size / 64;
  return at;
}

slot decimal_number(desk *f, int level, const decimal *d) {
  uint8_t *at = make_room_at(f, level, 16);
  f->work += 16;
  if (!at) return odd_value;
  put_decimal(at, d);
  return (slot){ .type = DECIMAL, .size = 16, .at = at };
}

slot total_number(desk *f, int level, const total *t, int is_mean) {
  decimal d;
  const slot s = total_in(t, is_mean, &d);
  return s.type == DECIMAL ? decimal_number(f, level, &d) : s;
}

static int compute_constant(desk *f, const node *n, state *s) {
  slot *to = room_of(f, s);
  if (!to) return 0;
  for (int i = 0; i < 64; i++) to[i] = n->constant;
  return settle(s, ~0ull, ONE_TYPE(n->constant.type));
}

/* An array on the way to a field makes one of all that is in it. */
static int make_arrays(desk *f, const node *n, state *s, uint64_t rows, const slot *from) {
  slot *to = room_of(f, s);
  if (!to) return 0;
  for_each_bit(i, rows) {
    slot v = from[i];
    if (v.type == INSIDE) {
      value path = Field(f->formula->levels[n->level].paths, n->field);
      uint8_t *at = make_room_at(f, n->level, v.size);
      if (!at) return 0;
      for (uint32_t names = v.names; names > 0; names--) path = rest_of(path);
      f->work += v.size / 16;
      v.size = values_inside(path, (raw){ v.at, v.size, ARRAY }, at);
      v = v.size ? (slot){ .type = ARRAY, .size = v.size, .at = at } : odd_value;
    }
    to[i] = v;
    settle(s, 1ull << i, ONE_TYPE(v.type));
  }
  return 1;
}

static int compute_field(desk *f, const node *n, state *s, uint64_t rows) {
  const rows_of_level *l = &f->levels[n->level];
  const uint32_t first = 64 * l->word;
  if (n->field < 0 && l->elements) return take_from(f, s, rows, l->elements + first, types_among(l->elements + first, rows));
  if (n->field < 0) {
    slot *to = room_of(f, s);
    if (!to) return 0;
    for_each_bit(i, rows) {
      const raw doc = document(&f->batch->documents[first + i]);
      to[i] = (slot){ .type = DOCUMENT, .size = doc.size, .at = doc.at };
    }
    return settle(s, rows, ONE_TYPE(DOCUMENT));
  }
  const vector *v = &l->fields[n->field];
  const slot *from = v->form == SLOTS ? v->slots + first : NULL;
  if (!from) {
    slot *to = room_of(f, s);
    if (!to) return 0;
    for_each_bit(i, rows) to[i] = slot_at(v, first + (uint32_t)i);
    from = to;
  }
  const uint64_t types = types_among(from, rows);
  if (types & ONE_TYPE(INSIDE)) return make_arrays(f, n, s, rows, from);
  return from == s->own ? settle(s, rows, types) : take_from(f, s, rows, from, types);
}

/* A path in a value, as an expression goes along it. */
static slot along(desk *f, const node *n, const slot *v) {
  value path = n->path;
  raw at = { v->at, v->size, v->type };
  if (v->type != DOCUMENT && v->type != ARRAY) return v->type == ODD ? odd_value : no_value;
  f->work += 4;
  if (!follow(&path, &at)) return odd_value;
  if (!path) return as_slot(at);
  uint8_t *to = make_room_at(f, n->level, at.size);
  if (!to) return no_value;
  f->work += at.size / 16;
  const uint32_t size = values_inside(path, at, to);
  return size ? (slot){ .type = ARRAY, .size = size, .at = to } : odd_value;
}

static int compute_along(desk *f, const node *n, state *s, uint64_t rows) {
  const slot *from = values_of(f, n->parts[0], rows);
  slot *to = from ? room_of(f, s) : NULL;
  if (!to) return 0;
  for_each_bit(i, rows) {
    if (f->work > f->much_work) return stop(f, PAUSE);
    to[i] = along(f, n, &from[i]);
    if (f->why != DONE) return 0;
    settle(s, 1ull << i, ONE_TYPE(to[i].type));
  }
  return 1;
}

static int compute_node(desk *f, const node *n, state *s, uint64_t rows) {
  switch (n->kind) {
    case A_CONSTANT: return compute_constant(f, n, s);
    case A_FIELD: return compute_field(f, n, s, rows);
    case ALONG: return compute_along(f, n, s, rows);
    case OBJECT: return compute_piece(f, n, s, rows);
    case CALL:
      if (n->operator <= TO_DEGREES) return compute_number(f, n, s, rows);
      if (n->operator == COMPARE || n->operator == CHOOSE || n->operator == FIRST_THERE || n->operator == AFTER) return compute_choice(f, n, s, rows);
      return compute_piece(f, n, s, rows);
    default: {
      slot *to = room_of(f, s);
      return to && settle(s, rows, put_for(to, rows, odd_value));
    }
  }
}

/* What is true or false, as a value. */
static int compute_truth(desk *f, uint32_t which, state *s, uint64_t rows) {
  uint64_t yes, unsure;
  if (!decide_by(f, which, rows, &yes, &unsure)) return 0;
  slot *to = room_of(f, s);
  if (!to) return 0;
  FOR_ROWS(i, rows, all_together(s, rows), to[i] = truth(yes >> i & 1););
  return settle(s, rows, ONE_TYPE(BOOL) | put_for(to, unsure, odd_value));
}

const slot *values_of(desk *f, uint32_t which, uint64_t rows) {
  state *s = state_of(f, which);
  const uint64_t left = rows & ~s->known;
  if (left) {
    const node *n = node_at(f, which);
    if (!may_go_on(f, left) || !(is_truth(n) ? compute_truth(f, which, s, left) : compute_node(f, n, s, left))) return NULL;
  }
  return s->at;
}

/* Everything is true but false, zero, null and nothing. */
static uint64_t those_that_are_true(const slot *v, uint64_t rows, uint64_t types) {
  uint64_t yes = 0, no = 0;
  if (!(types & ~(ONE_TYPE(BOOL) | ONE_TYPE(DOUBLE) | ONE_TYPE(INT32) | ONE_TYPE(INT64) | NOTHINGS | ONE_TYPE(ODD)))) {
    FOR_ROWS(i, rows, is_dense(rows), yes |= (uint64_t)(v[i].type == DOUBLE ? v[i].real != 0 : is_here(v[i].type) & (v[i].whole != 0)) << i;);
    return yes & rows;
  }
  for_each_bit(i, rows) {
    int is_false = 0;
    switch (v[i].type) {
      case ABSENT: case NOTHING: case UNDEFINED: case ODD: is_false = 1; break;
      case BOOL: case INT32: case INT64: is_false = v[i].whole == 0; break;
      case DOUBLE: is_false = v[i].real == 0; break;
      case DECIMAL: { const decimal d = decimal_at(v[i].at); is_false = d.kind == FINITE && d.digits == 0; }
    }
    no |= (uint64_t)is_false << i;
  }
  return rows & ~no;
}

int decide_by(desk *f, uint32_t which, uint64_t rows, uint64_t *yes, uint64_t *unsure) {
  state *s = state_of(f, which);
  const uint64_t left = rows & ~s->decided;
  if (left) {
    const node *n = node_at(f, which);
    if (is_truth(n)) { if (!may_go_on(f, left) || !decide_truth(f, n, s, left)) return 0; }
    else {
      const slot *v = values_of(f, which, left);
      if (!v) return 0;
      settle_truth(s, left, those_that_are_true(v, left, s->types), s->types & ONE_TYPE(ODD) ? rows_with(ONE_TYPE(ODD), v, left) : 0);
    }
  }
  *yes = s->yes & rows;
  *unsure = s->unsure & rows;
  return 1;
}

int have_arguments(desk *f, const node *n, uint64_t rows, uint64_t usual, int until_null, arguments *a) {
  uint64_t left = rows;
  *a = (arguments){ 0 };
  for (uint32_t i = 0; i < n->n_parts && left; i++) {
    const slot *v = values_of(f, n->parts[i], left);
    if (!v) return 0;
    const uint64_t types = types_at(f, n->parts[i]);
    a->types |= types;
    if (types & ONE_TYPE(ODD)) { a->odd |= rows_with(ONE_TYPE(ODD), v, left); left &= ~a->odd; }
    if (types & NOTHINGS) {
      const uint64_t nulls = rows_with(NOTHINGS, v, left);
      a->nulls |= until_null ? nulls & ~a->others : nulls;
      if (until_null) left &= ~nulls;
    }
    if (types & ~(usual | NOTHINGS | ONE_TYPE(ODD))) a->others |= rows_with(~(usual | NOTHINGS | ONE_TYPE(ODD)), v, left);
  }
  a->nulls &= ~a->odd;
  a->others &= ~(a->odd | a->nulls);
  a->usual = rows & ~(a->odd | a->nulls | a->others);
  return 1;
}

/* ---- the whole ------------------------------------------------------------------------------------------------------------ */

desk *desk_of(const formula *p, arena **all) {
  desk *f = allot(all, sizeof(desk));
  if (!f) return NULL;
  *f = (desk){ .formula = p, .all = all, .at_once = 64, .much_work = MUCH_WORK, .much_made = MUCH_MADE, .too_much_made = TOO_MUCH_MADE };
  f->states = allot(all, p->n_nodes * sizeof(state) + 1);
  f->levels = allot(all, p->n_levels * sizeof(rows_of_level));
  f->vectors = allot(all, p->n_results * sizeof(vector) + 1);
  if (!f->states || !f->levels || !f->vectors) return NULL;
  memset(f->states, 0, p->n_nodes * sizeof(state));
  memset(f->levels, 0, p->n_levels * sizeof(rows_of_level));
  for (uint32_t i = 0; i < p->n_nodes; i++) f->states[i].now = p->nodes[i].level < 0 ? &f->never : &f->levels[p->nodes[i].level].turn;
  return f;
}

void forget_desk(desk *f) {
  if (!f) return;
  for (uint32_t i = 0; i < f->formula->n_levels; i++) forget(f->levels[i].made);
  free(f->room.at);
}

/* The values of the documents are done with, but maybe others still have some of them. */
void end_computing(desk *f) {
  rows_of_level *l = &f->levels[0];
  f->size -= l->size;
  l->size = 0;
  if (f->kept) hand_over(&l->made, f->kept);
  forget(l->made);
  l->made = NULL;
}

int compute_for(desk *f, const batch *b, const uint64_t *chosen, arena **kept) {
  rows_of_level *l = &f->levels[0];
  if (b->rows > f->n_slots) {
    f->n_slots = room_for(b->rows);
    for (uint32_t i = 0; i < f->formula->n_results; i++) {
      slot *slots = allot(f->all, f->n_slots * sizeof(slot));
      if (!slots) return 0;
      f->vectors[i] = (vector){ .form = SLOTS, .passing = 1, .slots = slots };
    }
  }
  end_computing(f);
  f->kept = kept;
  f->batch = b;
  f->chosen = chosen;
  f->finished = 0;
  f->from = f->until = 0;
  f->is_full = 0;
  l->fields = b->fields;
  l->rows = b->rows;
  l->word = 0;
  l->turn++;
  return 1;
}

vector *computed(desk *f, uint32_t expression) { return &f->vectors[expression]; }

/* The first so many of them. */
static uint64_t first_ones(uint64_t rows, uint32_t n) {
  uint64_t some = 0;
  if (n >= 64) return rows;
  for_each_bit(i, rows) { if (n-- == 0) break; some |= 1ull << i; }
  return some;
}

/* What each expression has for these rows of the word. What one has too much of [alone] only OCaml knows. Whoever is sure to stay behind a gate needs
   nothing more, and where only OCaml knows whether it is open, all is computed. */
static int compute_rows(desk *f, uint64_t rows, int alone) {
  const formula *p = f->formula;
  const uint32_t first = 64 * f->levels[0].word;
  uint64_t doubted = 0;
  for (uint32_t i = 0; i < p->n_results && rows; i++) {
    slot *to = (slot *)f->vectors[i].slots + first;
    if (i < p->n_gates) {
      uint64_t yes, unsure;
      if (!decide_by(f, (uint32_t)p->results[i], rows, &yes, &unsure)) {
        if (!alone || f->why != TOO_LARGE) return 0;
        f->why = DONE;
        yes = 0;
        unsure = rows;
      }
      for_each_bit(k, rows) to[k] = truth(yes >> k & 1);
      put_for(to, unsure, odd_value);
      doubted |= unsure;
      rows &= yes | doubted;
      continue;
    }
    const slot *v = p->results[i] < 0 ? NULL : values_of(f, (uint32_t)p->results[i], rows);
    if (!v && p->results[i] >= 0 && !(alone && f->why == TOO_LARGE)) return 0;
    f->why = DONE;
    if (!v) put_for(to, rows, odd_value);
    else if (rows == ~0ull) memcpy(to, v, 64 * sizeof(slot));
    else for_each_bit(k, rows) to[k] = v[k];
  }
  return 1;
}

/* All that has been made until now can go, and whatever is computed next begins anew. */
static void empty(desk *f) {
  end_computing(f);
  f->levels[0].turn++;
  f->from = f->until;
}

/* The next rows, as many as there is room for. */
static enum outcome go_on(desk *f) {
  rows_of_level *l = &f->levels[0];
  if (f->is_full) empty(f);
  f->is_full = 0;
  while (l->word < words(l->rows) && !f->is_full) {
    const uint64_t left = f->chosen[l->word] & ~f->finished, rows = first_ones(left, f->at_once);
    const uint32_t n = (uint32_t)__builtin_popcountll(rows);
    if (rows && !compute_rows(f, rows, n == 1 && f->from == f->until)) {
      if (f->why != TOO_LARGE) return f->why;
      /* once more: first without what those before them have, and then with fewer */
      f->why = DONE;
      if (f->from < f->until) { f->is_full = 1; break; }
      f->at_once = n / 2;
      empty(f);
      continue;
    }
    f->finished |= rows;
    f->until = 64 * l->word + lanes(rows);
    f->is_full = l->size > f->much_made;
    if (rows == left) {
      f->finished = 0;
      f->until = ++l->word < words(l->rows) ? 64 * l->word : l->rows;
      if (f->at_once < 64) f->at_once *= 2;
    }
    l->turn++;
  }
  return DONE;
}

enum outcome compute(desk *f, value letters, uint32_t *until, size_t *steps) {
  f->letters = letters;
  f->work = 0;
  f->why = DONE;
  const enum outcome o = go_on(f);
  *until = f->until;
  *steps += f->work / (MUCH_WORK / STEPS) + 1;
  return o;
}
