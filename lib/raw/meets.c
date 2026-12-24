/* What the conditions of a selector say of what a formula has: Formula.Meets. */

#include "desk.h"

/* The values of the rows from this word on. */
static vector from_word(const vector *v, uint32_t w) {
  const size_t first = 64 * (size_t)w;
  vector to = *v;
  switch (v->form) {
    case SAME: return to;
    case CODES: to.codes += first; return to;
    case SLOTS: to.slots += first; return to;
    case DOUBLES: to.doubles += first; break;
    case LONGS: to.longs += first; break;
  }
  if (v->ints) to.ints += w;
  if (v->others) to.others += w;
  if (v->slots) to.slots += first;
  return to;
}

/* What is at the path in this value; or, if there is an array on the way, that, for the condition goes on in there by itself. */
static slot on_the_way(desk *f, const node *n, const slot *v) {
  value left = n->path;
  size_t others = 0;
  raw at = { v->at, v->size, v->type };
  slot there = { .type = INSIDE };
  if (v->type == ODD) return odd_value;
  const int is_known = follow_counting(&left, &at, &others);
  f->work += 4 + others;
  if (!is_known) return odd_value;
  if (!left) return as_slot(at);
  for (value path = n->path; path != left; path = rest_of(path)) there.names++;
  there.at = at.at;
  there.size = at.size;
  return there;
}

/* What is too much for some rows together is not for each of them, and only one that has too much alone is left to OCaml: as many are asked at once as is no
   more than that. */
int decide_meets(desk *f, const node *n, state *s, uint64_t rows) {
  vector v;
  if (n->asked == THE_FIELD) v = from_word(&f->fields[node_at(f, n->parts[0])->field], f->levels[0].word);
  else {
    const slot *values = values_of(f, n->parts[0], rows);
    if (values && n->asked == IN_THE_VALUE) {
      slot *to = room_of(f, s);
      if (to) for_each_bit(i, rows) to[i] = on_the_way(f, n, &values[i]);
      values = to;
    }
    if (!values) return 0;
    v = (vector){ .form = SLOTS, .slots = values };
  }
  for (;;) {
    const uint64_t some = first_ones(rows, f->asked_at_once);
    const uint32_t count = (uint32_t)__builtin_popcountll(some);
    uint64_t yes, maybe;
    size_t work = 0;
    ask_rows(n->condition, &v, lanes(some), &some, &yes, &maybe, &work);
    f->work += work * (MUCH_WORK / STEPS / A_STEP);
    if (work > TOO_MUCH / 2) f->asked_at_once = count / 8 + 1;
    else if (f->asked_at_once < 64) f->asked_at_once *= 2;
    if (work <= TOO_MUCH || count == 1) { settle_truth(s, some, yes, maybe); rows &= ~some; }
    if (!rows) return 1;
    if (f->work > f->much_work) return stop(f, PAUSE);
  }
}
