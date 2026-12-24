/* What is true, and what is chosen by that: what logic.ml and comparison.ml of lib/core/query/expr do, and what they have to know of types. */

#include "alike.h"
#include "frame.h"

/* ---- how two values are to each other --------------------------------------------------------------------- */

/* As Term.compare has it: what is missing comes before null, and only the least key of all before that. 0 if only OCaml knows. */
static int compare_values(frame *f, const slot *a, const slot *b, int *c) {
  if (are_numbers(a, b)) { *c = compare_numbers(a, b); return 1; }
  if (a->type == ABSENT || b->type == ABSENT) {
    const int is_first = a->type == ABSENT, other = is_first ? b->type : a->type;
    *c = other == ABSENT ? 0 : (other == MIN_KEY) == is_first ? 1 : -1;
    return 1;
  }
  return compare_others(a, b, f->letters, &f->room, c);
}

/* Of texts it is enough to know how long they are, if they are not the same. */
static int is_same(frame *f, const slot *a, const slot *b, int *c) {
  if (a->type != STRING || b->type != STRING || f->letters) return compare_values(f, a, b, c);
  *c = a->size != b->size || !same_bytes(a->at, b->at, a->size);
  return 1;
}

/* For which rows the first of two values comes before the second one, for which it is the same, and for which only OCaml knows it. */
typedef struct { uint64_t less, same, odd; } relation;

static void relate_reals(const slot *a, const slot *b, uint64_t rows, relation *r) {
  uint64_t less = 0, same = 0;
  FOR_ROWS(i, rows, is_dense(rows), {
    const double x = real_in(&a[i]), y = real_in(&b[i]);
    less |= (uint64_t)((x < y) | ((x != x) & (y == y))) << i;
    same |= (uint64_t)((x == y) | ((x != x) & (y != y))) << i;
  });
  r->less |= less & rows;
  r->same |= same & rows;
}

static void relate_wholes(const slot *a, const slot *b, uint64_t rows, relation *r) {
  uint64_t less = 0, same = 0;
  FOR_ROWS(i, rows, is_dense(rows), {
    less |= (uint64_t)(a[i].whole < b[i].whole) << i;
    same |= (uint64_t)(a[i].whole == b[i].whole) << i;
  });
  r->less |= less & rows;
  r->same |= same & rows;
}

/* Both arguments of a node. False if it has to stop. */
static int relate(frame *f, const node *n, uint64_t rows, relation *r) {
  static const uint64_t kinds[] = { REALS, ONE_TYPE(INT32) | ONE_TYPE(INT64), ONE_TYPE(DATE) };
  const int only_same = n->operator == EQUAL || n->operator == DIFFERENT;
  *r = (relation){ 0 };
  if (!values_of(f, n->parts[0], rows) || !values_of(f, n->parts[1], rows)) return 0;
  const slot *a = known_at(f, n->parts[0]), *b = known_at(f, n->parts[1]);
  const uint64_t types = types_at(f, n->parts[0]) | types_at(f, n->parts[1]);
  if (types & ONE_TYPE(ODD)) r->odd = rows_with(ONE_TYPE(ODD), a, rows) | rows_with(ONE_TYPE(ODD), b, rows);
  rows &= ~r->odd;
  for (int k = 0; k < 3; k++) {
    if (!rows || !(types & kinds[k])) continue;
    const uint64_t both = types & ~kinds[k] ? rows_with(kinds[k], a, rows) & rows_with(kinds[k], b, rows) : rows;
    if (both) (k == 0 ? relate_reals : relate_wholes)(a, b, both, r);
    rows &= ~both;
  }
  for_each_bit(i, rows) {
    int c;
    if (!(only_same ? is_same : compare_values)(f, &a[i], &b[i], &c)) { r->odd |= 1ull << i; continue; }
    r->less |= (uint64_t)(c < 0) << i;
    r->same |= (uint64_t)(c == 0) << i;
  }
  f->work += 4 * (uint32_t)__builtin_popcountll(rows);
  return 1;
}

/* ---- whether something is in an array --------------------------------------------------------------------------- */

/* One that is in all rows the same is a list of keys, if all of it has short ones. With a collation the keys of texts are not. */
static int is_one_of(const among *a, const slot *v) {
  slot key = *v;
  return v->type != ABSENT && as_key(&key, 0) && is_among(a, &key);
}

/* 1, 0, or -1 if only OCaml knows. */
static int is_in(frame *f, const slot *v, const slot *array) {
  if (array->type != ARRAY) return -1;
  rest r = inside((raw){ array->at, array->size, array->type });
  field g;
  int found, c;
  if (v->type == ABSENT) return 0;
  for (; (found = next(&r, &g)) == FOUND; f->work++) {
    const slot one = as_slot(g.value);
    if (!is_same(f, v, &one, &c)) return -1;
    if (c == 0) return 1;
  }
  return found == END ? 0 : -1;
}

/* More of them are not gone through for each row: OCaml has a table for all. */
enum { A_LIST = 32 };

static int decide_among(frame *f, const node *n, state *s, uint64_t rows) {
  const int by_keys = n->among && !f->letters;
  if (!by_keys && n->n_among > A_LIST) return settle_truth(s, rows, 0, rows);
  if (!values_of(f, n->parts[0], rows) || (!by_keys && !values_of(f, n->parts[1], rows))) return 0;
  const slot *v = known_at(f, n->parts[0]), *arrays = known_at(f, n->parts[1]);
  uint64_t yes = 0, odd = types_at(f, n->parts[0]) & ONE_TYPE(ODD) ? rows_with(ONE_TYPE(ODD), v, rows) : 0;
  if (by_keys) {
    for_each_bit(i, rows & ~odd) yes |= (uint64_t)is_one_of(n->among, &v[i]) << i;
    f->work += 4 * (uint32_t)__builtin_popcountll(rows);
    return settle_truth(s, rows, yes, odd);
  }
  for_each_bit(i, rows) {
    if (f->work > f->much_work) return stop(f, PAUSE);
    const int is = odd >> i & 1 ? -1 : is_in(f, &v[i], &arrays[i]);
    settle_truth(s, 1ull << i, (uint64_t)(is > 0) << i, (uint64_t)(is < 0) << i);
  }
  return 1;
}

/* ---- true or false ---------------------------------------------------------------------------------------------------- */

/* All parts are true, or one of them is: the later ones are not asked where the first ones have decided it. */
static int decide_together(frame *f, const node *n, state *s, uint64_t rows) {
  const int all = n->operator == BOTH;
  uint64_t yes, unsure;
  for (uint32_t k = 0; k < n->n_parts && rows; k++) {
    if (!decide_by(f, n->parts[k], rows, &yes, &unsure)) return 0;
    const uint64_t decided = unsure | (all ? ~yes : yes);
    settle_truth(s, rows & decided, all ? 0 : yes, unsure);
    rows &= ~decided;
  }
  return settle_truth(s, rows, all ? rows : 0, 0);
}

int decide_truth(frame *f, const node *n, state *s, uint64_t rows) {
  relation r;
  uint64_t yes, unsure = 0;
  switch (n->operator) {
    case BOTH: case EITHER: return decide_together(f, n, s, rows);
    case IS_AMONG: return decide_among(f, n, s, rows);
    case NOT:
      if (!decide_by(f, n->parts[0], rows, &yes, &unsure)) return 0;
      return settle_truth(s, rows, ~yes, unsure);
    case IS_NUMBER: case IS_ARRAY: {
      const slot *v = values_of(f, n->parts[0], rows);
      if (!v) return 0;
      if (types_at(f, n->parts[0]) & ONE_TYPE(ODD)) unsure = rows_with(ONE_TYPE(ODD), v, rows);
      return settle_truth(s, rows, rows_with(n->operator == IS_ARRAY ? ONE_TYPE(ARRAY) : ANY_NUMBER, v, rows), unsure);
    }
    default:
      if (!relate(f, n, rows, &r)) return 0;
      switch (n->operator) {
        case EQUAL: yes = r.same; break;
        case DIFFERENT: yes = ~r.same; break;
        case LESS: yes = r.less; break;
        case AT_MOST: yes = r.less | r.same; break;
        case MORE: yes = ~(r.less | r.same); break;
        default: yes = ~r.less;
      }
      return settle_truth(s, rows, yes, r.odd);
  }
}

/* ---- what is chosen ------------------------------------------------------------------------------------------------------ */

static int is_odd(frame *f, state *s, uint64_t rows) {
  slot *to = rows ? room_of(f, s) : NULL;
  return !rows || (to && settle(s, rows, put_for(to, rows, odd_value)));
}

/* These rows have the values of another node. */
static int take(frame *f, state *s, uint32_t which, uint64_t rows) {
  const slot *v = values_of(f, which, rows);
  return v && take_from(f, s, rows, v, types_among(v, rows));
}

/* a test, the value if it is true, and so on, and at the end the value if none is */
static int choose(frame *f, const node *n, state *s, uint64_t rows) {
  uint64_t yes, unsure;
  uint32_t k = 0;
  for (; k + 1 < n->n_parts && rows; k += 2) {
    if (!decide_by(f, n->parts[k], rows, &yes, &unsure) || !is_odd(f, s, unsure) || (yes && !take(f, s, n->parts[k + 1], yes))) return 0;
    rows &= ~(yes | unsure);
  }
  return !rows || take(f, s, n->parts[k], rows);
}

static int first_there(frame *f, const node *n, state *s, uint64_t rows) {
  uint32_t k = 0;
  for (; k + 1 < n->n_parts && rows; k++) {
    const slot *v = values_of(f, n->parts[k], rows);
    if (!v) return 0;
    const uint64_t nulls = types_at(f, n->parts[k]) & NOTHINGS ? rows_with(NOTHINGS, v, rows) : 0, there = rows & ~nulls;
    if (there && !take_from(f, s, there, v, types_among(v, there))) return 0;
    rows = nulls;
  }
  return !rows || take(f, s, n->parts[k], rows);
}

/* What the others have is not needed here, only that none of them has failed. */
static int after(frame *f, const node *n, state *s, uint64_t rows) {
  uint32_t k = 0;
  for (; k + 1 < n->n_parts && rows; k++) {
    const slot *v = values_of(f, n->parts[k], rows);
    if (!v) return 0;
    const uint64_t odd = types_at(f, n->parts[k]) & ONE_TYPE(ODD) ? rows_with(ONE_TYPE(ODD), v, rows) : 0;
    if (!is_odd(f, s, odd)) return 0;
    rows &= ~odd;
  }
  return !rows || take(f, s, n->parts[k], rows);
}

int compute_choice(frame *f, const node *n, state *s, uint64_t rows) {
  relation r;
  slot *to;
  switch (n->operator) {
    case CHOOSE: return choose(f, n, s, rows);
    case FIRST_THERE: return first_there(f, n, s, rows);
    case AFTER: return after(f, n, s, rows);
    default:
      if (!relate(f, n, rows, &r) || !(to = room_of(f, s))) return 0;
      for_each_bit(i, rows & ~r.odd) to[i] = small_number(r.less >> i & 1 ? -1 : !(r.same >> i & 1));
      return settle(s, rows, ONE_TYPE(INT32) | put_for(to, r.odd, odd_value));
  }
}
