#include "node.h"

static const uint32_t *numbers(value l, uint32_t *n, arena **all) {
  *n = (uint32_t)Wosize_val(l);
  uint32_t *to = allot(all, *n * sizeof(uint32_t) + 1);
  for (uint32_t i = 0; to && i < *n; i++) to[i] = (uint32_t)Long_val(Field(l, i));
  return to;
}

static const name *names_of_parts(value l, arena **all) {
  const uint32_t n = (uint32_t)Wosize_val(l);
  name *to = allot(all, n * sizeof(name) + 1);
  for (uint32_t i = 0; to && i < n; i++) to[i] = (name){ (bytes)String_val(Field(l, i)), (uint32_t)string_size(Field(l, i)) };
  return to;
}

/* All that a document has, whose name is empty. OCaml has just written it. */
static slot constant_of(value s) {
  bytes at = (bytes)String_val(s);
  return string_size(s) == 0 ? (slot){ .type = ABSENT, .at = at } : as_slot((raw){ at + 6, (uint32_t)string_size(s) - 7, at[4] });
}

/* Formula.over */
static int read_over(node *n, value v, arena **all) {
  const value steps = Field(v, 2);
  n->over = (uint32_t)Long_val(Field(v, 0));
  n->walk = (uint32_t)Long_val(Field(v, 1));
  n->of_each = (uint32_t)Long_val(Field(v, 3));
  n->n_steps = (uint32_t)Wosize_val(steps);
  step *to = allot(all, n->n_steps * sizeof(step) + 1);
  if (!to) return 0;
  for (uint32_t i = 0; i < n->n_steps; i++) {
    const value s = Field(steps, i);
    to[i].how = Tag_val(s) == 0 ? PASSES_IF : BECOMES;
    to[i].node = (uint32_t)Long_val(Field(s, 0));
  }
  n->steps = to;
  return 1;
}

/* All elements of an array as keys, and how many there are. NULL if one of them has none that is short, and without memory. */
static const among *among_these(const slot *array, uint32_t *n, arena **all) {
  if (array->type != ARRAY) return NULL;
  const raw all_of_them = { array->at, array->size, array->type };
  rest r = inside(all_of_them);
  field f;
  while (next(&r, &f) == FOUND) (*n)++;
  slot *keys = allot(all, *n * sizeof(slot) + 1);
  among *a = allot(all, sizeof(among));
  if (!keys || !a) return NULL;
  r = inside(all_of_them);
  for (uint32_t i = 0; i < *n; i++) {
    if (next(&r, &f) != FOUND) return NULL;
    keys[i] = as_slot(f.value);
    if (!as_key(&keys[i], 0)) return NULL;
  }
  return among_of(a, keys, *n, all) ? a : NULL;
}

static int innermost(const node *nodes, const node *n) {
  int level = -1;
  for (uint32_t i = 0; i < n->n_parts; i++) if (nodes[n->parts[i]].level > level) level = nodes[n->parts[i]].level;
  return level;
}

static int read_node(node *nodes, node *n, value v, const level *levels, arena **all) {
  *n = (node){ .kind = Is_long(v) ? NOT_KNOWN : (enum kind_of_node)Tag_val(v), .level = -1 };
  switch (n->kind) {
    case NOT_KNOWN: return 1;
    case A_CONSTANT: n->constant = constant_of(Field(v, 0)); return 1;
    case A_FIELD: n->level = Int_val(Field(v, 0)); n->field = Int_val(Field(v, 1)); return 1;
    case A_PLACE: case SO_FAR: n->level = Int_val(Field(v, 0)); return 1;
    case OUTER: case ALONG: {
      uint32_t *part = allot(all, sizeof(uint32_t));
      if (!part) return 0;
      *part = (uint32_t)Long_val(Field(v, 1));
      n->parts = part;
      n->n_parts = 1;
      if (n->kind == ALONG) { n->path = Field(v, 0); n->level = nodes[*part].level; }
      else n->level = Int_val(Field(v, 0));
      return 1;
    }
    case OBJECT:
      n->names = names_of_parts(Field(v, 0), all);
      n->parts = numbers(Field(v, 1), &n->n_parts, all);
      n->level = n->parts ? innermost(nodes, n) : 0;
      return n->names && n->parts;
    case CALL:
      n->operator = (enum operator)Int_val(Field(v, 0));
      if (!(n->parts = numbers(Field(v, 1), &n->n_parts, all))) return 0;
      n->level = innermost(nodes, n);
      if (n->operator == IS_AMONG && nodes[n->parts[1]].kind == A_CONSTANT) n->among = among_these(&nodes[n->parts[1]].constant, &n->n_among, all);
      return 1;
    case A_WALK:
      n->operator = (enum operator)Int_val(Field(v, 0));
      if (!read_over(n, Field(v, 1), all)) return 0;
      n->level = levels[n->over].above;
      return 1;
    case MEETS: {
      uint32_t *part = allot(all, sizeof(uint32_t));
      if (!part || !(n->condition = condition_on(Field(v, 0), all))) return 0;
      *part = (uint32_t)Long_val(Field(v, 2));
      n->path = Field(Field(v, 0), 0);
      n->asked = Int_val(Field(v, 1));
      n->parts = part;
      n->n_parts = 1;
      n->level = nodes[*part].level;
      return 1;
    }
    case REDUCE:
      if (!read_over(n, Field(v, 0), all)) return 0;
      n->turns = (uint32_t)Long_val(Field(v, 1));
      n->first = (uint32_t)Long_val(Field(v, 2));
      n->next = (uint32_t)Long_val(Field(v, 3));
      n->level = levels[n->over].above;
      return 1;
  }
  return 1;
}

static void read_level(level *l, value v) {
  const value rows = Field(v, 1);
  *l = (level){ .above = Int_val(Field(v, 0)), .paths = Field(v, 2) };
  if (Is_long(rows)) return;
  l->rows = Tag_val(rows) == 0 ? ELEMENTS : TURNS;
  l->input = (uint32_t)Long_val(Field(rows, 0));
  l->loose = l->rows == ELEMENTS && Bool_val(Field(rows, 1));
}

const formula *formula_of(value made, value fields, arena **all) {
  const value nodes = Field(made, 0), levels = Field(made, 1), results = Field(made, 2);
  formula *p = allot(all, sizeof(formula));
  if (!p) return NULL;
  *p = (formula){ .n_nodes = (uint32_t)Wosize_val(nodes), .n_levels = (uint32_t)Wosize_val(levels), .n_results = (uint32_t)Wosize_val(results),
    .n_gates = (uint32_t)Long_val(Field(made, 3)) };
  node *n = allot(all, p->n_nodes * sizeof(node) + 1);
  level *l = allot(all, p->n_levels * sizeof(level));
  int *r = allot(all, p->n_results * sizeof(int) + 1);
  if (!n || !l || !r) return NULL;
  for (uint32_t i = 0; i < p->n_levels; i++) read_level(&l[i], Field(levels, i));
  l->paths = fields;
  for (uint32_t i = 0; i < p->n_nodes; i++) if (!read_node(n, &n[i], Field(nodes, i), l, all)) return NULL;
  for (uint32_t i = 0; i < p->n_results; i++) r[i] = Int_val(Field(results, i));
  p->nodes = n;
  p->levels = l;
  p->results = r;
  return p;
}

uint32_t count_results(const formula *p) { return p->n_results; }
uint32_t count_gates(const formula *p) { return p->n_gates; }

int needs_documents(const formula *p) {
  for (uint32_t i = 0; i < p->n_nodes; i++) if (p->nodes[i].kind == A_FIELD && p->nodes[i].level == 0 && p->nodes[i].field < 0) return 1;
  return 0;
}
