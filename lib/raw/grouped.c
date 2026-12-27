#include "grouped.h"

#include <errno.h>

#include "write.h"

/* Calculation.output, and behind these what only a path can ask for: a key that is missing if it is, and nothing. */
enum origin { DOCUMENTS, SUM, AVERAGE, VALUE, ITS_ELEMENTS, DEVIATION, OF_A_SAMPLE, KEY, KEYS, CONSTANT, RANKED_ONES, AT_SHARES, KEY_IF_ANY, NOWHERE };

typedef struct output output;
struct output {
  bytes name;
  uint32_t name_size;
  enum origin origin;
  uint32_t number;     /* of the fold, or of the key */
  int64_t times;
  slot constant;
  const output *parts; /* KEYS */
  uint32_t n_parts;
  int is_single;       /* RANKED_ONES and AT_SHARES: one value and no array */
  double *shares;      /* and so many of them */
  uint32_t n_shares;
};

/* What is asked for: an output, or what is inside of its value at the rest of the path, to which so many names lead. */
typedef struct { const output *of; value rest; uint8_t names; } column;

struct grouped {
  source source;
  sequence *groups;
  uint32_t n_by;
  output *outputs;
  uint32_t n_outputs;
  const output **large;     /* those that can be large */
  uint32_t n_large;
  slot *values, *parts;     /* of the document that is being written, and of its [_id] */
  arena *made;              /* what is written for a batch */
  /* for who reads batches */
  column *columns;
  uint32_t n_columns, deciding, n;
  uint64_t first;
  const record **rows;
  slot *slots;
  vector *vectors;
  int plain;
};

static const slot nothing = { .type = ABSENT, .at = (bytes) "" }, null = { .type = NOTHING, .at = (bytes) "" };

/* ---- one value ------------------------------------------------------------------------------------------- */

static slot so_many(int64_t documents, int64_t times) {
  int64_t n;
  if (__builtin_mul_overflow(documents, times, &n)) return (slot){ .type = DOUBLE, .size = 8, .real = (double)documents * (double)times };
  return n == (int32_t)n ? (slot){ .type = INT32, .size = 4, .whole = n } : (slot){ .type = INT64, .size = 8, .whole = n };
}

/* The numbers at these shares, or null for each if there is no number at all. It is rare, and would cost all others something inside of [value_of]. */
static __attribute__((noinline)) int write_shares(grouped *g, const numbers *l, const output *o, slot *to) {
  double *found = allot(&g->made, o->n_shares * sizeof(double));
  elements all = { 0 };
  if (!found || (l->count > 0 && !numbers_at(l, o->shares, o->n_shares, found, &g->made))) return ENOMEM;
  if (o->is_single) { *to = l->count > 0 ? double_slot(found[0]) : null; return 0; }
  for (uint32_t i = 0; i < o->n_shares; i++) {
    const slot v = l->count > 0 ? double_slot(found[i]) : null;
    if (!add_element(&all, &v, 0, &g->made)) return ENOMEM;
  }
  uint8_t *at = allot(&g->made, size_of_array(&all));
  if (!at) return ENOMEM;
  *to = write_array(&all, at);
  return 0;
}

/* These answer 0, or what went wrong. */
static int write_document(grouped *g, const record *r, const output *of, uint32_t n, slot *values, slot *to);

static inline int value_of(grouped *g, const record *r, const output *o, slot *to) {
  const fold_state *s = states_of(r, g->n_by) + o->number;
  switch (o->origin) {
    case DOCUMENTS: *to = so_many(r->documents, o->times); return 0;
    case SUM: case AVERAGE: {
      decimal d;
      uint8_t *at;
      *to = total_in(&s->total, o->origin == AVERAGE, &d);
      if (to->type != DECIMAL) return 0;
      if (!(at = allot(&g->made, to->size))) return ENOMEM;
      put_decimal(at, &d);
      to->at = at;
      return 0;
    }
    case VALUE: *to = NOTHINGS & ONE_TYPE(s->value.type) ? null : s->value; return 0;
    case ITS_ELEMENTS: {
      uint8_t *at = allot(&g->made, size_of_array(&s->elements));
      if (!at) return ENOMEM;
      *to = write_array(&s->elements, at);
      return 0;
    }
    case RANKED_ONES: return write_ranking(&s->ranking, o->is_single, &g->made, to) ? 0 : ENOMEM;
    case AT_SHARES: return write_shares(g, &s->numbers, o, to);
    case DEVIATION: case OF_A_SAMPLE: *to = deviation_in(&s->moments, o->origin == OF_A_SAMPLE); return 0;
    case KEY: case KEY_IF_ANY: *to = value_of_key(r, o->number); if (to->type == ABSENT && o->origin == KEY) *to = null; return 0;
    case KEYS: return write_document(g, r, o->parts, o->n_parts, g->parts, to);
    case CONSTANT: *to = o->constant; return 0;
    default: *to = nothing; return 0;
  }
}

/* One without what is missing. */
static int write_document(grouped *g, const record *r, const output *of, uint32_t n, slot *values, slot *to) {
  size_t size = NO_FIELDS;
  for (uint32_t k = 0; k < n; k++) {
    const int rc = value_of(g, r, &of[k], &values[k]);
    if (rc) return rc;
    size += size_with_name(of[k].name_size, &values[k]);
  }
  if (size > INT32_MAX) return EFBIG;
  uint8_t *at = allot(&g->made, size);
  if (!at) return ENOMEM;
  uint8_t *end = at + 4;
  for (uint32_t k = 0; k < n; k++) if (values[k].type != ABSENT) end = write_field(end, of[k].name, of[k].name_size, &values[k]);
  *to = written(at, end, DOCUMENT);
  return 0;
}

/* What is there at the rest of the path, as gather.h has it of a document. */
static slot inside_of(grouped *g, const slot *s, const column *c) {
  uint8_t room[8];
  raw v = as_raw(s, room);
  value path = c->rest;
  uint8_t names = c->names;
  if (follow(&path, &v)) {
    if (!path) return v.type == ABSENT ? nothing : as_slot(v);
    for (value all = c->rest; all != path; all = rest_of(all)) names++;
    g->plain = 0;
    return (slot){ .type = INSIDE, .names = names, .size = v.size, .at = v.at };
  }
  g->plain = 0;
  return (slot){ .type = ODD, .at = nothing.at };
}

/* ---- as a source ------------------------------------------------------------------------------------------ */

static int fill(grouped *g, uint32_t from, uint32_t to, const uint64_t *rows) {
  for (uint32_t i = from; i < to; i++) {
    const column *c = &g->columns[i];
    slot *slots = g->slots + (size_t)i * GIVEN;
    for_each_row(row, rows, g->n) {
      const int rc = value_of(g, g->rows[row], c->of, &slots[row]);
      if (rc) return rc;
      if (c->rest) slots[row] = inside_of(g, &slots[row], c);
    }
  }
  return MDB_SUCCESS;
}

static size_t size_in(const grouped *g, const record *r) {
  size_t size = r->size;
  for (uint32_t k = 0; k < g->n_by; k++) if (!is_short(r->keys[k].type)) size += r->keys[k].size;
  for (uint32_t k = 0; k < g->n_large; k++) {
    const fold_state *s = states_of(r, g->n_by) + g->large[k]->number;
    const enum origin origin = g->large[k]->origin;
    size += origin == VALUE ? s->value.size : origin == RANKED_ONES ? size_of_ranking(&s->ranking) : size_of_array(&s->elements);
  }
  return size;
}

static void let_made_go(grouped *g) { forget(g->made); g->made = NULL; }

static int next_batch(source *s, batch *b) {
  grouped *g = (grouped *)s;
  size_t size = 0;
  uint64_t all[WORDS];
  let_made_go(g);
  g->first += g->n;
  for (g->n = 0; g->n < GIVEN && size < BYTES && (g->rows[g->n] = g->groups->next(g->groups)); g->n++) size += size_in(g, g->rows[g->n]);
  if (g->n == 0) return MDB_NOTFOUND;
  set_all(all, g->n);
  g->plain = 1;
  *b = (batch){ .rows = g->n, .passing = 1, .size = size, .first = g->first, .fields = g->vectors };
  const int rc = fill(g, 0, g->deciding, all);
  b->plain = g->plain;
  return rc;
}

static int fill_batch(source *s, batch *b) {
  grouped *g = (grouped *)s;
  const int rc = fill(g, g->deciding, g->n_columns, b->chosen);
  b->plain = g->plain;
  return rc;
}

static int write_one(grouped *g, const record *r, item *to) {
  slot doc;
  const int rc = write_document(g, r, g->outputs, g->n_outputs, g->values, &doc);
  if (!rc) *to = (item){ .document = { doc.size, (void *)doc.at }, .sure = 1 };
  return rc;
}

static int find_document(source *s, uint32_t row, item *to) {
  grouped *g = (grouped *)s;
  return write_one(g, g->rows[row], to);
}

static int keep_group(source *s, uint32_t row, buffer *to) { return put(to, &((grouped *)s)->rows[row], sizeof(record *)) ? 0 : ENOMEM; }

source *source_of(grouped *g) { return &g->source; }

/* ---- the documents ------------------------------------------------------------------------------------------ */

int next_written(grouped *g, item *found, uint32_t *n) {
  size_t size = 0;
  let_made_go(g);
  const record *r;
  for (*n = 0; *n < GIVEN && size < BYTES && (r = g->groups->next(g->groups)); size += found[(*n)++].document.mv_size) {
    const int rc = write_one(g, r, &found[*n]);
    if (rc) return rc;
  }
  return 0;
}

int have_arrays(const grouped *g) {
  uint32_t k = 0;
  while (k < g->n_outputs && g->outputs[k].origin != ITS_ELEMENTS && g->outputs[k].origin != RANKED_ONES && g->outputs[k].origin != AT_SHARES) k++;
  return k < g->n_outputs;
}

/* ---- what is asked ------------------------------------------------------------------------------------------- */

static output named(value name) { return (output){ .name = (bytes)String_val(name), .name_size = (uint32_t)string_size(name) }; }

/* Of several what is missing is left out. */
static int read_parts(output *o, value list, arena **to) {
  output *parts = allot(to, (o->n_parts = length(list)) * sizeof(output));
  if (!parts) return 0;
  o->parts = parts;
  for (uint32_t k = 0; k < o->n_parts; k++, list = Field(list, 1)) {
    parts[k] = named(Field(Field(list, 0), 0));
    parts[k].origin = o->n_parts == 1 ? KEY : KEY_IF_ANY;
    parts[k].number = (uint32_t)Long_val(Field(Field(list, 0), 1));
  }
  return 1;
}

static int read_shares(output *o, value list, arena **to) {
  if (!(o->shares = allot(to, (o->n_shares = length(list)) * sizeof(double)))) return 0;
  for (uint32_t k = 0; k < o->n_shares; k++, list = Field(list, 1)) o->shares[k] = Double_val(Field(list, 0));
  return 1;
}

static int read_output(output *o, value v, arena **to) {
  const value what = Field(v, 1), of = Argument(what);
  *o = named(Field(v, 0));
  o->origin = (enum origin)Tag_val(what);
  if (o->origin == KEYS) return read_parts(o, of, to);
  if (o->origin == RANKED_ONES || o->origin == AT_SHARES) o->is_single = Bool_val(Field(what, 1));
  if (o->origin == AT_SHARES && !read_shares(o, Field(what, 2), to)) return 0;
  if (o->origin == DOCUMENTS) o->times = Long_val(of);
  else if (o->origin != CONSTANT) o->number = (uint32_t)Long_val(of);
  else {
    rest r = inside((raw){ (bytes)String_val(of), (uint32_t)string_size(of), DOCUMENT });
    field f;
    o->constant = next(&r, &f) == FOUND ? as_slot(f.value) : null;
  }
  return 1;
}

static const output nowhere = { .origin = NOWHERE };

static const output *output_with(const output *all, uint32_t n, value name) {
  for (uint32_t k = 0; k < n; k++)
    if (all[k].name_size == string_size(name) && memcmp(all[k].name, String_val(name), all[k].name_size) == 0) return &all[k];
  return &nowhere;
}

/* A part of the [_id] has no document around it that would have to be written. */
static column column_at(const grouped *g, value path) {
  column c = { output_with(g->outputs, g->n_outputs, name_in(path)), rest_of(path), 1 };
  if (c.of->origin == KEYS && c.rest) c = (column){ output_with(c.of->parts, c.of->n_parts, name_in(c.rest)), rest_of(c.rest), 2 };
  return c;
}

static int read_outputs(grouped *g, value outputs, arena **to) {
  uint32_t most = 0;
  g->n_outputs = (uint32_t)Wosize_val(outputs);
  if (!(g->outputs = allot(to, g->n_outputs * sizeof(output))) || !(g->large = allot(to, g->n_outputs * sizeof(output *)))) return 0;
  for (uint32_t k = 0; k < g->n_outputs; k++) {
    output *o = &g->outputs[k];
    if (!read_output(o, Field(outputs, k), to)) return 0;
    if (o->n_parts > most) most = o->n_parts;
    if (o->origin == VALUE || o->origin == ITS_ELEMENTS || o->origin == RANKED_ONES) g->large[g->n_large++] = o;
  }
  return (g->values = allot(to, g->n_outputs * sizeof(slot))) && (g->parts = allot(to, most * sizeof(slot)));
}

grouped *grouped_of(sequence *groups, uint32_t n_by, value outputs, value paths, uint32_t deciding, arena **to) {
  grouped *g = allot(to, sizeof(grouped));
  if (!g) return NULL;
  *g = (grouped){ .source = { next_batch, fill_batch, find_document, keep_group, sizeof(record *) }, .groups = groups, .n_by = n_by, .deciding = deciding };
  if (paths) g->n_columns = (uint32_t)Wosize_val(paths);
  if (!read_outputs(g, outputs, to)) return NULL;
  if (!paths) return g;
  g->columns = allot(to, g->n_columns * sizeof(column));
  g->vectors = allot(to, g->n_columns * sizeof(vector));
  g->slots = allot(to, (size_t)g->n_columns * GIVEN * sizeof(slot));
  g->rows = allot(to, GIVEN * sizeof(record *));
  if (!g->columns || !g->vectors || !g->slots || !g->rows) return NULL;
  memset(g->slots, 0, (size_t)g->n_columns * GIVEN * sizeof(slot));
  for (uint32_t i = 0; i < g->n_columns; i++) {
    g->columns[i] = column_at(g, Field(paths, i));
    g->vectors[i] = (vector){ .form = SLOTS, .slots = g->slots + (size_t)i * GIVEN };
  }
  return g;
}

void forget_grouped(grouped *g) { if (g) forget(g->made); }
