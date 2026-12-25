#include "buckets.h"

#include <errno.h>

#include "column.h"
#include "columns.h"
#include "filter.h"
#include "path.h"

/* a Buckets.t */
enum { CONTROL, COUNT, COLUMNS, COMMON, MAYBE_THERE, SURELY_ALL, ONLY };

/* A field of the measurements: a column, or something in what a bucket has for all of them. */
typedef struct {
  value path;
  int is_common;
  /* What there is of it so far: first nothing at all, then the form is that of the first value. A row that has another one has a slot. */
  int is_begun, is_passing;
  enum form form;
  uint8_t type;
  uint64_t *numbers;
  slot *slots;
  uint64_t ints[WORDS], others[WORDS];
  uint32_t reached; /* so many rows are said */
} part;

/* A bucket with rows in the batch, */
typedef struct {
  const item *bucket;
  raw columns, common;
  uint32_t from, first, rows; /* the first one there, and the first one here */
  raw *documents;             /* or NULL */
} taken;

/* which are not very many, so that a byte says which one it is. */
enum { AT_ONCE = 256 };

struct buckets {
  value series;
  arena **all;
  part *parts;
  vector *vectors;
  uint32_t n_parts, deciding;
  const item *found; /* those that are still to come, and so many rows of the first one are gone */
  uint32_t left, gone;
  size_t count;
  uint32_t n_opened;
  taken opened[AT_ONCE];
  uint8_t codes[ROWS];
  uint64_t sure[WORDS];
  int has_codes, is_plain, is_decided; /* what decides is read already */
};

static const slot nothing = { .type = ABSENT, .at = (bytes) "" };

static int is_top(value path, value name) {
  const value its = name_in(path);
  return string_size(its) == string_size(name) && memcmp(String_val(its), String_val(name), string_size(name)) == 0;
}

buckets *buckets_of(value series, value fields, uint32_t deciding, arena **all) {
  const uint32_t n = (uint32_t)Wosize_val(fields);
  const value common = Field(series, COMMON);
  buckets *b = allot(all, sizeof(buckets));
  if (!b) return NULL;
  memset(b, 0, sizeof *b);
  b->series = series;
  b->all = all;
  b->n_parts = n;
  b->deciding = deciding;
  b->parts = allot(all, n * sizeof(part) + 1);
  b->vectors = allot(all, n * sizeof(vector) + 1);
  if (!b->parts || !b->vectors) return NULL;
  memset(b->parts, 0, n * sizeof(part));
  for (uint32_t i = 0; i < n; i++) {
    b->parts[i].path = Field(fields, i);
    b->parts[i].is_common = Is_some(common) && is_top(Field(fields, i), Field(Some_val(common), 1));
  }
  return b;
}

size_t so_many_opened(const buckets *b) { return b->count; }

void begin_buckets(buckets *b, const item *found, uint32_t n) {
  b->found = found;
  b->left = n;
  b->gone = 0;
}

/* ---- one bucket ------------------------------------------------------------------------------------------------------- */

static int find_in(raw doc, value name, raw *v) {
  const int found = lookup(inside(doc), name, v);
  if (found == END) v->type = ABSENT;
  return found != BROKEN;
}

/* What is asked of it, and where its columns are. False if it is broken, or says that it has very many, which nobody puts into one. */
static int open_bucket(const buckets *b, const item *bucket, taken *to) {
  enum { BINARY_HEAD = 5, VERY_MANY = 1 << 20 };
  const value common = Field(b->series, COMMON);
  const raw doc = document(bucket);
  raw control, count, data, its = { NULL, 0, ABSENT };
  if (!find_in(doc, Field(b->series, CONTROL), &control) || !find_in(doc, Field(b->series, COLUMNS), &data)) return 0;
  if (Is_some(common) && !find_in(doc, Field(Some_val(common), 0), &its)) return 0;
  if (control.type != DOCUMENT || !find_in(control, Field(b->series, COUNT), &count)) return 0;
  const int64_t rows = count.type == INT32 ? (int32_t)load32(count.at) : 0;
  if (rows > VERY_MANY) return 0;
  *to = (taken){ .bucket = bucket, .common = its, .rows = rows > 0 && data.type == BINARY ? (uint32_t)rows : 0 };
  if (to->rows > 0) to->columns = (raw){ data.at + BINARY_HEAD, data.size - BINARY_HEAD, BINARY };
  return 1;
}

/* ---- a field of many of them ---------------------------------------------------------------------------------------------- */

static slot *slots_for(buckets *b, part *p) { return p->slots ? p->slots : (p->slots = allot(b->all, ROWS * sizeof(slot))); }

/* these rows have this one, which is no number of the form */
static int put_slots(buckets *b, part *p, uint32_t row, uint32_t rows, slot s) {
  if (!slots_for(b, p)) return 0;
  if (!p->is_begun && s.type != ABSENT && s.type != NOTHING) { p->is_begun = 1; p->form = SLOTS; }
  if (s.type == INSIDE || s.type == ODD) b->is_plain = 0;
  for (uint32_t i = row; i < row + rows; i++) p->slots[i] = s;
  if (!p->is_begun || p->form != SLOTS) for (uint32_t i = row; i < row + rows; i++) set_bit(p->others, i);
  return 1;
}

/* What a value has at the rest of a path, where so many names have led to it. */
static slot slot_in(raw v, value path, uint8_t names) {
  while ((path = rest_of(path))) {
    if (v.type == ARRAY) return (slot){ .type = INSIDE, .names = names, .size = v.size, .at = v.at };
    const int found = v.type == DOCUMENT ? lookup(inside(v), name_in(path), &v) : v.type == POINTER ? BROKEN : END;
    if (found != FOUND) return found == END ? nothing : (slot){ .type = ODD, .at = nothing.at };
    names++;
  }
  return as_slot(v);
}

/* The numbers of a run, which lie where those of these rows belong. */
static int put_numbers(buckets *b, part *p, reader *r, enum alike kind, uint32_t row, uint32_t rows, arena **made) {
  const int type = kind == INTEGERS ? INT32 : r->literal.type;
  const int is_long = type == INT32 || type == INT64 || type == DATE;
  uint64_t *numbers = p->numbers + row;
  if (rest_of(p->path)) return put_slots(b, p, row, rows, nothing);
  if (!p->is_begun && (is_long || type == DOUBLE)) {
    p->is_begun = 1;
    /* int32 among doubles are of these, whichever comes first */
    p->form = type == DOUBLE || kind == INTEGERS ? DOUBLES : LONGS;
    p->type = (uint8_t)type;
  }
  if (kind == NUMBERS && p->is_begun && p->form == LONGS && type == p->type) {
    if (type == INT32) for (uint32_t i = 0; i < rows; i++) numbers[i] = (uint64_t)(int64_t)(int32_t)numbers[i];
    return 1;
  }
  if (p->is_begun && p->form == DOUBLES && type == DOUBLE) { as_doubles(r, numbers, rows); return 1; }
  const int is_new = type == OBJECT_ID || type == TIMESTAMP;
  for (uint32_t i = 0; i < rows; i++) {
    raw v = number_at(r, kind, numbers[i]);
    if (p->is_begun && p->form == DOUBLES && type == INT32) {
      const double x = (int32_t)load32(v.at);
      memcpy(&numbers[i], &x, 8);
      set_bit(p->ints, row + i);
      continue;
    }
    if (is_new && !(v.at = keep(made, v.at, v.size))) return 0;
    if (is_new) p->is_passing = 1;
    if (!put_slots(b, p, row + i, 1, as_slot(v))) return 0;
  }
  return 1;
}

/* the column of a field in one bucket */
static int read_column(buckets *b, part *p, const taken *o, bytes column, const head *h, uint32_t name_size, arena **made) {
  reader r;
  uint32_t n;
  if (!p->numbers && !(p->numbers = allot(b->all, ROWS * sizeof(uint64_t)))) return 0;
  column_open(&r, column, h, name_size);
  for (uint32_t left = o->from; left > 0; left -= n) column_run(&r, left < ROWS ? left : ROWS, p->numbers + o->first, &n);
  for (uint32_t row = o->first, end = o->first + o->rows; row < end; row += n) {
    const enum alike kind = column_run(&r, end - row, p->numbers + row, &n);
    const int done = kind == NONE_THERE ? put_slots(b, p, row, n, nothing)
                   : kind == THE_SAME ? put_slots(b, p, row, n, slot_in(r.literal, p->path, 1))
                   : put_numbers(b, p, &r, kind, row, n, made);
    if (!done) return 0;
  }
  p->reached = o->first + o->rows;
  return 1;
}

/* One value for each bucket. */
static int read_common(buckets *b, uint32_t i) {
  slot *slots = slots_for(b, &b->parts[i]);
  if (!slots) return 0;
  for (uint32_t k = 0; k < b->n_opened; k++) {
    const raw common = b->opened[k].common;
    slots[k] = common.type == ABSENT ? nothing : slot_in(common, b->parts[i].path, 1);
    if (slots[k].type == INSIDE || slots[k].type == ODD) b->is_plain = 0;
  }
  if (b->n_opened == 1) { b->vectors[i] = (vector){ .form = SAME, .slots = slots }; return 1; }
  for (uint32_t k = 0; !b->has_codes && k < b->n_opened; k++) memset(b->codes + b->opened[k].first, (int)k, b->opened[k].rows);
  b->has_codes = 1;
  b->vectors[i] = (vector){ .form = CODES, .count = b->n_opened, .slots = slots, .codes = b->codes };
  return 1;
}

static inline int is_called(const part *p, bytes name, uint32_t size) {
  const value its = name_in(p->path);
  return string_size(its) == size && memcmp(String_val(its), name, size) == 0;
}

static int any(const uint64_t *bits, uint32_t rows) { return count_bits(bits, rows) > 0; }

/* These fields, of all rows of the batch. */
static int read_parts(buckets *b, uint32_t first, uint32_t last, uint32_t rows, arena **made) {
  for (uint32_t i = first; i < last; i++) {
    part *p = &b->parts[i];
    p->is_begun = p->is_passing = 0;
    p->reached = 0;
    memset(p->ints, 0, sizeof p->ints);
    memset(p->others, 0, sizeof p->others);
    if (p->is_common && !read_common(b, i)) return 0;
  }
  for (uint32_t k = 0; k < b->n_opened; k++) {
    const taken *o = &b->opened[k];
    const bytes end = o->columns.at + o->columns.size;
    head h;
    uint32_t name_size;
    for (bytes at = o->columns.at; column_at(at, end, &h, &name_size); at += h.size)
      for (uint32_t i = first; i < last; i++) {
        part *p = &b->parts[i];
        if (!p->is_common && is_called(p, name_of(at), name_size) && p->reached <= o->first && !read_column(b, p, o, at, &h, name_size, made)) return 0;
      }
    for (uint32_t i = first; i < last; i++) {
      part *p = &b->parts[i];
      if (p->is_common || p->reached > o->first) continue;
      if (!put_slots(b, p, o->first, o->rows, nothing)) return 0;
      p->reached = o->first + o->rows;
    }
  }
  for (uint32_t i = first; i < last; i++) {
    part *p = &b->parts[i];
    if (p->is_common) continue;
    vector v = { .form = p->is_begun ? p->form : SLOTS, .type = p->type, .passing = (uint8_t)p->is_passing, .slots = p->slots };
    if (v.form != SLOTS && any(p->others, rows)) v.others = p->others;
    if (v.form == DOUBLES) { v.doubles = (const double *)p->numbers; if (any(p->ints, rows)) v.ints = p->ints; }
    if (v.form == LONGS) v.longs = (const int64_t *)p->numbers;
    b->vectors[i] = v;
  }
  return 1;
}

/* ---- all of them ------------------------------------------------------------------------------------------------------------ */

/* nobody will ask what these are */
static void leave_out(buckets *b, uint32_t first, uint32_t last) {
  for (uint32_t i = first; i < last; i++) b->vectors[i] = (vector){ .form = SAME, .slots = &nothing };
}

int next_measurements(buckets *b, batch *to, arena **made) {
  const value maybe = Field(b->series, MAYBE_THERE), surely = Field(b->series, SURELY_ALL);
  uint32_t rows = 0;
  size_t work = 0;
  b->n_opened = 0;
  b->has_codes = 0;
  b->is_plain = 1;
  *to = (batch){ .fields = b->vectors, .sure = b->sure };
  memset(b->sure, 0, sizeof b->sure);
  while (b->left > 0 && rows < ROWS && b->n_opened < AT_ONCE && work < TOO_MUCH) {
    taken *o = &b->opened[b->n_opened];
    work += 8;
    if (b->gone == 0 && Is_some(maybe) && passes(Some_val(maybe), document(b->found), &work) == NO) { b->found++; b->left--; continue; }
    if (!open_bucket(b, b->found, o)) return MDB_CORRUPTED;
    const uint32_t left = o->rows > b->gone ? o->rows - b->gone : 0;
    /* one that does not fit comes next, unless it is larger than all the room */
    if (rows > 0 && left > ROWS - rows) break;
    o->from = b->gone;
    o->first = rows;
    o->rows = left < ROWS ? left : ROWS;
    if (o->from == 0) b->count++;
    if (o->rows > 0 && Is_some(surely) && passes(Some_val(surely), document(b->found), &work) == YES)
      for (uint32_t row = rows; row < rows + o->rows; row++) set_bit(b->sure, row);
    to->size += (size_t)((double)b->found->document.mv_size * o->rows / (o->from + left + 1));
    rows += o->rows;
    if (o->rows > 0) b->n_opened++;
    if (left > ROWS) b->gone += ROWS;
    else { b->gone = 0; b->found++; b->left--; }
  }
  to->rows = rows;
  /* of rows that count for sure nobody asks it */
  b->is_decided = count_bits(b->sure, rows) < rows;
  if (!b->is_decided) leave_out(b, 0, b->deciding);
  else if (!read_parts(b, 0, b->deciding, rows, made)) return ENOMEM;
  to->plain = b->is_plain;
  return MDB_SUCCESS;
}

int fill_measurements(buckets *b, batch *to, arena **made) {
  if (to->rows == 0) return MDB_SUCCESS;
  const uint32_t first = b->is_decided ? b->deciding : 0;
  if (any(to->chosen, to->rows)) {
    if (!read_parts(b, first, b->n_parts, to->rows, made)) return ENOMEM;
  } else leave_out(b, first, b->n_parts);
  to->plain = b->is_plain;
  return MDB_SUCCESS;
}

int find_measurement(buckets *b, uint32_t row, item *to, arena **made) {
  const value common = Field(b->series, COMMON);
  uint32_t k = 0;
  while (row >= b->opened[k].first + b->opened[k].rows) k++;
  taken *o = &b->opened[k];
  if (!o->documents) {
    const shape as = { o->common, Is_some(common) ? Field(Some_val(common), 1) : Val_unit, Field(b->series, ONLY) };
    raw *documents = allot(made, o->rows * sizeof(raw));
    if (!documents || !unpack_documents(made, o->columns, &as, o->from, o->rows, documents)) return ENOMEM;
    o->documents = documents;
  }
  const raw doc = o->documents[row - o->first];
  *to = (item){ o->bucket->key, { doc.size, (void *)doc.at }, 0 };
  return MDB_SUCCESS;
}
