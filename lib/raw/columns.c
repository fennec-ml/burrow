/* Documents that are alike as columns, and back again. */

#include "columns.h"

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>

#include "column.h"
#include "filter.h"
#include "hash.h"
#include "held.h"
#include "key.h"
#include "scan.h"

/* ---- writing ------------------------------------------------------------------------------------------ */

/* Each column by itself, for all of them grow. [slots] has twice as many places as there is room for columns, and says at the hash of a name
   which one it is, as its number and one more. */
typedef struct { buffer bytes; uint32_t name_size; } column;
typedef struct { column *at; uint32_t count, room, *slots; } columns;

static int is_called(const column *c, bytes name, uint32_t size) { return c->name_size == size && memcmp(name_of(c->bytes.at), name, size) == 0; }

/* where the column of this name is, or 0 where it goes */
static uint32_t *slot_of(const columns *c, bytes name, uint32_t size) {
  const uint32_t mask = 2 * c->room - 1;
  uint32_t i = (uint32_t)hash(name, size) & mask;
  while (c->slots[i] && !is_called(&c->at[c->slots[i] - 1], name, size)) i = (i + 1) & mask;
  return &c->slots[i];
}

static int make_room(columns *c) {
  const uint32_t room = c->room ? 2 * c->room : 8;
  column *at = realloc(c->at, room * sizeof(column));
  if (!at) return 0;
  c->at = at;
  uint32_t *slots = calloc(2 * room, sizeof(uint32_t));
  if (!slots) return 0;
  free(c->slots);
  c->slots = slots, c->room = room;
  for (uint32_t i = 0; i < c->count; i++) *slot_of(c, name_of(at[i].bytes.at), at[i].name_size) = i + 1;
  return 1;
}

static column *new_column(columns *c, bytes name, uint32_t name_size) {
  if (c->count == c->room && !make_room(c)) return NULL;
  *slot_of(c, name, name_size) = c->count + 1;
  c->at[c->count] = (column){ { NULL, 0, 0 }, name_size };
  return &c->at[c->count++];
}

static int read_columns(columns *c, bytes p, bytes end) {
  head h;
  uint32_t name_size;
  for (; column_at(p, end, &h, &name_size); p += h.size) {
    column *to = new_column(c, name_of(p), name_size);
    if (!to || !put(&to->bytes, p, h.size)) return 0;
  }
  return 1;
}

/* In one document after the other the fields come in the same order: it is most likely the one at [likely]. */
static column *column_of(columns *c, uint32_t likely, bytes name, uint32_t size) {
  if (likely < c->count && is_called(&c->at[likely], name, size)) return &c->at[likely];
  const uint32_t known = c->count ? *slot_of(c, name, size) : 0;
  if (known) return &c->at[known - 1];
  column *made = new_column(c, name, size);
  return made && column_begin(&made->bytes, name, size) ? made : NULL;
}

static int add_document(columns *c, uint32_t row, raw doc) {
  rest r = inside(doc);
  field f;
  uint32_t likely = 0;
  while (next(&r, &f) == FOUND) {
    column *to = column_of(c, likely, f.name, f.name_size);
    if (!to || !column_add(&to->bytes, row, f.value)) return 0;
    likely = (uint32_t)(to - c->at) + 1;
  }
  return 1;
}

static void forget_columns(columns *c) {
  for (uint32_t i = 0; i < c->count; i++) free(c->at[i].bytes.at);
  free(c->at);
  free(c->slots);
}

/* The columns of so many documents, and more of them, as BSON, behind these. */
value burrow_columns_append(value old, value rows, value documents) {
  CAMLparam3(old, rows, documents);
  CAMLlocal1(all);
  columns c = { NULL, 0, 0, NULL };
  bytes from = (bytes)String_val(old);
  int done = read_columns(&c, from, from + string_size(old));
  uint32_t row = (uint32_t)Long_val(rows);
  size_t size = 0;
  for (value l = documents; done && l != Val_emptylist; l = Field(l, 1)) {
    value doc = Field(l, 0);
    done = add_document(&c, row++, (raw){ (bytes)String_val(doc), (uint32_t)string_size(doc), DOCUMENT });
  }
  if (!done) { forget_columns(&c); caml_raise_out_of_memory(); }
  for (uint32_t i = 0; i < c.count; i++) size += c.at[i].bytes.size;
  all = caml_alloc_string(size);
  uint8_t *to = Bytes_val(all);
  for (uint32_t i = 0; i < c.count; i++) {
    memcpy(to, c.at[i].bytes.at, c.at[i].bytes.size);
    to += c.at[i].bytes.size;
  }
  forget_columns(&c);
  CAMLreturn(all);
}

/* ---- reading -------------------------------------------------------------------------------------------- */

typedef struct { reader values; bytes name; uint32_t name_size; } source;

/* where the documents of a bucket lie until those of the next one come */
typedef struct { buffer documents; item *items; source *sources; uint32_t room, sources_room, count; } area;

enum { BINARY_HEAD = 5 };

#define Area_val(v) ((area *)Nativeint_val(v))

value burrow_columns_open(value unit) {
  area *a = calloc(1, sizeof(area));
  if (!a) caml_raise_out_of_memory();
  (void)unit;
  return caml_copy_nativeint((intnat)a);
}

static void forget_area(area *a) {
  free(a->documents.at);
  free(a->items);
  free(a->sources);
}

value burrow_columns_close(value v) {
  area *a = Area_val(v);
  forget_area(a);
  free(a);
  return Val_unit;
}

static int is_named(bytes name, uint32_t size, value s) { return string_size(s) == size && memcmp(name, String_val(s), size) == 0; }

/* [only]: a list of names, or none for all of them */
static int is_wanted(bytes name, uint32_t size, value only) {
  if (Is_none(only)) return 1;
  for (value l = Some_val(only); l != Val_emptylist; l = Field(l, 1))
    if (is_named(name, size, Field(l, 0))) return 1;
  return 0;
}

/* so many and one more, or NULL */
static void *one_more(void *at, uint32_t *room, uint32_t count, size_t each) {
  if (count < *room) return at;
  uint32_t more = 2 * count + 8;
  void *to = realloc(at, more * each);
  if (to) *room = more;
  return to;
}

static source *new_source(area *a, bytes name, uint32_t name_size) {
  source *sources = one_more(a->sources, &a->sources_room, a->count, sizeof(source));
  if (!sources) return NULL;
  a->sources = sources;
  source *s = &sources[a->count++];
  s->name = name;
  s->name_size = name_size;
  return s;
}

/* The columns that are wanted, and behind the first one, which is the time, what all rows have in common, by its name. */
static int open_sources(area *a, bytes p, bytes end, raw common, value common_name, value only) {
  head h;
  uint32_t name_size;
  a->count = 0;
  for (int first = 1; column_at(p, end, &h, &name_size); p += h.size, first = 0) {
    if (is_wanted(name_of(p), name_size, only)) {
      source *s = new_source(a, name_of(p), name_size);
      if (!s) return 0;
      column_open(&s->values, p, &h, name_size);
    }
    if (first && common.type != ABSENT && is_wanted((bytes)String_val(common_name), (uint32_t)string_size(common_name), only)) {
      source *s = new_source(a, (bytes)String_val(common_name), (uint32_t)string_size(common_name));
      if (!s) return 0;
      column_same(&s->values, common);
    }
  }
  return 1;
}

static int put_document(area *a) {
  buffer *b = &a->documents;
  const size_t start = b->size;
  if (!more(b, 4)) return 0;
  for (uint32_t i = 0; i < a->count; i++) {
    source *s = &a->sources[i];
    raw v = column_next(&s->values);
    if (v.type == ABSENT) continue;
    uint8_t *p = more(b, 2 + s->name_size + v.size);
    if (!p) return 0;
    *p = v.type;
    memcpy(p + 1, s->name, s->name_size + 1);
    memcpy(p + 2 + s->name_size, v.at, v.size);
  }
  if (!put(b, "", 1)) return 0;
  const uint32_t size = little32((uint32_t)(b->size - start));
  memcpy(b->at + start, &size, 4);
  return 1;
}

/* All that pass the test, one behind the other. Their places are offsets until no more come. */
static int put_documents(area *a, uint32_t rows, value test, uint32_t *found) {
  size_t work = 0;
  *found = 0;
  a->documents.size = 0;
  for (uint32_t row = 0; row < rows; row++) {
    const size_t start = a->documents.size;
    if (!put_document(a)) return 0;
    const raw doc = { a->documents.at + start, (uint32_t)(a->documents.size - start), DOCUMENT };
    const enum answer passed = Is_none(test) ? YES : passes(Some_val(test), doc, &work);
    if (passed == NO) { a->documents.size = start; continue; }
    item *items = one_more(a->items, &a->room, *found, sizeof(item));
    if (!items) return 0;
    a->items = items;
    items[(*found)++] = (item){ { 0, NULL }, { doc.size, (void *)start }, passed == YES };
  }
  for (uint32_t i = 0; i < *found; i++) a->items[i].document.mv_data = a->documents.at + (size_t)a->items[i].document.mv_data;
  return 1;
}

int unpack_documents(arena **all, raw columns, const shape *as, uint32_t from, uint32_t rows, raw *to) {
  area a = { { NULL, 0, 0 }, NULL, NULL, 0, 0, 0 };
  buffer *b = &a.documents;
  int done = open_sources(&a, columns.at, columns.at + columns.size, as->common, as->name, as->only);
  for (uint32_t i = 0; done && i < a.count; i++) for (uint32_t row = 0; row < from; row++) column_next(&a.sources[i].values);
  for (uint32_t row = 0; done && row < rows; row++) {
    const size_t start = b->size;
    done = put_document(&a);
    to[row] = (raw){ NULL, (uint32_t)(b->size - start), DOCUMENT };
  }
  bytes at = done && rows > 0 ? keep(all, b->at, b->size) : NULL;
  forget_area(&a);
  if (!done || (rows > 0 && !at)) return 0;
  for (uint32_t row = 0; row < rows; at += to[row++].size) to[row].at = at;
  return 1;
}

/* The documents of a Raw.t: its key is theirs as well. [from] is a Columns.packed. */
value burrow_columns_documents(value v, value packed, value from, value only, value test) {
  area *a = Area_val(v);
  const item bucket = item_of(packed);
  const value common = Field(from, 2);
  raw data, same = { NULL, 0, ABSENT };
  uint32_t found = 0;
  if (lookup(inside(document(&bucket)), Field(from, 1), &data) != FOUND || data.type != BINARY) return Val_emptylist;
  if (Is_some(common) && lookup(inside(document(&bucket)), Field(Some_val(common), 0), &same) != FOUND) same.type = ABSENT;
  if (!open_sources(a, data.at + BINARY_HEAD, data.at + data.size, same, Is_some(common) ? Field(Some_val(common), 1) : Val_unit, only)
      || !put_documents(a, (uint32_t)Long_val(Field(from, 0)), test, &found))
    caml_raise_out_of_memory();
  for (uint32_t i = 0; i < found; i++) a->items[i].key = bucket.key;
  return raw_list(a->items, found);
}

/* These fields of all rows, as an array of BSON. Its elements have no names, for nobody asks for them. */
value burrow_columns_rows(value columns, value rows, value only) {
  CAMLparam3(columns, rows, only);
  CAMLlocal1(all);
  area a = { { NULL, 0, 0 }, NULL, NULL, 0, 0, 0 };
  buffer *b = &a.documents;
  const bytes from = (bytes)String_val(columns);
  const uint8_t element[] = { DOCUMENT, 0 };
  int done = open_sources(&a, from, from + string_size(columns), (raw){ NULL, 0, ABSENT }, Val_unit, only) && more(b, 4);
  for (intnat row = Long_val(rows); done && row > 0; row--) done = put(b, element, sizeof element) && put_document(&a);
  if (!done || !put(b, "", 1)) { forget_area(&a); caml_raise_out_of_memory(); }
  const uint32_t size = little32((uint32_t)b->size);
  memcpy(b->at, &size, 4);
  all = caml_alloc_initialized_string(b->size, (const char *)b->at);
  forget_area(&a);
  CAMLreturn(all);
}
