/* See filling.mli. */

#define _GNU_SOURCE
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/signals.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/mman.h>
#include <unistd.h>

#include "arena.h"
#include "compare.h"
#include "env.h"
#include "hash.h"
#include "key.h"
#include "place.h"
#include "scan.h"

enum { MOST_FIELDS = 32, BITS = 30 /* as in Path */, LONGEST = 1400, WHOLE = LONGEST - 16, LONGEST_ID = 500 /* as in Index */, AT_ONCE = 8192, WRITTEN_AT_ONCE = 1 << 18 };

/* An entry is a key and, behind it, the id of its document, from [at] on in all of them. [start]: eight bytes, from a depth on. */
typedef struct { uint64_t start; uint32_t at; uint16_t size, id_size : 15, gone : 1; } made;

typedef struct { const uint8_t *at; uint32_t size, id_size; } pair; /* the same, wherever it is */

/* sorted entries in the file, each behind its two sizes */
typedef struct { const uint8_t *at, *end; uint64_t start; pair now; } run;

typedef struct { uint64_t hash; const uint8_t *id; size_t size; } left;

typedef struct {
  buffer keys;
  made *all;
  size_t count, room, at; /* at: how many of them are put down */
  int file;
  size_t *ends, runs_room; /* where each run ends in the file */
  size_t runs_count;
  uint8_t *mapped;
  run *runs; /* those that are not through, as a heap: the one with the least entry comes first */
  size_t runs_left;
  pair now; /* the last one that was looked at while they are put down */
  uint8_t last[LONGEST_ID];
  size_t last_size;
  uint32_t arrays[MOST_FIELDS]; /* of each field, as Path.arrays */
  size_t count_before; /* and these two before the last document */
  uint32_t arrays_before[MOST_FIELDS];
  left *left; /* a table by hash, at most half full */
  size_t left_count, left_room;
  arena *left_ids;
} filling;

#define Filling_val(v) (*(filling **)Data_custom_val(v))

static void clear(filling *f) {
  if (f->mapped) munmap(f->mapped, f->ends[f->runs_count - 1]);
  if (f->file >= 0) close(f->file);
  free(f->runs);
  free(f->ends);
  free(f->keys.at);
  free(f->all);
  f->keys = (buffer){ NULL, 0, 0 }, f->now = (pair){ NULL, 0, 0 };
  f->all = NULL, f->ends = NULL, f->runs = NULL, f->mapped = NULL, f->file = -1;
  f->count = f->room = f->at = f->runs_count = f->runs_room = f->runs_left = 0;
}

static void finalize(value v) {
  filling *f = Filling_val(v);
  clear(f);
  forget(f->left_ids);
  free(f->left);
  free(f);
}

static struct custom_operations operations = {
  "burrow.filling", finalize, custom_compare_default, custom_hash_default, custom_serialize_default, custom_deserialize_default,
  custom_compare_ext_default, custom_fixed_length_default };

value burrow_filling_create(value unit) {
  filling *f = calloc(1, sizeof(filling));
  if (!f) caml_raise_out_of_memory();
  f->file = -1;
  value v = caml_alloc_custom(&operations, sizeof(filling *), 0, 1);
  Filling_val(v) = f;
  return v;
}

value burrow_filling_clear(value v) { clear(Filling_val(v)); return Val_unit; }
value burrow_filling_count(value v) { return Val_long(Filling_val(v)->count); }
value burrow_filling_bytes(value v) { return Val_long(Filling_val(v)->keys.size + Filling_val(v)->count * sizeof(made)); }

/* only so many of the entries, and nothing of one that is not whole */
static void go_back(filling *f, size_t count) {
  f->count = count;
  f->keys.size = count ? f->all[count - 1].at + f->all[count - 1].size : 0;
}

value burrow_filling_keep(value v, value count) { go_back(Filling_val(v), Long_val(count)); return Val_unit; }

/* ---- the entries of a document ---------------------------------------------------------------------------- */

static uint64_t eight(const uint8_t *key, uint32_t size, uint32_t depth) {
  uint64_t n = 0;
  if (size >= depth + 8) memcpy(&n, key + depth, 8);
  else if (size > depth) memcpy(&n, key + depth, size - depth);
  return big64(n);
}

static int append(buffer *b, const void *p, size_t n) {
  if (b->size + n > b->room) {
    size_t room = 2 * (b->size + n) + 1024;
    uint8_t *at = realloc(b->at, room);
    if (!at) return 0;
    b->at = at, b->room = room;
  }
  memcpy(b->at + b->size, p, n);
  b->size += n;
  return 1;
}

/* its key is at the end of the others already; false without memory */
static int add(filling *f, size_t from, const void *id, size_t id_size) {
  if (f->count == f->room) {
    size_t room = f->room ? 2 * f->room : 1024;
    made *more = realloc(f->all, room * sizeof(made));
    if (!more) return 0;
    f->all = more, f->room = room;
  }
  if (!append(&f->keys, id, id_size) || f->keys.size > UINT32_MAX) return 0;
  size_t size = f->keys.size - from;
  f->all[f->count++] = (made){ eight(f->keys.at + from, size, 0), from, size, id_size, 0 };
  return 1;
}

enum way { ENDS, OPENS, UNKNOWN_WAY };

/* the value at the end of a path, unless an array is on the way */
static enum way follow(value path, raw v, raw *found, int *there) {
  for (;;) {
    raw x;
    if (v.type == ARRAY) return has_number(path) ? UNKNOWN_WAY : OPENS;
    int is = v.type == DOCUMENT ? lookup(inside(v), Field(path, 0), &x) : END;
    if (is == BROKEN) return UNKNOWN_WAY;
    if (is == END) { *found = (raw){ v.at, 0, NOTHING }; return ENDS; }
    if (!Is_some(Field(path, 2))) { *found = x; *there = 1; return ENDS; }
    path = Some_val(Field(path, 2));
    v = x;
  }
}

static int has_bits(value path) {
  int names = 1;
  while (Is_some(Field(path, 2))) path = Some_val(Field(path, 2)), names++;
  return names <= BITS;
}

/* Path.arrays, but for a number in the path, and one of more names than have a bit */
static uint32_t arrays_at(value path, raw v, uint32_t bit) {
  raw x;
  if (v.type != DOCUMENT || lookup(inside(v), Field(path, 0), &x) != FOUND) return 0;
  value more = Field(path, 2);
  if (x.type != ARRAY) return Is_some(more) ? arrays_at(Some_val(more), x, 2 * bit) : 0;
  if (Is_some(more)) {
    rest r = inside(x);
    field f;
    while (next(&r, &f) == FOUND) bit |= arrays_at(Some_val(more), f.value, 2 * (bit & -bit));
  }
  return bit;
}

static int put_down(buffer *b, raw v, int down) {
  size_t from = b->size;
  if (!encode(b, v)) return 0;
  if (down) for (size_t i = from; i < b->size; i++) b->at[i] = ~b->at[i];
  return 1;
}

/* [cell]: of the place in field [place], already as it is in the key */
typedef struct { filling *f; raw *values; int *down; uint32_t fields, open, place; uint64_t cell; int may_be_empty; const item *found; } product;

/* one entry, for this value of the field that has several */
static int entry_with(void *context, raw v) {
  product *p = context;
  buffer *keys = &p->f->keys;
  size_t from = keys->size;
  if (v.type == ABSENT && !p->may_be_empty) return 1;
  for (uint32_t i = 0; i < p->fields; i++)
    if (!(i == p->place ? append(keys, &p->cell, CELL) : put_down(keys, i == p->open ? v : p->values[i], p->down[i]))) return 0;
  return keys->size - from < WHOLE && add(p->f, from, p->found->key.mv_data, p->found->key.mv_size);
}

/* what the entries of an index are made of, as in filling.ml */
typedef struct { value fields; int sparse; frame frame; } kind;
static kind kind_of(value v) { return (kind){ Field(v, 0), Bool_val(Field(v, 1)), frame_of(Field(v, 2)) }; }

/* whether this can be done here: two arrays, long keys, what [encode] does not know, and places that are more than a point are for
   Index.entries */
static int take_one(filling *f, const kind *kind, const item *found) {
  raw values[MOST_FIELDS], doc = document(found);
  int down[MOST_FIELDS], there = 0;
  uint32_t n = 0, open = MOST_FIELDS, place = MOST_FIELDS;
  uint64_t cell = 0;
  value open_path = Val_unit;
  for (value l = kind->fields; l != Val_emptylist; l = Field(l, 1), n++) {
    value field = Field(l, 0);
    if (n == MOST_FIELDS) return 0;
    down[n] = Bool_val(Field(field, 2));
    enum way way = follow(Field(field, 1), doc, &values[n], &there);
    if (way == UNKNOWN_WAY) return 0;
    if (Bool_val(Field(field, 3))) {
      if (way == OPENS || place < MOST_FIELDS) return 0;
      if (values[n].type != NOTHING && !cell_of(&kind->frame, values[n], &cell)) return 0;
      place = n;
    } else if (way == OPENS || values[n].type == ARRAY) {
      open_path = Field(field, 1);
      if (open < MOST_FIELDS || kind->frame.on_plane || !has_bits(open_path)) return 0;
      open = n;
    }
  }
  if (place < MOST_FIELDS && !cell) return 1;
  product p = { f, values, down, n, open, place, big64(cell), !kind->sparse || there, found };
  size_t before = f->count;
  if (open == MOST_FIELDS) return !p.may_be_empty || entry_with(&p, values[0]);
  if (!values_at(open_path, doc, entry_with, &p)) return 0;
  if (f->count > before) f->arrays[open] |= arrays_at(open_path, doc, 1);
  return 1;
}

/* the batch of a scan; what is not decided stays in it */
value burrow_filling_take(value v, value from, value of) {
  filling *f = Filling_val(v);
  const kind kind = kind_of(of);
  batch *all = batch_of(from);
  if (all->count > 0) {
    const MDB_val *key = &all->items[all->count - 1].key;
    f->last_size = key->mv_size;
    memcpy(f->last, key->mv_data, key->mv_size);
  }
  uint32_t left = 0;
  for (uint32_t i = 0; i < all->count; i++) {
    const item *found = &all->items[i];
    size_t before = f->count;
    if (kind.fields != Val_emptylist && found->sure && take_one(f, &kind, found)) continue;
    go_back(f, before);
    all->items[left++] = *found;
  }
  all->count = left;
  return Val_unit;
}

value burrow_filling_taken(value v) { return Val_long(Filling_val(v)->count - Filling_val(v)->count_before); }

value burrow_filling_back(value v) {
  filling *f = Filling_val(v);
  go_back(f, f->count_before);
  memcpy(f->arrays, f->arrays_before, sizeof f->arrays);
  return Val_unit;
}

value burrow_filling_take_new(value v, value of, value id, value encoded) {
  filling *f = Filling_val(v);
  const kind kind = kind_of(of);
  const item found = { { string_size(id), (void *)String_val(id) }, { string_size(encoded), (void *)String_val(encoded) }, 1 };
  f->count_before = f->count;
  memcpy(f->arrays_before, f->arrays, sizeof f->arrays);
  if (kind.fields != Val_emptylist && take_one(f, &kind, &found)) return Val_true;
  burrow_filling_back(v);
  return Val_false;
}

value burrow_filling_last(value v) {
  CAMLparam1(v);
  value last = caml_alloc_string(Filling_val(v)->last_size);
  memcpy(Bytes_val(last), Filling_val(v)->last, Filling_val(v)->last_size);
  CAMLreturn(last);
}

value burrow_filling_add(value v, value key, value id) {
  filling *f = Filling_val(v);
  size_t from = f->keys.size;
  if (!append(&f->keys, String_val(key), string_size(key)) || !add(f, from, String_val(id), string_size(id))) caml_raise_out_of_memory();
  return Val_unit;
}

value burrow_filling_lose(value v, value key, value id) {
  burrow_filling_add(v, key, id);
  Filling_val(v)->all[Filling_val(v)->count - 1].gone = 1;
  return Val_unit;
}

value burrow_filling_arrays(value v, value fields) {
  CAMLparam1(v);
  CAMLlocal2(all, more);
  uint32_t any = 0;
  all = Val_emptylist;
  for (intnat i = Long_val(fields); i-- > 0;) {
    uint32_t arrays = Filling_val(v)->arrays[i];
    any |= arrays;
    more = all;
    all = caml_alloc_small(2, 0);
    Field(all, 0) = Val_long(arrays);
    Field(all, 1) = more;
  }
  CAMLreturn(any ? all : Val_emptylist);
}

/* ---- sorting ---------------------------------------------------------------------------------------------- */

static int before(const uint8_t *keys, const made *a, const made *b, uint32_t depth) {
  if (a->start != b->start) return a->start < b->start;
  if (a->size <= depth || b->size <= depth) return a->size < b->size;
  return compare_text(keys + a->at + depth, a->size - depth, keys + b->at + depth, b->size - depth) < 0;
}

static inline void swap(made *a, made *b) { made t = *a; *a = *b; *b = t; }
static inline uint64_t middle(uint64_t a, uint64_t b, uint64_t c) { return a < b ? (b < c ? b : a < c ? c : a) : (a < c ? a : b < c ? c : b); }

/* From places that nobody can foresee: there are no data that take long. */
static uint64_t pivot(const made *a, size_t n) {
  uint64_t of[9], at = burrow_seed ^ n;
  for (int i = 0; i < 9; i++) of[i] = a[mix(at += 0x9e3779b97f4a7c15ull, 0xd6e8feb86659fd93ull) % n].start;
  return middle(middle(of[0], of[1], of[2]), middle(of[3], of[4], of[5]), middle(of[6], of[7], of[8]));
}

/* Quicksort by eight bytes at a time. Those with the same eight go on with the next. */
static void sort(const uint8_t *keys, made *a, size_t n, uint32_t depth) {
  while (n > 16) {
    size_t sorted = 1;
    while (sorted < n && !before(keys, &a[sorted], &a[sorted - 1], depth)) sorted++;
    if (sorted == n) return;
    uint64_t p = pivot(a, n);
    size_t low = 0, at = 0, high = n;
    while (at < high) {
      if (a[at].start < p) swap(&a[low++], &a[at++]);
      else if (a[at].start > p) swap(&a[at], &a[--high]);
      else at++;
    }
    sort(keys, a, low, depth);
    sort(keys, a + high, n - high, depth);
    a += low;
    n = high - low;
    depth += 8;
    int more = 0;
    for (size_t i = 0; i < n; i++) {
      a[i].start = eight(keys + a[i].at, a[i].size, depth);
      more |= a[i].size > depth;
    }
    if (!more) return;
  }
  for (size_t i = 1; i < n; i++)
    for (size_t j = i; j > 0 && before(keys, &a[j], &a[j - 1], depth); j--) swap(&a[j], &a[j - 1]);
}

/* ---- more than there is room for -------------------------------------------------------------------------- */

static int write_all(int file, const buffer *b) {
  for (size_t done = 0; done < b->size;) {
    ssize_t n = write(file, b->at + done, b->size - done);
    if (n >= 0) done += n;
    else if (errno != EINTR) return errno;
  }
  return 0;
}

/* a file without a name, which is gone however this ends */
static int open_file(const char *dir) {
  char path[4096];
  if (snprintf(path, sizeof path, "%s/sorted.XXXXXX", dir) >= (int)sizeof path) { errno = ENAMETOOLONG; return -1; }
  int file = mkostemp(path, O_CLOEXEC);
  if (file >= 0) unlink(path);
  return file;
}

/* All of them become a run in the file. Answers with 0, or what is wrong. */
static int put_aside(filling *f, const char *dir) {
  if (f->file < 0 && (f->file = open_file(dir)) < 0) return errno;
  if (f->runs_count == f->runs_room) {
    size_t room = 2 * f->runs_room + 8, *ends = realloc(f->ends, room * sizeof(size_t));
    if (!ends) return ENOMEM;
    f->ends = ends, f->runs_room = room;
  }
  sort(f->keys.at, f->all, f->count, 0);
  buffer out = { NULL, 0, 0 };
  size_t end = f->runs_count ? f->ends[f->runs_count - 1] : 0;
  int error = 0;
  for (size_t i = 0; i < f->count && !error; i++) {
    const made *m = &f->all[i];
    uint32_t sizes[2] = { m->size, m->id_size };
    if (!append(&out, sizes, sizeof sizes) || !append(&out, f->keys.at + m->at, m->size)) error = ENOMEM;
    if (!error && (out.size >= WRITTEN_AT_ONCE || i + 1 == f->count)) { error = write_all(f->file, &out); end += out.size; out.size = 0; }
  }
  free(out.at);
  f->ends[f->runs_count++] = end;
  go_back(f, 0);
  return error;
}

static int read_on(run *r) {
  if (r->at == r->end) return 0;
  uint32_t sizes[2];
  memcpy(sizes, r->at, sizeof sizes);
  r->now = (pair){ r->at + sizeof sizes, sizes[0], sizes[1] };
  r->start = eight(r->now.at, r->now.size, 0);
  r->at = r->now.at + r->now.size;
  return 1;
}

static int is_before(const run *a, const run *b) {
  return a->start != b->start ? a->start < b->start : compare_text(a->now.at, a->now.size, b->now.at, b->now.size) < 0;
}

/* to its place in the heap */
static void sink(run *heap, size_t n, size_t i) {
  for (size_t least;; i = least) {
    least = i;
    for (size_t child = 2 * i + 1; child <= 2 * i + 2 && child < n; child++) if (is_before(&heap[child], &heap[least])) least = child;
    if (least == i) return;
    run r = heap[i];
    heap[i] = heap[least], heap[least] = r;
  }
}

/* what is in memory is the last run, or the only one */
static int arrange(filling *f, const char *dir) {
  if (f->runs_count == 0) { sort(f->keys.at, f->all, f->count, 0); return 0; }
  int error = put_aside(f, dir);
  if (error) return error;
  f->runs = malloc(f->runs_count * sizeof(run));
  if (!f->runs) return ENOMEM;
  uint8_t *mapped = mmap(NULL, f->ends[f->runs_count - 1], PROT_READ, MAP_PRIVATE, f->file, 0);
  if (mapped == MAP_FAILED) return errno;
  f->mapped = mapped;
  for (size_t i = 0; i < f->runs_count; i++) {
    run r = { mapped + (i ? f->ends[i - 1] : 0), mapped + f->ends[i], 0, { NULL, 0, 0 } };
    if (read_on(&r)) f->runs[f->runs_left++] = r;
  }
  for (size_t i = f->runs_left; i-- > 0;) sink(f->runs, f->runs_left, i);
  return 0;
}

/* the next in order becomes [now] */
static int step(filling *f) {
  if (!f->runs) {
    if (f->at == f->count) return 0;
    const made *m = &f->all[f->at++];
    f->now = (pair){ f->keys.at + m->at, m->size, m->id_size };
    return 1;
  }
  if (f->runs_left == 0) return 0;
  f->now = f->runs[0].now;
  if (!read_on(&f->runs[0])) f->runs[0] = f->runs[--f->runs_left];
  sink(f->runs, f->runs_left, 0);
  return 1;
}

static value aside(value v, value dir, int (*work)(filling *, const char *)) {
  CAMLparam2(v, dir);
  filling *f = Filling_val(v);
  char *own = caml_stat_strdup(String_val(dir));
  caml_enter_blocking_section();
  int error = work(f, own);
  caml_leave_blocking_section();
  caml_stat_free(own);
  check(error);
  CAMLreturn(Val_unit);
}

value burrow_filling_put_aside(value v, value dir) { return aside(v, dir, put_aside); }
value burrow_filling_arrange(value v, value dir) { return aside(v, dir, arrange); }

/* ---- documents that are left out --------------------------------------------------------------------------- */

/* the one with this id, or the place for it */
static left *place(left *all, size_t room, uint64_t h, const void *id, size_t size) {
  for (size_t i = h & (room - 1);; i = (i + 1) & (room - 1)) {
    left *l = &all[i];
    if (!l->id || (l->hash == h && l->size == size && memcmp(l->id, id, size) == 0)) return l;
  }
}

static int is_left_out(const filling *f, const pair *e) {
  if (f->left_count == 0) return 0;
  const uint8_t *id = e->at + e->size - e->id_size;
  return place(f->left, f->left_room, hash(id, e->id_size), id, e->id_size)->id != NULL;
}

value burrow_filling_leave_out(value v, value id) {
  filling *f = Filling_val(v);
  if (2 * f->left_count >= f->left_room) {
    size_t room = f->left_room ? 2 * f->left_room : 256;
    left *more = calloc(room, sizeof(left));
    if (!more) caml_raise_out_of_memory();
    for (size_t i = 0; i < f->left_room; i++)
      if (f->left[i].id) *place(more, room, f->left[i].hash, f->left[i].id, f->left[i].size) = f->left[i];
    free(f->left);
    f->left = more;
    f->left_room = room;
  }
  size_t size = string_size(id);
  uint64_t h = hash((bytes)String_val(id), size);
  left *l = place(f->left, f->left_room, h, String_val(id), size);
  if (!l->id) {
    const uint8_t *own = keep(&f->left_ids, String_val(id), size);
    if (!own) caml_raise_out_of_memory();
    *l = (left){ h, own, size };
    f->left_count++;
  }
  return Val_unit;
}

value burrow_filling_left_out(value v) {
  CAMLparam1(v);
  CAMLlocal3(all, id, more);
  all = Val_emptylist;
  for (size_t i = 0; i < Filling_val(v)->left_room; i++) {
    const left *l = &Filling_val(v)->left[i];
    if (!l->id) continue;
    id = caml_alloc_initialized_string(l->size, (const char *)l->id);
    more = all;
    all = caml_alloc_small(2, 0);
    Field(all, 0) = id;
    Field(all, 1) = more;
  }
  CAMLreturn(all);
}

/* ---- putting them down ------------------------------------------------------------------------------------ */

enum { DONE, MORE, TWICE };

/* The cursor stays where it was, and the next entry is close by. */
value burrow_filling_put(value v, value txn, value table, value unique) {
  CAMLparam1(v);
  filling *f = Filling_val(v);
  MDB_txn *t = (MDB_txn *)Nativeint_val(txn);
  MDB_dbi dbi = Int_val(table);
  int alone = Bool_val(unique), what = MORE;
  caml_enter_blocking_section();
  MDB_cursor *c;
  burrow_make_room(t, AT_ONCE * (LONGEST + LONGEST_ID));
  int rc = mdb_cursor_open(t, dbi, &c);
  if (rc == MDB_SUCCESS) {
    for (int n = 0; n < AT_ONCE && rc == MDB_SUCCESS; n++) {
      pair last = f->now, *e = &f->now;
      if (!step(f)) { what = DONE; break; }
      size_t size = e->size - e->id_size;
      if (last.at && last.size == e->size && memcmp(last.at, e->at, e->size) == 0) continue; /* a value that an array has twice */
      if (alone && last.at && last.size - last.id_size == size && memcmp(last.at, e->at, size) == 0) { what = TWICE; break; }
      if (is_left_out(f, e)) continue;
      MDB_val key = { e->size, (void *)e->at }, id = { e->id_size, (void *)(e->at + size) };
      rc = mdb_cursor_put(c, &key, &id, 0);
    }
    mdb_cursor_close(c);
  }
  caml_leave_blocking_section();
  check(rc);
  CAMLreturn(Val_int(what));
}

/* Of several that say something of the same entry the one that was the last to come in. */
static const made *last_word(const filling *f, size_t *i) {
  const uint8_t *keys = f->keys.at;
  const made *last = &f->all[*i];
  for (; *i + 1 < f->count; ++*i) {
    const made *next = &f->all[*i + 1];
    if (next->size != last->size || memcmp(keys + next->at, keys + last->at, last->size) != 0) break;
    if (next->at > last->at) last = next;
  }
  return last;
}

static int settle_one(MDB_cursor *c, const uint8_t *entry, const made *m) {
  MDB_val key = { m->size, (void *)entry }, id = { m->id_size, (void *)(entry + m->size - m->id_size) };
  if (!m->gone) return mdb_cursor_put(c, &key, &id, 0);
  const int rc = mdb_cursor_get(c, &key, &id, MDB_SET);
  return rc == MDB_NOTFOUND ? MDB_SUCCESS : rc ? rc : mdb_cursor_del(c, 0);
}

value burrow_filling_put_down(value v, value txn, value table) {
  CAMLparam1(v);
  filling *f = Filling_val(v);
  MDB_txn *t = (MDB_txn *)Nativeint_val(txn);
  MDB_dbi dbi = Int_val(table);
  MDB_cursor *c;
  caml_enter_blocking_section();
  burrow_make_room(t, f->keys.size);
  int rc = mdb_cursor_open(t, dbi, &c);
  if (rc == MDB_SUCCESS) {
    sort(f->keys.at, f->all, f->count, 0);
    for (size_t i = 0; i < f->count && rc == MDB_SUCCESS; i++) {
      const made *m = last_word(f, &i);
      rc = settle_one(c, f->keys.at + m->at, m);
    }
    mdb_cursor_close(c);
    clear(f);
  }
  caml_leave_blocking_section();
  check(rc);
  CAMLreturn(Val_unit);
}

/* the key of the last one, and the id of its document */
value burrow_filling_now(value v) {
  CAMLparam1(v);
  CAMLlocal3(key, id, both);
  pair e = Filling_val(v)->now;
  key = caml_alloc_initialized_string(e.size - e.id_size, (const char *)e.at);
  id = caml_alloc_initialized_string(e.id_size, (const char *)e.at + e.size - e.id_size);
  both = caml_alloc_small(2, 0);
  Field(both, 0) = key;
  Field(both, 1) = id;
  CAMLreturn(both);
}
