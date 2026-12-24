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
#include <sys/mman.h>
#include <unistd.h>

#include "arena.h"
#include "beside.h"
#include "collate.h"
#include "env.h"
#include "held.h"
#include "key.h"
#include "lines.h"
#include "place.h"
#include "queue.h"
#include "scan.h"
#include "seen.h"

enum { MOST_FIELDS = 32 /* of an index, as in Key */, BITS = 30 /* as in Path */, LONGEST = 1400, WHOLE = LONGEST - 16 /* as in Index */ };
enum { GOES = 1 << 7, PUT_AT_ONCE = 8192, WRITTEN_AT_ONCE = 1 << 18 };

/* sorted entries in the file, each behind its two sizes */
typedef struct { const uint8_t *at, *end; uint64_t start; entry now; } pile;

typedef struct {
  buffer keys; /* of all entries. Behind each come a byte, which says how much stands beside it and whether it GOES from the index, and then that */
  line *all;
  size_t count, room, at; /* at: how many of them are put down */
  int file;
  size_t *ends, piles_count, piles_room; /* ends: of each pile in the file */
  uint8_t *mapped;
  pile *piles; /* those that are not through: a queue */
  size_t piles_left;
  entry now; /* the last one that was looked at while they are put down */
  uint8_t last[LONGEST_ID];
  size_t last_size;
  uint32_t arrays[MOST_FIELDS]; /* of each field, as Path.arrays */
  size_t count_before; /* and these two before the last document */
  uint32_t arrays_before[MOST_FIELDS];
  size_t done; /* of that, if it has more values than one call takes: see values_in_part */
  set left; /* the ids of documents that are left out */
  arena *left_ids;
} filling;

#define Filling_val(v) (*(filling **)Data_custom_val(v))

static void clear(filling *f) {
  if (f->mapped) munmap(f->mapped, f->ends[f->piles_count - 1]);
  if (f->file >= 0) close(f->file);
  free(f->piles);
  free(f->ends);
  free(f->keys.at);
  free(f->all);
  f->keys = (buffer){ NULL, 0, 0 }, f->now = (entry){ 0 };
  f->all = NULL, f->ends = NULL, f->piles = NULL, f->mapped = NULL, f->file = -1;
  f->count = f->room = f->at = f->piles_count = f->piles_room = f->piles_left = f->done = 0;
}

static void finalize(value v) {
  filling *f = Filling_val(v);
  clear(f);
  forget(f->left_ids);
  forget_keys(&f->left);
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
value burrow_filling_bytes(value v) { return Val_long(Filling_val(v)->keys.size + Filling_val(v)->count * sizeof(line)); }

/* how much stands beside its key, and whether it GOES */
static uint8_t *end_of(const filling *f, const line *l) { return f->keys.at + l->at + l->size; }

static entry entry_of(const filling *f, const line *l) {
  uint8_t *end = end_of(f, l);
  return (entry){ { l->size, f->keys.at + l->at }, { *end & ~GOES, end + 1 }, 1 };
}

/* only so many of the entries, and nothing of one that is not whole */
static void go_back(filling *f, size_t count) {
  f->count = count;
  f->keys.size = 0;
  if (count) {
    const entry last = entry_of(f, &f->all[count - 1]);
    f->keys.size = (uint8_t *)last.data.mv_data + last.data.mv_size - f->keys.at;
  }
  f->done = 0;
}

value burrow_filling_keep(value v, value count) { go_back(Filling_val(v), Long_val(count)); return Val_unit; }

/* ---- the entries of a document ---------------------------------------------------------------------------- */

/* its values are at the end of the others already; false without memory */
static int add(filling *f, size_t from, MDB_val id, const beside *beside, int goes) {
  if (f->count == f->room) {
    size_t room = f->room ? 2 * f->room : 1024;
    line *more = realloc(f->all, room * sizeof(line));
    if (!more) return 0;
    f->all = more, f->room = room;
  }
  const size_t end = f->keys.size + id.mv_size;
  uint8_t *to = more(&f->keys, id.mv_size + sizeof *beside);
  if (!to || f->keys.size > UINT32_MAX) return 0;
  memcpy(to, id.mv_data, id.mv_size);
  memcpy(to + id.mv_size, beside, sizeof *beside);
  f->keys.size = end + 1 + beside->size;
  if (goes) f->keys.at[end] |= GOES;
  f->all[f->count++] = line_of(f->keys.at, from, end - from);
  return 1;
}

static int is_same(MDB_val a, MDB_val b) { return a.mv_data && a.mv_size == b.mv_size && memcmp(a.mv_data, b.mv_data, a.mv_size) == 0; }

/* The last document has all of its entries. An array can have a value twice, and that is one of them. */
static void say_several(filling *f) {
  const line *of = f->all + f->count_before, *end = f->all + f->count, *l = of + 1;
  while (l < end && is_same(entry_of(f, of).key, entry_of(f, l).key)) l++;
  if (l < end) for (l = of; l < end; l++) end_of(f, l)[1] |= SEVERAL;
}

static int has_bits(value path) {
  int names = 0;
  for (; path; path = rest_of(path)) names++;
  return names <= BITS;
}

/* Path.arrays, but for a number in the path, and one of more names than have a bit */
static uint32_t arrays_at(value path, raw v, uint32_t bit) {
  raw x;
  if (v.type != DOCUMENT || lookup(inside(v), name_in(path), &x) != FOUND) return 0;
  value more = rest_of(path);
  if (x.type != ARRAY) return more ? arrays_at(more, x, 2 * bit) : 0;
  if (more) {
    rest r = inside(x);
    field f;
    while (next(&r, &f) == FOUND) bit |= arrays_at(more, f.value, 2 * (bit & -bit));
  }
  return bit;
}

/* [cell]: of the place in field [place], already as it is in the key */
typedef struct {
  filling *f;
  raw *values;
  int *down;
  uint32_t fields, open, place;
  uint64_t cell;
  int may_be_empty;
  value letters;
  MDB_val id;
  beside beside;
} product;

/* one entry, for this value of the field that has several */
static int entry_with(void *context, raw v) {
  product *p = context;
  buffer *keys = &p->f->keys;
  size_t from = keys->size;
  if (v.type == ABSENT && !p->may_be_empty) return 1;
  for (uint32_t i = 0; i < p->fields; i++) {
    size_t start = keys->size;
    if (!(i == p->place ? put(keys, &p->cell, CELL) : encode(keys, i == p->open ? v : p->values[i], p->letters))) return 0;
    if (p->down[i] && i != p->place) turn_around(keys, start);
  }
  return keys->size - from < WHOLE && add(p->f, from, p->id, &p->beside, 0);
}

/* what the entries of an index are made of, as in filling.ml */
typedef struct { value fields; uint32_t paths; int sparse; frame frame; value letters; saying saying; } kind;
static kind kind_of(value v) {
  const value letters = letters_of(Field(v, 3));
  return (kind){ Field(v, 0), length(Field(v, 0)), Bool_val(Field(v, 1)), frame_of(Field(v, 2)), letters, { Int_val(Field(v, 4)), letters != 0 } };
}

static int is_nothing(const raw *v) { return v->type == ABSENT || v->type == NOTHING; }

/* Whether this can be done here: two arrays, long keys, what [encode] does not know, and places that are more than a point are for
   Index.entries. It is not at its end if something is [done] of the document afterwards. */
static int take_one(filling *f, const kind *kind, const item *found) {
  raw values[MOST_FIELDS], doc = document(found);
  int down[MOST_FIELDS], there = 0;
  uint32_t n = 0, open = MOST_FIELDS, place = MOST_FIELDS;
  uint64_t cell = 0;
  value open_path = Val_unit;
  if (kind->paths == 0 || is_too_large(found, kind->paths)) return 0;
  for (value l = kind->fields; l != Val_emptylist; l = Field(l, 1), n++) {
    value field = Field(l, 0), path = Field(field, 1);
    if (n == MOST_FIELDS) return 0;
    down[n] = Bool_val(Field(field, 2));
    values[n] = doc;
    if (!follow(&path, &values[n]) || has_number(path)) return 0;
    if (Bool_val(Field(field, 3))) {
      if (path || place < MOST_FIELDS || !(is_nothing(&values[n]) || cell_of(&kind->frame, values[n], &cell))) return 0;
      place = n;
    } else if (values[n].type == ARRAY) {
      open_path = Field(field, 1);
      if (open < MOST_FIELDS || kind->frame.on_plane || !has_bits(open_path)) return 0;
      open = n;
    } else there |= values[n].type != ABSENT;
  }
  if (place < MOST_FIELDS && !cell) return 1;
  product p = { f, values, down, n, open, place, big64(cell), !kind->sparse || there || cell, kind->letters, found->key };
  put_beside(&p.beside, kind->saying, doc, found->key.mv_size, values, n);
  if (open == MOST_FIELDS) return !p.may_be_empty || entry_with(&p, values[0]);
  if (!values_in_part(open_path, doc, &f->done, entry_with, &p)) return 0;
  if (f->done || f->count == f->count_before) return 1;
  f->arrays[open] |= arrays_at(open_path, doc, 1);
  say_several(f);
  return 1;
}

/* a call makes no more entries than about so many, for other domains wait for it */
enum { TAKEN_AT_ONCE = 10000 };

/* The items of a scan, from this one on. Answers with the one to go on with, or with -1 at the end: then what is not decided is left
   there. */
value burrow_filling_take(value v, value scan, value of, value from) {
  filling *f = Filling_val(v);
  const kind kind = kind_of(of);
  const size_t until = f->count + TAKEN_AT_ONCE;
  items *all = items_of(scan);
  uint32_t i = (uint32_t)Long_val(from), left = 0;
  MDB_val last = { 0, NULL };
  for (; i < all->count && f->count < until; i++) {
    item *found = &all->items[i];
    if (found->key.mv_size > LONGEST_ID) check(MDB_CORRUPTED);
    if (!f->done) f->count_before = f->count;
    const int taken = found->sure && take_one(f, &kind, found);
    if (taken && f->done) break;
    last = found->key;
    if (taken) found->key.mv_data = NULL; else go_back(f, f->count_before);
  }
  if (last.mv_data) memcpy(f->last, last.mv_data, f->last_size = last.mv_size);
  if (i < all->count) return Val_long(i);
  for (i = 0; i < all->count; i++) if (all->items[i].key.mv_data) all->items[left++] = all->items[i];
  all->count = left;
  return Val_long(-1);
}

value burrow_filling_taken(value v) { return Val_long(Filling_val(v)->count - Filling_val(v)->count_before); }

value burrow_filling_back(value v) {
  filling *f = Filling_val(v);
  go_back(f, f->count_before);
  memcpy(f->arrays, f->arrays_before, sizeof f->arrays);
  return Val_unit;
}

enum { NOTHING_TAKEN, PART_TAKEN, ALL_TAKEN };

value burrow_filling_take_new(value v, value of, value id, value encoded) {
  filling *f = Filling_val(v);
  const kind kind = kind_of(of);
  const item found = { { string_size(id), (void *)String_val(id) }, { string_size(encoded), (void *)String_val(encoded) }, 1 };
  if (!f->done) {
    f->count_before = f->count;
    memcpy(f->arrays_before, f->arrays, sizeof f->arrays);
  }
  if (take_one(f, &kind, &found)) return Val_int(f->done ? PART_TAKEN : ALL_TAKEN);
  burrow_filling_back(v);
  return Val_int(NOTHING_TAKEN);
}

/* Each of these rows as a document: the fields that all have in common, and [data] with its own. */
value burrow_filling_take_rows(value v, value of, value id, value common, value rows) {
  static const uint8_t data[] = { DOCUMENT, 'd', 'a', 't', 'a', 0 };
  filling *f = Filling_val(v);
  const kind kind = kind_of(of);
  const raw all = { (bytes)String_val(rows), (uint32_t)string_size(rows), ARRAY };
  const size_t before = string_size(common) - 1 + sizeof data; /* the end of the document comes later */
  buffer b = { NULL, 0, 0 };
  rest left = inside(all);
  field row;
  f->count_before = f->count;
  memcpy(f->arrays_before, f->arrays, sizeof f->arrays);
  memcpy(f->last, String_val(id), f->last_size = string_size(id));
  int taken = put(&b, String_val(common), before - sizeof data) && put(&b, data, sizeof data);
  while (taken && next(&left, &row) == FOUND) {
    b.size = before;
    if (!put(&b, row.value.at, row.value.size) || !put(&b, "", 1)) { taken = 0; break; }
    const uint32_t size = little32((uint32_t)b.size);
    memcpy(b.at, &size, sizeof size);
    const item one = { { string_size(id), (void *)String_val(id) }, { b.size, b.at }, 1 };
    do taken = take_one(f, &kind, &one); while (taken && f->done);
  }
  free(b.at);
  if (!taken) burrow_filling_back(v);
  return Val_bool(taken);
}

value burrow_filling_last(value v) {
  CAMLparam1(v);
  value last = caml_alloc_string(Filling_val(v)->last_size);
  memcpy(Bytes_val(last), Filling_val(v)->last, Filling_val(v)->last_size);
  CAMLreturn(last);
}

static value enter(value v, value key, value id, const beside *beside, int goes) {
  filling *f = Filling_val(v);
  size_t from = f->keys.size;
  const MDB_val end = { string_size(id), (void *)String_val(id) };
  if (!put(&f->keys, String_val(key), string_size(key)) || !add(f, from, end, beside, goes)) caml_raise_out_of_memory();
  return Val_unit;
}

value burrow_filling_add(value v, value key, value id, value of) {
  beside b = { string_size(of) };
  if (string_size(of) > sizeof b.at) caml_invalid_argument("Filling.add");
  memcpy(b.at, String_val(of), b.size);
  return enter(v, key, id, &b, 0);
}

value burrow_filling_lose(value v, value key, value id) { return enter(v, key, id, &(beside){ 0 }, 1); }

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

/* All of them become a pile in the file. Answers with 0, or what is wrong. */
static int put_aside(filling *f, const char *dir) {
  if (f->file < 0 && (f->file = open_file(dir)) < 0) return errno;
  if (f->piles_count == f->piles_room) {
    size_t room = 2 * f->piles_room + 8, *ends = realloc(f->ends, room * sizeof(size_t));
    if (!ends) return ENOMEM;
    f->ends = ends, f->piles_room = room;
  }
  sort_lines(f->keys.at, f->all, f->count);
  buffer out = { NULL, 0, 0 };
  size_t end = f->piles_count ? f->ends[f->piles_count - 1] : 0;
  int error = 0;
  for (size_t i = 0; i < f->count && !error; i++) {
    const entry e = entry_of(f, &f->all[i]);
    const uint32_t sizes[2] = { e.key.mv_size, e.data.mv_size };
    if (!put(&out, sizes, sizeof sizes) || !put(&out, e.key.mv_data, e.key.mv_size) || !put(&out, e.data.mv_data, e.data.mv_size)) error = ENOMEM;
    if (!error && (out.size >= WRITTEN_AT_ONCE || i + 1 == f->count)) { error = write_all(f->file, &out); end += out.size; out.size = 0; }
  }
  free(out.at);
  f->ends[f->piles_count++] = end;
  go_back(f, 0);
  return error;
}

static int read_on(pile *p) {
  if (p->at == p->end) return 0;
  uint32_t sizes[2];
  memcpy(sizes, p->at, sizeof sizes);
  uint8_t *key = (uint8_t *)p->at + sizeof sizes, *behind = key + sizes[0];
  p->now = (entry){ { sizes[0], key }, { sizes[1], behind }, 1 };
  p->start = first_eight(key, sizes[0]);
  p->at = behind + sizes[1];
  return 1;
}

static int before(const void *x, const void *y) {
  const pile *a = x, *b = y;
  if (a->start != b->start) return a->start < b->start;
  return compare_text(a->now.key.mv_data, a->now.key.mv_size, b->now.key.mv_data, b->now.key.mv_size) < 0;
}

/* what is in memory is the last pile, or the only one */
static int arrange(filling *f, const char *dir) {
  if (f->piles_count == 0) { sort_lines(f->keys.at, f->all, f->count); return 0; }
  int error = put_aside(f, dir);
  if (error) return error;
  f->piles = malloc(f->piles_count * sizeof(pile));
  if (!f->piles) return ENOMEM;
  uint8_t *mapped = mmap(NULL, f->ends[f->piles_count - 1], PROT_READ, MAP_PRIVATE, f->file, 0);
  if (mapped == MAP_FAILED) return errno;
  f->mapped = mapped;
  for (size_t i = 0; i < f->piles_count; i++) {
    pile p = { .at = mapped + (i ? f->ends[i - 1] : 0), .end = mapped + f->ends[i] };
    if (read_on(&p)) rise(f->piles, f->piles_left++, sizeof p, &p, before);
  }
  return 0;
}

/* the next in order becomes [now] */
static int step(filling *f) {
  if (!f->piles) {
    if (f->at == f->count) return 0;
    f->now = entry_of(f, &f->all[f->at++]);
    return 1;
  }
  if (f->piles_left == 0) return 0;
  pile p = f->piles[0];
  f->now = p.now;
  if (!read_on(&p)) p = f->piles[--f->piles_left];
  sink(f->piles, f->piles_left, sizeof p, &p, before);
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

static int is_left_out(const filling *f, const entry *e) {
  const MDB_val id = id_of(e);
  return has(&f->left, &id);
}

value burrow_filling_leave_out(value v, value id) {
  filling *f = Filling_val(v);
  MDB_val key = { string_size(id), (void *)String_val(id) };
  if (has(&f->left, &key)) return Val_unit;
  if (!(key.mv_data = keep(&f->left_ids, key.mv_data, key.mv_size)) || is_new(&f->left, &key) < 0) caml_raise_out_of_memory();
  return Val_unit;
}

value burrow_filling_left_out(value v) {
  CAMLparam1(v);
  CAMLlocal3(all, id, more);
  all = Val_emptylist;
  move_some(&Filling_val(v)->left, UINT32_MAX);
  for (uint32_t i = 0; i < Filling_val(v)->left.room; i++) {
    const known key = Filling_val(v)->left.all[i];
    if (!key.at) continue;
    id = caml_alloc_initialized_string(key.size, (const char *)key.at);
    more = all;
    all = caml_alloc_small(2, 0);
    Field(all, 0) = id;
    Field(all, 1) = more;
  }
  CAMLreturn(all);
}

/* ---- putting them down ------------------------------------------------------------------------------------ */

enum { DONE, MORE, TWICE };

static int put_some(filling *f, MDB_cursor *c, int alone, int *what) {
  for (int n = 0; n < PUT_AT_ONCE; n++) {
    const entry last = f->now;
    if (!step(f)) { *what = DONE; break; }
    entry e = f->now;
    if (is_same(last.key, e.key)) continue; /* a value that an array has twice */
    if (alone && is_same(values_of(&last), values_of(&e))) { *what = TWICE; break; }
    if (is_left_out(f, &e)) continue;
    const int rc = mdb_cursor_put(c, &e.key, &e.data, 0);
    if (rc != MDB_SUCCESS) return rc;
  }
  return MDB_SUCCESS;
}

/* The cursor stays where it was, and the next entry is close by. */
value burrow_filling_put(value v, value txn, value table, value unique) {
  CAMLparam1(v);
  filling *f = Filling_val(v);
  MDB_txn *t = (MDB_txn *)Nativeint_val(txn);
  MDB_dbi dbi = Int_val(table);
  int alone = Bool_val(unique), what = MORE;
  caml_enter_blocking_section();
  MDB_cursor *c;
  burrow_make_room(t, PUT_AT_ONCE * (LONGEST + LONGEST_ID));
  int rc = mdb_cursor_open(t, dbi, &c);
  if (rc == MDB_SUCCESS) {
    rc = BURROW_WATCHED(t, put_some(f, c, alone, &what));
    mdb_cursor_close(c);
  }
  caml_leave_blocking_section();
  check(rc);
  CAMLreturn(Val_int(what));
}

/* Of several that say something of the same entry the one that was the last to come in. */
static const line *last_word(const filling *f, size_t *i) {
  const uint8_t *keys = f->keys.at;
  const line *last = &f->all[*i];
  for (; *i + 1 < f->count; ++*i) {
    const line *next = &f->all[*i + 1];
    if (next->size != last->size || memcmp(keys + next->at, keys + last->at, last->size) != 0) break;
    if (next->at > last->at) last = next;
  }
  return last;
}

static int settle_one(MDB_cursor *c, entry e, int goes) {
  if (!goes) return mdb_cursor_put(c, &e.key, &e.data, 0);
  const int rc = mdb_cursor_get(c, &e.key, &e.data, MDB_SET);
  return rc == MDB_NOTFOUND ? MDB_SUCCESS : rc ? rc : mdb_cursor_del(c, 0);
}

static int settle(filling *f, MDB_cursor *c) {
  int rc = MDB_SUCCESS;
  for (size_t i = 0; i < f->count && rc == MDB_SUCCESS; i++) {
    const line *l = last_word(f, &i);
    rc = settle_one(c, entry_of(f, l), *end_of(f, l) & GOES);
  }
  return rc;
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
    sort_lines(f->keys.at, f->all, f->count);
    rc = BURROW_WATCHED(t, settle(f, c));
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
  const entry e = Filling_val(v)->now;
  const MDB_val values = values_of(&e), its = id_of(&e);
  key = caml_alloc_initialized_string(values.mv_size, values.mv_data);
  id = caml_alloc_initialized_string(its.mv_size, its.mv_data);
  both = caml_alloc_small(2, 0);
  Field(both, 0) = key;
  Field(both, 1) = id;
  CAMLreturn(both);
}
