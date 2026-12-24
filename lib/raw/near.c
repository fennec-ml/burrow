/* The documents of an index of places, from near to far, and no more of them than are wanted.

   What is still to be looked at waits in a heap, by how near it can be: cells, all that is around the cell where the search began,
   entries, whose place is known but for a few centimetres, and documents, whose distance is known. When a document is next,
   everything else is farther. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <errno.h>

#include "apart.h"
#include "asked.h"
#include "beside.h"
#include "found.h"
#include "held.h"
#include "path.h"
#include "queue.h"
#include "room.h"
#include "seen.h"

typedef enum answer answer;

/* In a CELL are points, or in [areas] what is no point. That has the cells that it is in for its keys, some of which are not divided any
   further: ITSELF is only what has just this cell. AROUND it is everything else. */
enum kind { CELL_OF, ITSELF, AROUND, ENTRY, DOCUMENT_AT };

typedef struct {
  double far; /* nothing of it is nearer */
  uint8_t kind, level, sure, several; /* several: the document can come again */
  uint32_t run, key_size, size;
  const void *key; /* of the document; of a cell, the last entry that was read already */
  union { uint64_t cell; const void *document; };
} waiting;

enum { FEW = 48 }; /* entries of a cell that are not worth dividing it */

typedef struct {
  MDB_txn *txn;
  MDB_dbi index, records;
  finder finder;
  frame frame;
  centre centre, opposite;
  double least, most;
  int points;
  questions asked; /* the ranges begin with what the keys of each run begin with, so many */
  uint32_t runs;
  waiting *next; /* a queue */
  uint32_t n, room;
  set seen;
  size_t steps, keys, documents; /* what was looked at */
  size_t counted; /* of the documents */
  uint32_t together; /* so many documents are looked up at once */
  size_t size; /* of all this, in one piece */
  items *found, *doubts;
  waiting behind; /* the last document that was given before this search began, if it has a key */
  uint8_t lo[LONGEST_KEY], hi[LONGEST_KEY];
} near;

#define Near_val(v) ((near *)Nativeint_val(v))

/* ---- what waits ----------------------------------------------------------------------------------------- */

/* Documents come after what may be as near, and among themselves in the order of their keys, so that no page of them shows one
   that another has shown. */
static int before(const void *x, const void *y) {
  const waiting *a = x, *b = y;
  if (a->far != b->far) return a->far < b->far;
  if (a->kind != DOCUMENT_AT || b->kind != DOCUMENT_AT) return a->kind < b->kind;
  int c = memcmp(a->key, b->key, a->key_size < b->key_size ? a->key_size : b->key_size);
  return c ? c < 0 : a->key_size < b->key_size;
}

static void push(near *s, waiting w) {
  if (w.far > s->most || w.far == INFINITY) return;
  if (s->n == s->room) {
    uint32_t room = s->room ? 2 * s->room : 128;
    waiting *next = realloc(s->next, room * sizeof w);
    if (!next) check(ENOMEM);
    s->next = next;
    s->room = room;
  }
  rise(s->next, s->n++, sizeof w, &w, before);
}

static waiting pop(near *s) {
  waiting first = s->next[0], last = s->next[--s->n];
  sink(s->next, s->n, sizeof last, &last, before);
  return first;
}

/* ---- cells -------------------------------------------------------------------------------------------------- */

static uint64_t size_of_cell(int level) { return 1ull << below(level); }
static uint64_t root(int face, int areas) { return (uint64_t)((areas ? AREAS : POINTS) + face) << 56; }
static square square_at(const near *s, uint64_t cell, int level) { return square_of(&s->frame, cell, level); }

static void push_cell(near *s, uint32_t run, uint64_t cell, int level) {
  square q = square_at(s, cell, level);
  if (s->least > 0 && farthest_in(&s->centre, &s->opposite, q) < s->least) return;
  push(s, (waiting){ .far = nearest_in(&s->centre, q), .kind = CELL_OF, .level = level, .run = run, .cell = cell });
}

static void push_parts(near *s, uint32_t run, uint64_t cell, int level, uint64_t but) {
  for (uint64_t part = 0; part < 4; part++)
    if (cell + part * size_of_cell(level + 1) != but) push_cell(s, run, cell + part * size_of_cell(level + 1), level + 1);
}

/* everything outside of the cell in which the search began: the other parts of the one above, and what is around that */
static void go_around(near *s, const waiting *w) {
  if (w->level > 0) {
    uint64_t above = w->cell & ~(size_of_cell(w->level - 1) - 1);
    push_parts(s, w->run, above, w->level - 1, w->cell);
    push(s, (waiting){ .far = nearest_outside(&s->centre, square_at(s, above, w->level - 1)), .kind = AROUND, .level = w->level - 1, .run = w->run, .cell = above });
  } else if (!s->frame.on_plane)
    for (int face = 0; face < 6; face++)
      if (root(face, 0) != w->cell) push_cell(s, w->run, root(face, 0), 0);
}

/* ---- the entries of a cell ------------------------------------------------------------------------------- */

static size_t put_key(const near *s, uint8_t *to, uint32_t run, uint64_t cell) {
  MDB_val begins = s->asked.ranges[run].lo;
  cell = big64(cell);
  memcpy(to, begins.mv_data, begins.mv_size);
  memcpy(to + begins.mv_size, &cell, CELL);
  return begins.mv_size + CELL;
}

static void push_entry(near *s, uint32_t run, const entry *e, int certain) {
  const size_t begins = s->asked.ranges[run].lo.mv_size;
  const MDB_val id = id_of(e);
  if (id.mv_size == 0 || e->key.mv_size - id.mv_size < begins + CELL) check(MDB_CORRUPTED);
  border to;
  answer fit = s->asked.n_values ? fits(&s->asked, 0, s->asked.n_values, e->key, id.mv_size, 0, &to) : YES;
  if (fit == NO) return;
  uint64_t cell = load_big((bytes)e->key.mv_data + begins);
  square q = square_of_key(&s->frame, cell);
  double near, far;
  if (is_area(cell)) near = nearest_in(&s->centre, q), far = farthest_in(&s->centre, &s->opposite, q);
  else {
    double middle = distance_to_middle(&s->centre, q);
    near = fmax(0, middle - s->centre.blur), far = middle + s->centre.blur;
  }
  if (far < s->least) return;
  push(s, (waiting){ .far = near, .kind = ENTRY, .sure = certain && fit == YES, .several = is_several(e), .run = run, .key = id.mv_data, .key_size = (uint32_t)id.mv_size });
}

/* A cell with many entries is divided, if it can be, and else read bit by bit. */
static void open_cell(near *s, const waiting *w, int certain) {
  entry next[FEW + 1];
  walk way;
  int areas = is_area(w->cell), divisible = w->kind == CELL_OF && w->level < (areas ? DEEPEST - 1 : DEEPEST);
  /* behind the bits of its level, the key of an area has a one, and one more bit at the end */
  uint64_t first = w->kind == ITSELF ? w->cell + size_of_cell(w->level) / 2 : w->cell, last = w->kind == ITSELF ? first + 2 : first + size_of_cell(w->level);
  size_t lo = put_key(s, s->lo, w->run, first), hi = put_key(s, s->hi, w->run, last);
  if (w->key && w->key_size < LONGEST_KEY) {
    memcpy(s->lo, w->key, w->key_size);
    s->lo[w->key_size] = 0;
    lo = w->key_size + 1;
  }
  check(walk_start(&way, s->txn, s->index, (MDB_val){ lo, s->lo }, (MDB_val){ hi, s->hi }, 0));
  uint32_t n = 0, many = way.end - way.at > FEW;
  if (!many || !divisible) for (uint32_t m = 1; n <= FEW && m > 0; n += m) check(walk_next(&way, next + n, FEW + 1 - n, &m));
  s->steps += 1 + n;
  if (divisible && (many || n > FEW)) {
    push_parts(s, w->run, w->cell, w->level, 0);
    if (areas) push(s, (waiting){ .far = w->far, .kind = ITSELF, .level = w->level, .run = w->run, .cell = w->cell });
    return;
  }
  if (n > FEW) {
    waiting more = *w;
    more.key = next[--n - 1].key.mv_data;
    more.key_size = (uint32_t)next[n - 1].key.mv_size;
    push(s, more);
  }
  s->keys += n;
  for (uint32_t i = 0; i < n; i++) push_entry(s, w->run, &next[i], certain);
}

/* ---- the documents ------------------------------------------------------------------------------------------ */

static void push_document(near *s, const item *found, double far) {
  waiting w = { .far = fmin(far, s->most), .kind = DOCUMENT_AT, .key = found->key.mv_data, .key_size = (uint32_t)found->key.mv_size,
                .document = found->document.mv_data, .size = (uint32_t)found->document.mv_size };
  if (!s->behind.key || before(&s->behind, &w)) push(s, w);
}

/* Whether the document has one place only, and how far that is. */
static answer measured(const near *s, value path, raw v, double *far) {
  if (!follow(&path, &v) || path) return MAYBE;
  double x, y;
  answer is_point = point_of(v, &x, &y);
  if (is_point == YES) *far = distance_to(&s->centre, x, y);
  return is_point;
}

/* Geo.is_in_range */
static int is_in_range(const near *s, double far) {
  double little = 1e-14 * fmax(s->centre.unit, far);
  return far + little >= s->least && far - little <= s->most && far < INFINITY;
}

/* looks up what the next entries lead to */
static void fetch(near *s, value path, value test, uint32_t most) {
  entry next[MOST_TOGETHER];
  uint32_t n = 0;
  while (n < most && s->n > 0 && s->next[0].kind == ENTRY) {
    waiting w = pop(s);
    MDB_val key = { w.key_size, (void *)w.key };
    int new = w.several ? is_new(&s->seen, &key) : 1;
    if (new < 0) check(ENOMEM);
    if (new) next[n++] = (entry){ .key = key, .sure = w.sure };
  }
  check(find_all(&s->finder, s->txn, s->records, next, n));
  s->steps += n;
  s->documents += n;
  size_t work = 0;
  for (uint32_t i = 0; i < n; i++) {
    if (!next[i].data.mv_data) continue;
    item found = { next[i].key, next[i].data, next[i].sure };
    answer a = found.sure ? YES : passes(test, document(&found), &work);
    if (a == NO) continue;
    double far = 0;
    answer known = a == YES ? measured(s, path, document(&found), &far) : MAYBE;
    found.sure = a == YES;
    if (known == NO || (known == YES && !is_in_range(s, far))) continue;
    s->counted++;
    if (known == MAYBE) s->doubts->items[s->doubts->count++] = found;
    else push_document(s, &found, far);
  }
  s->steps += work / A_STEP;
  s->together = so_many_after(s->together, so_many_together(s->txn), work, n, 0, 0);
}

/* Goes on until so many are found, or some that only OCaml knows more of, or it has taken long enough. [test] is a Selector.test, or
   none if all of them match but for doubtful keys. */
value burrow_near_go(value v, value path, value test, value certain, value wanted) {
  near *s = Near_val(v);
  uint32_t most = Long_val(wanted) < s->found->room ? (uint32_t)Long_val(wanted) : s->found->room;
  size_t size = 0;
  s->found->count = s->doubts->count = 0;
  for (size_t until = s->steps + STEPS; s->n > 0 && s->steps < until && s->found->count < most && size < BYTES && s->doubts->count == 0;) {
    int kind = s->next[0].kind;
    if (kind == ENTRY) {
      const uint32_t enough = so_many_for(most - s->found->count, s->documents, s->counted);
      fetch(s, path, test, enough < s->together ? enough : s->together);
      continue;
    }
    waiting w = pop(s);
    s->steps++;
    if (kind == DOCUMENT_AT) {
      s->found->items[s->found->count++] = (item){ { w.key_size, (void *)w.key }, { w.size, (void *)w.document }, 1 };
      size += w.size;
    }
    else if (kind == AROUND) go_around(s, &w);
    else open_cell(s, &w, Bool_val(certain));
  }
  return Val_unit;
}

value burrow_near_found(value v) { return raw_list(Near_val(v)->found->items, Near_val(v)->found->count); }
value burrow_near_doubts(value v) { return raw_list(Near_val(v)->doubts->items, Near_val(v)->doubts->count); }

/* a Raw.t that was doubtful, and how far it is */
value burrow_near_settle(value v, value found, value far) {
  item i = item_of(found);
  push_document(Near_val(v), &i, Double_val(far));
  return Val_unit;
}

/* how far a Raw.t is, if that can be said here */
value burrow_near_measured(value v, value path, value found) {
  item i = item_of(found);
  double far;
  return measured(Near_val(v), path, document(&i), &far) == YES ? caml_alloc_some(caml_copy_double(fmin(far, Near_val(v)->most))) : Val_none;
}

value burrow_near_at_end(value v) { return Val_bool(Near_val(v)->n == 0); }
value burrow_near_keys(value v) { return Val_long(Near_val(v)->keys); }
value burrow_near_documents(value v) { return Val_long(Near_val(v)->documents); }

value burrow_near_close(value v) {
  near *s = Near_val(v);
  let_go(&s->asked);
  forget_keys(&s->seen);
  free(s->next);
  leave_room(s, s->size);
  return Val_unit;
}

/* ---- opening --------------------------------------------------------------------------------------------------- */

/* On how many levels an entry is in the same cell as the centre; -1 if it is on another face or of another run. */
static int in_common(const near *s, uint32_t run, const entry *e, uint64_t own) {
  MDB_val begins = s->asked.ranges[run].lo;
  if (e->key.mv_size < begins.mv_size + CELL || memcmp(e->key.mv_data, begins.mv_data, begins.mv_size) != 0) return -1;
  uint64_t other = load_big((bytes)e->key.mv_data + begins.mv_size) ^ own;
  return other >> 56 ? -1 : other ? (__builtin_clzll(other) - 8) / 2 : DEEPEST;
}

/* The search begins in the largest cell around the centre whose entries are all in one leaf. */
static void begin(near *s, uint32_t run) {
  uint64_t own = own_cell(&s->centre, &s->frame);
  walk way;
  entry first, last;
  size_t lo = put_key(s, s->lo, run, own);
  check(walk_start(&way, s->txn, s->index, (MDB_val){ lo, s->lo }, (MDB_val){ 0, NULL }, 0));
  if (!walk_around(&way, &first, &last)) return;
  int before = in_common(s, run, &first, own), behind = in_common(s, run, &last, own), level = (before > behind ? before : behind) + 1;
  if (level > DEEPEST) level = DEEPEST;
  uint64_t cell = own & ~(size_of_cell(level) - 1);
  push_cell(s, run, cell, level);
  push(s, (waiting){ .far = nearest_outside(&s->centre, square_at(s, cell, level)), .kind = AROUND, .level = level, .run = run, .cell = cell });
  if (!s->points)
    for (int face = 0; face < 6; face++) push_cell(s, run, root(face, 1), 0);
}

/* Near.way, and a Geo.centre */
value burrow_near_open(value txn, value records, value way, value from, value at_once) {
  value begins = Field(way, 1), values = Field(way, 2), behind = Field(way, 6);
  counted asked = { 0 };
  for_each(r, begins) count_range(&asked, r);
  uint32_t runs = (uint32_t)asked.ranges, room = (uint32_t)Long_val(at_once);
  count_values(&asked, values);
  size_t key = Is_some(behind) ? string_size(Field(Some_val(behind), 1)) : 0;
  const size_t size = sizeof(near) + 2 * sizeof(items) + ((size_t)room + MOST_TOGETHER) * sizeof(item) + size_of(&asked) + key;
  near *s = take_room(size);
  if (!s) caml_raise_out_of_memory();
  memset(s, 0, offsetof(near, lo));
  s->size = size;
  s->txn = (MDB_txn *)Nativeint_val(txn);
  s->records = Int_val(records);
  s->index = Int_val(Field(way, 0));
  s->frame = frame_of(Field(way, 3));
  s->points = Bool_val(Field(way, 4));
  s->together = 1;
  s->asked.whole = Long_val(Field(way, 5));
  centre_of(&s->centre, &s->opposite, from, &s->frame);
  s->least = Double_val(Field(from, 3));
  s->most = Double_val(Field(from, 4));
  s->found = (items *)(s + 1);
  s->found->room = room;
  s->doubts = (items *)&s->found->items[room];
  s->doubts->room = MOST_TOGETHER;
  s->found->count = s->doubts->count = 0;
  begin_copy(&s->asked, &asked, &s->doubts->items[MOST_TOGETHER]);
  for_each(r, begins) copy_range(&s->asked, r);
  copy_values(&s->asked, values);
  s->runs = runs;
  if (Is_some(behind)) {
    char *to = (char *)&s->doubts->items[MOST_TOGETHER] + size_of(&asked);
    memcpy(to, String_val(Field(Some_val(behind), 1)), key);
    s->behind = (waiting){ .far = Double_val(Field(Some_val(behind), 0)), .kind = DOCUMENT_AT, .key = to, .key_size = (uint32_t)key };
    s->least = fmax(s->least, s->behind.far * (1 - 1e-12));
  }
  return caml_copy_nativeint((intnat)s);
}

/* apart from [open], for it can fail, and what was opened has to be closed */
value burrow_near_begin(value v) {
  near *s = Near_val(v);
  for (uint32_t run = 0; run < s->runs; run++) begin(s, run);
  return Val_unit;
}
