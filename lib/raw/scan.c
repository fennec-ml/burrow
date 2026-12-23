#include "scan.h"

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <errno.h>
#include <stddef.h>
#include <stdlib.h>

#include "asked.h"
#include "compare.h"
#include "heap.h"
#include "key.h"
#include "seen.h"

/* The ranges at..end one after the other, and what ask..asked_end say of the values in their keys. Of the entries that were read
   first..last are still to come; [stride] is how many are read before the next look at whether they fit, and [passed] how many
   were read at all. */
typedef struct {
  walk walk;
  entry *entries;
  MDB_dbi table;
  int index;
  uint32_t prefix, at, end, first, last, ask, asked_end, stride;
  size_t passed;
} run;

/* The runs at..end merged. [certain]: what they lead to is let through, unless a key is in doubt about its place. */
typedef struct { int backwards, index, certain; uint32_t at, end; } part;

enum { LONGEST_KEY = 4096 }; /* longer than any that LMDB takes */

typedef struct {
  MDB_txn *txn;
  MDB_dbi records; /* where the entries of an index lead */
  finder finder;
  part *part, *parts_end;
  run *runs, *runs_end;
  questions asked;
  uint32_t room; /* for the entries of each run */
  uint32_t *next, live; /* a heap of the runs that are not at their end */
  uint32_t each; /* only one document for all keys that begin with the same values, so many */
  int once, ended;
  size_t steps, documents; /* what was looked at */
  set seen;
  MDB_val group; /* the key of the last entry, if [each] */
  uint8_t place[LONGEST_KEY];
  batch *found;
} scan;

#define Scan_val(v) ((scan *)Nativeint_val(v))

batch *batch_of(value v) { return Scan_val(v)->found; }

uint64_t burrow_seed;

value burrow_raw_seed(value seed) {
  burrow_seed = (uint64_t)Long_val(seed) * 0x9e3779b97f4a7c15ull;
  return Val_unit;
}

void check(int rc) {
  if (rc == MDB_SUCCESS) return;
  value args[2] = { Val_int(rc), Val_unit };
  args[1] = caml_copy_string(mdb_strerror(rc));
  caml_raise_with_args(*caml_named_value("burrow_lmdb_error"), 2, args);
}

/* ---- the values in a key ------------------------------------------------------------------------ */

/* what is behind all that begins with these bytes; nothing if there is nothing */
static size_t successor(uint8_t *at, size_t n) {
  while (n > 0 && at[n - 1] == 255) n--;
  if (n > 0) at[n - 1]++;
  return n;
}

/* On from the key to what is behind [shared] bytes of it and the bound, or behind all that begins so. */
static int go_to(scan *s, run *r, const MDB_val *key, size_t shared, const MDB_val *bound, int *far) {
  size_t n = shared, more = bound ? bound->mv_size : 0;
  int backwards = s->part->backwards;
  *far = 0;
  if (n + more > LONGEST_KEY) return MDB_SUCCESS;
  memcpy(s->place, key->mv_data, n);
  if (bound) memcpy(s->place + n, bound->mv_data, more);
  if (!bound && !backwards) n = successor(s->place, n);
  n += more;
  if (n > s->asked.whole) n = backwards ? successor(s->place, s->asked.whole) : s->asked.whole;
  if (n == 0) {
    r->walk.at = r->walk.end = r->walk.more = 0;
    return MDB_SUCCESS;
  }
  /* what was cut must not lead back */
  int c = compare_text(s->place, n, key->mv_data, key->mv_size);
  if (backwards ? c > 0 : c <= 0) return MDB_SUCCESS;
  return walk_to(&r->walk, (MDB_val){ n, s->place }, far);
}

/* Of the entries that were read, those that fit. If the last one does not, the next that does can be far, and is looked for.
   Where that was not worth it more are read before the next time. */
static int fitting(scan *s, run *r, entry *read, uint32_t *n) {
  uint32_t all = *n, kept = 0;
  int far = 0, rc = MDB_SUCCESS;
  enum answer fit = YES;
  miss m;
  MDB_val last = read[all - 1].key;
  for (uint32_t i = 0; i < all; i++) {
    if ((fit = fits(&s->asked, r->ask, r->asked_end, &read[i], s->part->backwards, &m)) == NO) continue;
    if (fit == MAYBE) read[i].sure = 0;
    read[kept++] = read[i];
  }
  *n = kept;
  if (fit == NO && !m.unknown) rc = go_to(s, r, &last, m.shared, m.bound, &far);
  r->stride = far ? 1 : r->stride < 32 ? 2 * r->stride : 32;
  return rc;
}

/* ---- one run --------------------------------------------------------------------------------- */

/* the next range of the run, or MDB_NOTFOUND */
static int next_range(scan *s, run *r) {
  if (r->at >= r->end) return MDB_NOTFOUND;
  range *in = &s->asked.ranges[r->at++];
  s->steps++;
  return walk_start(&r->walk, s->txn, r->table, in->lo, in->hi, s->part->backwards);
}

/* a range with room for one key only: it goes to what is next behind that */
static int is_one(const range *in) {
  return in->hi.mv_data && in->hi.mv_size == in->lo.mv_size + 1 && ((char *)in->hi.mv_data)[in->lo.mv_size] == 0
    && memcmp(in->lo.mv_data, in->hi.mv_data, in->lo.mv_size) == 0;
}

/* such ranges are looked up together */
static int read_single(scan *s, run *r, entry *into, uint32_t most, uint32_t *n) {
  uint32_t m = 0;
  while (m < most && r->at < r->end && is_one(&s->asked.ranges[r->at])) into[m++].key = s->asked.ranges[r->at++].lo;
  finder f = { 0 };
  int rc = find_all(&f, s->txn, r->table, into, m);
  *n = 0;
  s->steps += m;
  for (uint32_t i = 0; i < m && rc == MDB_SUCCESS; i++)
    if (into[i].data.mv_data) {
      into[i].sure = s->part->certain;
      into[(*n)++] = into[i];
    }
  r->passed += *n;
  return rc;
}

/* Nothing here allocates, so what a selector is made of does not move. Whoever calls comes back after so many steps, for other
   domains wait for this one whenever they collect. */
enum { AT_ONCE = 4096, TOGETHER = 32 };

/* some entries, or MDB_NOTFOUND at the end; none if there were too many that do not fit */
static int read_on(scan *s, run *r, entry *into, uint32_t most, uint32_t *n) {
  *n = 0;
  for (size_t until = s->steps + AT_ONCE / 4; *n < most && s->steps < until;) {
    uint32_t m = most - *n;
    entry *to = into + *n;
    if (r->ask < r->asked_end && m > r->stride) m = r->stride;
    int rc = walk_next(&r->walk, to, m, &m);
    s->steps += m;
    r->passed += m;
    for (uint32_t i = 0; i < m; i++) to[i].sure = s->part->certain;
    if (rc == MDB_SUCCESS) {
      if (m > 0) rc = r->ask < r->asked_end ? fitting(s, r, to, &m) : MDB_SUCCESS;
      else if (r->at < r->end && is_one(&s->asked.ranges[r->at])) rc = read_single(s, r, to, most - *n, &m);
      else rc = next_range(s, r);
    }
    if (rc == MDB_NOTFOUND && *n > 0) return MDB_SUCCESS;
    if (rc != MDB_SUCCESS) return rc;
    *n += m;
  }
  return MDB_SUCCESS;
}

/* ---- several, merged: the entry whose key is next behind the prefix of its run ---------------------

   A run whose next entry is not known yet comes before all others, and so it is read on. */

static int before(scan *s, uint32_t a, uint32_t b) {
  run *x = &s->runs[a], *y = &s->runs[b];
  if (x->first == x->last || y->first == y->last) return x->first == x->last && y->first < y->last;
  const MDB_val *k = &x->entries[x->first].key, *l = &y->entries[y->first].key;
  int c = compare_text((char *)k->mv_data + x->prefix, k->mv_size - x->prefix, (char *)l->mv_data + y->prefix, l->mv_size - y->prefix);
  return s->part->backwards ? c > 0 : c < 0;
}

static void sink(scan *s) {
  uint32_t *heap = s->next, moved = heap[0], i = 0;
  for (uint32_t child; (child = 2 * i + 1) < s->live; i = child) {
    if (child + 1 < s->live && before(s, heap[child + 1], heap[child])) child++;
    if (!before(s, heap[child], moved)) break;
    heap[i] = heap[child];
  }
  heap[i] = moved;
}

/* a few entries first, for often no more are needed */
static int fill(scan *s, run *r) {
  uint32_t most = r->last == 0 ? 8 : 2 * r->last;
  r->first = r->last = 0;
  return read_on(s, r, r->entries, most < s->room ? most : s->room, &r->last);
}

static int merged(scan *s) { return s->part->end - s->part->at > 1; }

static void start_part(scan *s) {
  s->live = 0;
  if (merged(s)) for (uint32_t i = s->part->at; i < s->part->end; i++) s->next[s->live++] = i;
}

/* an index leads to the keys of records */
static entry led(const run *r, entry e) { return r->index ? (entry){ .key = e.data, .sure = e.sure } : e; }

/* The next entries of this part, or MDB_NOTFOUND at its end. */
static int in_part(scan *s, entry *into, uint32_t most, uint32_t *n) {
  *n = 0;
  if (!merged(s)) {
    run *r = &s->runs[s->part->at];
    int rc = s->part->at < s->part->end ? read_on(s, r, into, most, n) : MDB_NOTFOUND;
    if (s->each && *n > 0) s->group = into[*n - 1].key;
    if (*n > 0 && r->index) for (uint32_t i = 0; i < *n; i++) into[i] = led(r, into[i]);
    return rc;
  }
  if (s->live == 0) return MDB_NOTFOUND;
  while (*n < most && s->live > 0) {
    run *r = &s->runs[s->next[0]];
    if (r->first < r->last) into[(*n)++] = led(r, r->entries[r->first++]);
    else {
      int rc = fill(s, r);
      if (rc == MDB_NOTFOUND) s->next[0] = s->next[--s->live];
      else if (rc != MDB_SUCCESS) return rc;
      else if (r->last == 0) break;
    }
    sink(s);
  }
  return MDB_SUCCESS;
}

/* ---- the whole ------------------------------------------------------------------------------------------ */

static void next_part(scan *s) {
  if (++s->part < s->parts_end) start_part(s);
  else s->ended = 1;
}

/* What the next entries lead to: the keys of documents and, if [fetch], the documents. It can be nothing before the end. Those that
   are sure are only counted with [passed]. */
static int advance(scan *s, entry *into, uint32_t most, uint32_t *n, int fetch, size_t *passed) {
  int index = s->part->index, rc = in_part(s, into, most, n);
  if (rc == MDB_NOTFOUND) {
    next_part(s);
    return MDB_SUCCESS;
  }
  if (rc != MDB_SUCCESS) return rc;
  if (s->once) {
    uint32_t all = *n;
    *n = 0;
    for (uint32_t i = 0; i < all; i++) {
      int added = add(&s->seen, &into[i].key);
      if (added < 0) return ENOMEM;
      if (added) into[(*n)++] = into[i];
    }
  }
  if (passed) {
    uint32_t all = *n;
    *n = 0;
    for (uint32_t i = 0; i < all; i++)
      if (into[i].sure) ++*passed;
      else into[(*n)++] = into[i];
  }
  if (!fetch) return MDB_SUCCESS;
  s->documents += *n;
  if (!index) return MDB_SUCCESS;
  s->steps += *n;
  return find_all(&s->finder, s->txn, s->records, into, *n);
}

/* on behind all keys that begin with the same values as the last one */
static int leave_group(scan *s) {
  const run *r = &s->runs[s->part->at];
  bytes start = s->group.mv_data, end = start + s->group.mv_size, p = start;
  int far;
  for (uint32_t i = 0; i < s->each && p; i++) p = behind(p, end, s->asked.values[r->ask + i].turn);
  if (!p || (size_t)(p - start) >= s->asked.whole) return MDB_SUCCESS;
  return go_to(s, &s->runs[s->part->at], &s->group, p - start, NULL, &far);
}

/* whole leaves of them, unless each has to be looked at */
static int by_the_leaf(const scan *s) {
  const run *r = &s->runs[s->part->at];
  return !s->once && s->part->end - s->part->at == 1 && r->ask == r->asked_end;
}

/* so many are passed over in the time of one step */
enum { PASSED = 16 };

static int pass_over(scan *s, size_t most, size_t *n) {
  run *r = &s->runs[s->part->at];
  int rc = walk_skip(&r->walk, most, n);
  s->steps += 1 + *n / PASSED;
  r->passed += *n;
  if (rc != MDB_SUCCESS || *n > 0) return rc;
  rc = next_range(s, r);
  if (rc != MDB_NOTFOUND) return rc;
  next_part(s);
  return MDB_SUCCESS;
}

/* What is found goes into the batch, which has at most [wanted]. Those it is sure about are only counted if [counting]. */
static long go_on(scan *s, value test, uint32_t wanted, int counting) {
  entry next[TOGETHER];
  size_t sure = 0;
  uint32_t n;
  batch *b = s->found;
  b->count = 0;
  for (size_t until = s->steps + AT_ONCE; s->steps < until && b->count < wanted && !s->ended;) {
    if (counting && s->part->certain && by_the_leaf(s)) {
      size_t passed;
      check(pass_over(s, PASSED * AT_ONCE, &passed));
      sure += passed;
      continue;
    }
    uint32_t left = wanted - b->count, most = s->each ? 1 : left < TOGETHER ? left : TOGETHER;
    check(advance(s, next, most, &n, 1, counting ? &sure : NULL));
    for (uint32_t i = 0; i < n; i++) {
      if (!next[i].data.mv_data) continue;
      item found = { next[i].key, next[i].data, 1 };
      enum answer a = next[i].sure || Is_long(test) ? YES : passes(Field(test, 0), document(&found));
      if (a == NO) continue;
      found.sure = a == YES;
      if (found.sure && s->each) check(leave_group(s));
      if (counting && found.sure) sure++;
      else b->items[b->count++] = found;
    }
  }
  return (long)sure;
}

value burrow_scan_next(value v, value test, value most) {
  batch *b = batch_of(v);
  go_on(Scan_val(v), test, Long_val(most) < b->room ? (uint32_t)Long_val(most) : b->room, 0);
  return Val_long(b->count);
}

value burrow_scan_count(value v, value test) { return Val_long(go_on(Scan_val(v), test, batch_of(v)->room, 1)); }

value burrow_scan_skip(value v, value most) {
  scan *s = Scan_val(v);
  size_t all = Long_val(most) < PASSED * AT_ONCE ? Long_val(most) : PASSED * AT_ONCE, passed = 0;
  for (size_t until = s->steps + AT_ONCE; s->steps < until && passed < all && !s->ended;) {
    size_t left = all - passed, n;
    if (by_the_leaf(s)) check(pass_over(s, left, &n));
    else {
      entry next[TOGETHER];
      uint32_t m = 0;
      check(advance(s, next, left < TOGETHER ? (uint32_t)left : TOGETHER, &m, 0, NULL));
      s->steps++;
      n = m;
    }
    passed += n;
  }
  return Val_long(passed);
}

/* a Raw.t: where key and document lie, and whether the selector is sure */
enum { RAW = 6 };
static value raw_of(heap *h, const item *i) {
  value v = block(h, RAW - 1, 0);
  Field(v, 0) = Val_long((intnat)i->key.mv_data);
  Field(v, 1) = Val_long(i->key.mv_size);
  Field(v, 2) = Val_long((intnat)i->document.mv_data);
  Field(v, 3) = Val_long(i->document.mv_size);
  Field(v, 4) = Val_bool(i->sure);
  return v;
}

item item_of(value v) {
  return (item){ { Long_val(Field(v, 1)), (void *)Long_val(Field(v, 0)) }, { Long_val(Field(v, 3)), (void *)Long_val(Field(v, 2)) }, Bool_val(Field(v, 4)) };
}

value raw_list(const item *items, uint32_t n) {
  CAMLparam0();
  CAMLlocal1(list);
  heap h;
  list = Val_emptylist;
  if (n) begin(&h, n * (RAW + 3));
  while (n-- > 0) {
    room(&h, RAW + 3, (n + 1) * (RAW + 3));
    list = block2(&h, 0, raw_of(&h, &items[n]), list);
  }
  CAMLreturn(list);
}

value burrow_scan_items(value v) { return raw_list(batch_of(v)->items, batch_of(v)->count); }

/* one record by its key */
value burrow_raw_find(value txn, value table, value key) {
  entry e = { .key = { string_size(key), (void *)String_val(key) } };
  finder f = { 0 };
  check(find_all(&f, (MDB_txn *)Nativeint_val(txn), Int_val(table), &e, 1));
  if (!e.data.mv_data) return Val_none;
  item found = { e.key, e.data, 1 };
  heap h;
  begin(&h, RAW + 2);
  return block1(&h, Tag_some, raw_of(&h, &found));
}

value burrow_scan_ended(value v) { return Val_bool(Scan_val(v)->ended); }
value burrow_scan_documents(value v) { return Val_long(Scan_val(v)->documents); }

value burrow_scan_passed(value v) {
  scan *s = Scan_val(v);
  size_t runs = (size_t)(s->runs_end - s->runs);
  value passed = caml_alloc(runs, 0);
  for (size_t i = 0; i < runs; i++) Store_field(passed, i, Val_long(s->runs[i].passed));
  return passed;
}

value burrow_scan_estimate(value txn, value table, value lo, value hi) {
  MDB_val from = { string_size(lo), (void *)String_val(lo) }, to = { 0, NULL };
  size_t n;
  if (Is_some(hi)) to = (MDB_val){ string_size(Some_val(hi)), (void *)String_val(Some_val(hi)) };
  check(walk_estimate((MDB_txn *)Nativeint_val(txn), Int_val(table), from, to, &n));
  return Val_long(n);
}

value burrow_scan_close(value v) {
  scan *s = Scan_val(v);
  let_go(&s->asked);
  free(s->seen.all);
  free(s);
  return Val_unit;
}

/* ---- opening ------------------------------------------------------------------------------------------- */

/* Scan.how, and Scan.part list */
value burrow_scan_open(value txn, value records, value how, value capacity, value parts) {
  size_t n_parts = 0, n_runs = 0, merging = 0;
  counted asked = { 0 };
  for_each(p, parts) {
    size_t runs = 0;
    n_parts++;
    for_each(r, Field(p, 1)) {
      runs++;
      count_ranges(&asked, Field(r, 3));
      size_t before = asked.values;
      count_values(&asked, Field(r, 4));
      if (asked.values - before < (size_t)Long_val(Field(how, 1))) caml_invalid_argument("Scan.open_: each");
    }
    n_runs += runs;
    if (runs > 1 && runs > merging) merging = runs;
  }
  uint32_t items = (uint32_t)Long_val(capacity), room = merging == 0 ? 0 : merging > 512 ? 8 : (uint32_t)(4096 / merging);
  if (room > 64) room = 64;
  size_t size = sizeof(scan) + sizeof(batch) + items * sizeof(item) + n_runs * (sizeof(run) + room * sizeof(entry)) + n_parts * sizeof(part)
    + (n_runs + 1) * sizeof(uint32_t) + 7 + size_of(&asked);
  scan *s = malloc(size);
  if (!s) caml_raise_out_of_memory();
  memset(s, 0, offsetof(scan, place));
  s->txn = (MDB_txn *)Nativeint_val(txn);
  s->records = Int_val(records);
  s->once = Bool_val(Field(how, 0));
  s->each = (uint32_t)Long_val(Field(how, 1));
  s->asked.whole = Long_val(Field(how, 2));
  s->room = room;
  s->found = (batch *)(s + 1);
  s->found->room = items;
  s->found->count = 0;
  s->runs = (run *)&s->found->items[items];
  s->runs_end = s->runs + n_runs;
  entry *entries = (entry *)(s->runs + n_runs);
  s->part = s->parts_end = (part *)(entries + n_runs * room);
  s->next = (uint32_t *)(s->part + n_parts);
  begin_copy(&s->asked, &asked, (void *)(((uintptr_t)(s->next + n_runs + 1) + 7) & ~(uintptr_t)7));
  uint32_t n = 0;
  for_each(p, parts) {
    part *to = s->parts_end++;
    *to = (part){ Bool_val(Field(p, 0)), 0, Bool_val(Field(p, 2)), n, n };
    for_each(r, Field(p, 1)) {
      run *of = &s->runs[n++];
      memset(of, 0, sizeof(run));
      of->table = Int_val(Field(r, 0));
      of->index = Bool_val(Field(r, 1));
      of->entries = entries;
      of->prefix = (uint32_t)Long_val(Field(r, 2));
      of->stride = 1;
      entries += room;
      to->index |= of->index;
      of->at = s->asked.n_ranges;
      copy_ranges(&s->asked, Field(r, 3));
      of->end = s->asked.n_ranges;
      of->ask = s->asked.n_values;
      copy_values(&s->asked, Field(r, 4));
      of->asked_end = s->asked.n_values;
    }
    to->end = n;
  }
  if (n_parts == 0) s->ended = 1;
  else start_part(s);
  return caml_copy_nativeint((intnat)s);
}

value burrow_raw_copy(value at, value size) { return caml_alloc_initialized_string(Long_val(size), (const char *)Long_val(at)); }
