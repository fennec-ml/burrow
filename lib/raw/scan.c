#include "scan.h"

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <errno.h>
#include <stdlib.h>

#include "compare.h"
#include "filter.h"
#include "hash.h"
#include "heap.h"

typedef struct { MDB_val lo, hi; } range; /* no hi.mv_data: to the end */

/* the ranges at..end one after the other; of the entries that were read, first..last are still to come */
typedef struct { walk walk; entry *entries; uint32_t prefix, at, end, first, last; } run;

/* the runs at..end merged; [passed] is how many of its entries or records were read */
typedef struct { MDB_dbi table; int entries, backwards; uint32_t at, end; size_t passed; } part;

typedef struct { MDB_val *all; uint32_t room, count; } set;

typedef struct {
  MDB_txn *txn;
  MDB_dbi records; /* where the entries of an index lead */
  part *parts, *part, *parts_end;
  run *runs;
  range *ranges;
  uint32_t room; /* for the entries of each run */
  uint32_t *next, live; /* a heap of the runs that have an entry */
  int once, ended;
  set seen;
  size_t documents; /* that were looked at */
  batch *found;
} scan;

#define Scan_val(v) ((scan *)Nativeint_val(v))

batch *batch_of(value v) { return Scan_val(v)->found; }

uint64_t burrow_seed;

value burrow_raw_seed(value seed) {
  burrow_seed = (uint64_t)Long_val(seed) * 0x9e3779b97f4a7c15ull;
  return Val_unit;
}

static void check(int rc) {
  if (rc == MDB_SUCCESS) return;
  value args[2] = { Val_int(rc), Val_unit };
  args[1] = caml_copy_string(mdb_strerror(rc));
  caml_raise_with_args(*caml_named_value("burrow_lmdb_error"), 2, args);
}

/* ---- which were there already ------------------------------------------------------------- */

static int same(const MDB_val *a, const MDB_val *b) { return a->mv_size == b->mv_size && memcmp(a->mv_data, b->mv_data, a->mv_size) == 0; }

/* 1 if it is new, 0 if not, -1 without memory */
static int add(set *s, const MDB_val *key) {
  if (2 * s->count >= s->room) {
    set more = { calloc(s->room ? 2 * s->room : 64, sizeof(MDB_val)), s->room ? 2 * s->room : 64, 0 };
    if (!more.all) return -1;
    for (uint32_t i = 0; i < s->room; i++)
      if (s->all[i].mv_data) add(&more, &s->all[i]);
    free(s->all);
    *s = more;
  }
  uint32_t i = hash(key->mv_data, key->mv_size) & (s->room - 1);
  for (; s->all[i].mv_data; i = (i + 1) & (s->room - 1))
    if (same(&s->all[i], key)) return 0;
  s->all[i] = *key;
  s->count++;
  return 1;
}

/* ---- one run --------------------------------------------------------------------------------- */

/* the next range of the run, or MDB_NOTFOUND */
static int next_range(scan *s, run *r) {
  if (r->at >= r->end) return MDB_NOTFOUND;
  range *in = &s->ranges[r->at++];
  return walk_start(&r->walk, s->txn, s->part->table, in->lo, in->hi, s->part->backwards);
}

/* a range with room for one key only: it goes to what is next behind that */
static int is_one(const range *in) {
  return in->hi.mv_data && in->hi.mv_size == in->lo.mv_size + 1 && ((char *)in->hi.mv_data)[in->lo.mv_size] == 0
    && memcmp(in->lo.mv_data, in->hi.mv_data, in->lo.mv_size) == 0;
}

/* such ranges are looked up together */
static int read_single(scan *s, run *r, entry *into, uint32_t most, uint32_t *n) {
  uint32_t m = 0;
  while (m < most && r->at < r->end && is_one(&s->ranges[r->at])) into[m++].key = s->ranges[r->at++].lo;
  int rc = find_all(s->txn, s->part->table, into, m);
  *n = 0;
  for (uint32_t i = 0; i < m && rc == MDB_SUCCESS; i++)
    if (into[i].data.mv_data) into[(*n)++] = into[i];
  return rc;
}

/* some entries, or MDB_NOTFOUND */
static int read_on(scan *s, run *r, entry *into, uint32_t most, uint32_t *n) {
  *n = 0;
  while (*n < most) {
    uint32_t m;
    int rc = walk_next(&r->walk, into + *n, most - *n, &m);
    if (rc == MDB_SUCCESS && m == 0) {
      if (r->at < r->end && is_one(&s->ranges[r->at])) rc = read_single(s, r, into + *n, most - *n, &m);
      else rc = next_range(s, r);
    }
    if (rc == MDB_NOTFOUND && *n > 0) return MDB_SUCCESS;
    if (rc != MDB_SUCCESS) return rc;
    *n += m;
  }
  return MDB_SUCCESS;
}

/* ---- several, merged: the entry whose key is next behind the prefix of its run --------------------- */

static int before(scan *s, uint32_t a, uint32_t b) {
  run *x = &s->runs[a], *y = &s->runs[b];
  const MDB_val *k = &x->entries[x->first].key, *l = &y->entries[y->first].key;
  int c = compare_text((char *)k->mv_data + x->prefix, k->mv_size - x->prefix, (char *)l->mv_data + y->prefix, l->mv_size - y->prefix);
  return s->part->backwards ? c > 0 : c < 0;
}

static void sink(scan *s, uint32_t i) {
  uint32_t *heap = s->next, moved = heap[i];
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
  r->first = 0;
  return read_on(s, r, r->entries, most < s->room ? most : s->room, &r->last);
}

static int merged(scan *s) { return s->part->end - s->part->at > 1; }

static int start_part(scan *s) {
  s->live = 0;
  if (!merged(s)) return MDB_SUCCESS;
  for (uint32_t i = s->part->at; i < s->part->end; i++) {
    int rc = fill(s, &s->runs[i]);
    if (rc == MDB_SUCCESS) s->next[s->live++] = i;
    else if (rc != MDB_NOTFOUND) return rc;
  }
  for (uint32_t i = s->live / 2; i-- > 0;) sink(s, i);
  return MDB_SUCCESS;
}

/* the next entries of this part, or MDB_NOTFOUND */
static int in_part(scan *s, entry *into, uint32_t most, uint32_t *n) {
  *n = 0;
  if (!merged(s)) return s->part->at < s->part->end ? read_on(s, &s->runs[s->part->at], into, most, n) : MDB_NOTFOUND;
  if (s->live == 0) return MDB_NOTFOUND;
  while (*n < most && s->live > 0) {
    run *r = &s->runs[s->next[0]];
    into[(*n)++] = r->entries[r->first++];
    if (r->first == r->last) {
      int rc = fill(s, r);
      if (rc == MDB_NOTFOUND) s->next[0] = s->next[--s->live];
      else if (rc != MDB_SUCCESS) return rc;
    }
    if (s->live > 1) sink(s, 0);
  }
  return MDB_SUCCESS;
}

/* ---- the whole ------------------------------------------------------------------------------------------ */

static int next_part(scan *s) {
  if (++s->part < s->parts_end) return start_part(s);
  s->ended = 1;
  return MDB_SUCCESS;
}

/* What the next entries lead to: their data, if [fetch], and keys. It can be nothing before the end. */
static int advance(scan *s, entry *into, uint32_t most, uint32_t *n, int fetch) {
  int entries = s->part->entries, rc = in_part(s, into, most, n);
  if (rc == MDB_NOTFOUND) return next_part(s);
  if (rc != MDB_SUCCESS) return rc;
  s->part->passed += *n;
  if (entries) for (uint32_t i = 0; i < *n; i++) into[i].key = into[i].data;
  if (s->once) {
    uint32_t all = *n;
    *n = 0;
    for (uint32_t i = 0; i < all; i++) {
      int added = add(&s->seen, &into[i].key);
      if (added < 0) return ENOMEM;
      if (added) into[(*n)++] = into[i];
    }
  }
  if (fetch) s->documents += *n;
  return entries && fetch ? find_all(s->txn, s->records, into, *n) : MDB_SUCCESS;
}

/* Nothing here allocates, so what [test] is made of does not move. The caller comes back after so many documents, for other
   domains wait for this one whenever they collect. */
enum { AT_ONCE = 4096, TOGETHER = 32 };

/* What is found goes into the batch, which has at most [wanted]. Those it is sure about are only counted if [counting]. */
static long go_on(scan *s, value test, uint32_t wanted, int counting) {
  entry next[TOGETHER];
  long sure = 0;
  uint32_t n;
  batch *b = s->found;
  b->count = 0;
  for (uint32_t seen = 0; seen < AT_ONCE && b->count < wanted && !s->ended; seen += n) {
    uint32_t left = wanted - b->count;
    check(advance(s, next, left < TOGETHER ? left : TOGETHER, &n, 1));
    for (uint32_t i = 0; i < n; i++) {
      if (!next[i].data.mv_data) continue;
      item found = { next[i].key, next[i].data, 1 };
      enum answer a = Is_long(test) ? YES : passes(Field(test, 0), document(&found));
      if (a == NO) continue;
      found.sure = a == YES;
      if (counting && found.sure) sure++;
      else b->items[b->count++] = found;
    }
  }
  return sure;
}

value burrow_scan_next(value v, value test, value most) {
  batch *b = batch_of(v);
  go_on(Scan_val(v), test, Long_val(most) < b->room ? (uint32_t)Long_val(most) : b->room, 0);
  return Val_long(b->count);
}

value burrow_scan_count(value v, value test) { return Val_long(go_on(Scan_val(v), test, batch_of(v)->room, 1)); }

/* whole leaves of them, unless each has to be looked at */
static int pass_over(scan *s, size_t most, size_t *n) {
  *n = 0;
  if (s->once || merged(s)) {
    entry passed[TOGETHER];
    uint32_t m = 0;
    int rc = advance(s, passed, most < TOGETHER ? (uint32_t)most : TOGETHER, &m, 0);
    *n = m;
    return rc;
  }
  if (s->part->at == s->part->end) return next_part(s);
  run *r = &s->runs[s->part->at];
  int rc = walk_skip(&r->walk, most, n);
  s->part->passed += *n;
  if (rc != MDB_SUCCESS || *n > 0) return rc;
  rc = next_range(s, r);
  return rc == MDB_NOTFOUND ? next_part(s) : rc;
}

value burrow_scan_skip(value v, value most) {
  scan *s = Scan_val(v);
  size_t all = Long_val(most) < 16 * AT_ONCE ? Long_val(most) : 16 * AT_ONCE, passed = 0, n;
  for (int i = 0; i < AT_ONCE / TOGETHER && passed < all && !s->ended; i++, passed += n) check(pass_over(s, all - passed, &n));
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
  check(find_all((MDB_txn *)Nativeint_val(txn), Int_val(table), &e, 1));
  if (!e.data.mv_data) return Val_none;
  item found = { e.key, e.data, 1 };
  heap h;
  begin(&h, RAW + 2);
  return block1(&h, Tag_some, raw_of(&h, &found));
}

value burrow_scan_ended(value v) { return Val_bool(Scan_val(v)->ended); }

/* how many documents were looked at, and what was read of each part */
value burrow_scan_passed(value v) {
  scan *s = Scan_val(v);
  size_t parts = (size_t)(s->parts_end - s->parts);
  value passed = caml_alloc(1 + parts, 0);
  Store_field(passed, 0, Val_long(s->documents));
  for (size_t i = 0; i < parts; i++) Store_field(passed, 1 + i, Val_long(s->parts[i].passed));
  return passed;
}

value burrow_scan_close(value v) {
  scan *s = Scan_val(v);
  free(s->seen.all);
  free(s);
  return Val_unit;
}

/* ---- opening: the plan is copied, for the collector may move it ------------------------------------------- */

#define for_each(x, l) for (value l_##x = (l), x; l_##x != Val_emptylist && (x = Field(l_##x, 0), 1); l_##x = Field(l_##x, 1))

static MDB_val copied(value v, char **into) {
  MDB_val s = { string_size(v), *into };
  memcpy(*into, String_val(v), s.mv_size);
  *into += s.mv_size + 1; /* so that no two are at one place, and none is nowhere */
  return s;
}

/* [parts] has records of the table, whether it is an index, whether to go backwards, and runs: a prefix and ranges */
value burrow_scan_open(value txn, value records, value once, value capacity, value parts) {
  size_t n_parts = 0, n_runs = 0, n_ranges = 0, text = 0, merging = 0;
  for_each(p, parts) {
    size_t runs = 0;
    n_parts++;
    for_each(r, Field(p, 3)) {
      runs++;
      for_each(g, Field(r, 1)) {
        n_ranges++;
        text += string_size(Field(g, 0)) + 1;
        if (Is_some(Field(g, 1))) text += string_size(Some_val(Field(g, 1))) + 1;
      }
    }
    n_runs += runs;
    if (runs > 1 && runs > merging) merging = runs;
  }
  uint32_t items = (uint32_t)Long_val(capacity), room = merging == 0 ? 0 : merging > 512 ? 8 : (uint32_t)(4096 / merging);
  if (room > 64) room = 64;
  size_t size = sizeof(scan) + sizeof(batch) + items * sizeof(item) + n_runs * (sizeof(run) + room * sizeof(entry)) + n_ranges * sizeof(range)
    + n_parts * sizeof(part) + n_runs * sizeof(uint32_t) + text;
  scan *s = malloc(size);
  if (!s) caml_raise_out_of_memory();
  memset(s, 0, sizeof(scan));
  s->txn = (MDB_txn *)Nativeint_val(txn);
  s->records = Int_val(records);
  s->once = Bool_val(once);
  s->room = room;
  s->found = (batch *)(s + 1);
  s->found->room = items;
  s->found->count = 0;
  s->runs = (run *)&s->found->items[items];
  entry *entries = (entry *)(s->runs + n_runs);
  s->ranges = (range *)(entries + n_runs * room);
  s->parts = (part *)(s->ranges + n_ranges);
  s->part = s->parts_end = s->parts;
  s->next = (uint32_t *)(s->part + n_parts);
  char *into = (char *)(s->next + n_runs);
  uint32_t run_ = 0, range_ = 0;
  for_each(p, parts) {
    part *to = s->parts_end++;
    *to = (part){ Int_val(Field(p, 0)), Bool_val(Field(p, 1)), Bool_val(Field(p, 2)), run_, run_, 0 };
    for_each(r, Field(p, 3)) {
      run *of = &s->runs[run_++];
      memset(of, 0, sizeof(run));
      of->entries = entries;
      entries += room;
      of->prefix = (uint32_t)Long_val(Field(r, 0));
      of->at = range_;
      for_each(g, Field(r, 1)) {
        range *in = &s->ranges[range_++];
        in->lo = copied(Field(g, 0), &into);
        in->hi = (MDB_val){ 0, NULL };
        if (Is_some(Field(g, 1))) in->hi = copied(Some_val(Field(g, 1)), &into);
      }
      of->end = range_;
    }
    to->end = run_;
  }
  int rc = MDB_SUCCESS;
  if (n_parts == 0) s->ended = 1;
  else rc = start_part(s);
  if (rc != MDB_SUCCESS) {
    free(s);
    check(rc);
  }
  return caml_copy_nativeint((intnat)s);
}

value burrow_raw_copy(value at, value size) { return caml_alloc_initialized_string(Long_val(size), (const char *)Long_val(at)); }
