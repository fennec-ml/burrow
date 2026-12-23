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

static int compare_keys(const MDB_val *a, const MDB_val *b) { return compare_text(a->mv_data, a->mv_size, b->mv_data, b->mv_size); }

/* to the first entry at or after the one the cursor is at, or in the ranges that follow */
static int settle(run *r, range *ranges, int backwards, int rc) {
  for (;;) {
    if (rc == MDB_SUCCESS) {
      range *in = &ranges[r->at];
      if (backwards ? compare_keys(&r->key, &in->lo) >= 0 : !in->hi.mv_data || compare_keys(&r->key, &in->hi) < 0) return MDB_SUCCESS;
    } else if (rc != MDB_NOTFOUND) return rc;
    if (++r->at >= r->end) return MDB_NOTFOUND;
    range *in = &ranges[r->at];
    r->key = backwards ? in->hi : in->lo;
    if (!backwards) rc = mdb_cursor_get(r->cursor, &r->key, &r->data, in->lo.mv_size ? MDB_SET_RANGE : MDB_FIRST);
    else {
      rc = in->hi.mv_data ? mdb_cursor_get(r->cursor, &r->key, &r->data, MDB_SET_RANGE) : MDB_NOTFOUND;
      if (rc == MDB_SUCCESS || rc == MDB_NOTFOUND) rc = mdb_cursor_get(r->cursor, &r->key, &r->data, rc == MDB_SUCCESS ? MDB_PREV : MDB_LAST);
    }
  }
}

static int start(run *r, range *ranges, int backwards) { r->at--; return settle(r, ranges, backwards, MDB_NOTFOUND); }

static int step(run *r, range *ranges, int backwards) {
  return settle(r, ranges, backwards, mdb_cursor_get(r->cursor, &r->key, &r->data, backwards ? MDB_PREV : MDB_NEXT));
}

/* ---- several, merged: the entry whose key is next behind the prefix of its run --------------------- */

static int before(scan *s, uint32_t a, uint32_t b) {
  run *x = &s->runs[a], *y = &s->runs[b];
  MDB_val k = { x->key.mv_size - x->prefix, (char *)x->key.mv_data + x->prefix }, l = { y->key.mv_size - y->prefix, (char *)y->key.mv_data + y->prefix };
  int c = compare_keys(&k, &l);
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

static int start_part(scan *s) {
  part *p = s->part;
  s->live = 0;
  for (uint32_t i = p->at; i < p->end; i++) {
    int rc = mdb_cursor_open(s->txn, p->table, &s->runs[i].cursor);
    if (rc == MDB_SUCCESS) rc = start(&s->runs[i], s->ranges, p->backwards);
    if (rc == MDB_SUCCESS) s->next[s->live++] = i;
    else if (rc != MDB_NOTFOUND) return rc;
  }
  for (uint32_t i = s->live / 2; i-- > 0;) sink(s, i);
  return MDB_SUCCESS;
}

static void end_part(scan *s) {
  for (uint32_t i = s->part->at; i < s->part->end; i++) {
    if (s->runs[i].cursor) mdb_cursor_close(s->runs[i].cursor);
    s->runs[i].cursor = NULL;
  }
}

/* ---- the whole ------------------------------------------------------------------------------------------ */

/* The document of the next entry, or MDB_NOTFOUND if that one was there already, or there is none. */
static int advance(scan *s, item *found, int fetch) {
  while (s->live == 0) {
    end_part(s);
    if (++s->part >= s->parts_end) { s->part--; s->ended = 1; return MDB_NOTFOUND; }
    int rc = start_part(s);
    if (rc != MDB_SUCCESS) return rc;
  }
  run *r = &s->runs[s->next[0]];
  int entries = s->part->entries, rc;
  found->key = entries ? r->data : r->key;
  found->document = r->data;
  /* the cursor goes on before the document is looked at, which the map holds still */
  rc = step(r, s->ranges, s->part->backwards);
  if (rc == MDB_NOTFOUND) s->next[0] = s->next[--s->live];
  else if (rc != MDB_SUCCESS) return rc;
  if (s->live > 1) sink(s, 0);
  if (s->once) {
    int added = add(&s->seen, &found->key);
    if (added < 0) return ENOMEM;
    if (!added) return MDB_NOTFOUND;
  }
  return entries && fetch ? mdb_cursor_get(s->documents, &found->key, &found->document, MDB_SET) : MDB_SUCCESS;
}

/* Nothing here allocates, so what [test] is made of does not move. The caller comes back after so many documents, for other
   domains wait for this one whenever they collect. */
enum { AT_ONCE = 4096 };

/* What is found goes into the batch, which has at most [wanted]. Those it is sure about are only counted if [counting]. */
static long go_on(scan *s, value test, uint32_t wanted, int counting) {
  long sure = 0;
  s->count = 0;
  for (int i = 0; i < AT_ONCE && s->count < wanted && !s->ended; i++) {
    item *found = &s->items[s->count];
    int rc = advance(s, found, 1);
    if (rc == MDB_NOTFOUND) continue;
    if (rc != MDB_SUCCESS) check(rc);
    enum answer a = Is_long(test) ? YES : passes(Field(test, 0), document(found));
    if (a == NO) continue;
    found->sure = a == YES;
    if (counting && found->sure) sure++; else s->count++;
  }
  return sure;
}

value burrow_scan_next(value v, value test, value most) {
  scan *s = Scan_val(v);
  go_on(s, test, Long_val(most) < s->room ? (uint32_t)Long_val(most) : s->room, 0);
  return Val_long(s->count);
}

value burrow_scan_count(value v, value test) { return Val_long(go_on(Scan_val(v), test, Scan_val(v)->room, 1)); }

value burrow_scan_skip(value v, value most) {
  scan *s = Scan_val(v);
  long n = 0;
  item passed;
  for (int i = 0; i < AT_ONCE && n < Long_val(most) && !s->ended; i++) {
    int rc = advance(s, &passed, 0);
    if (rc == MDB_SUCCESS) n++;
    else if (rc != MDB_NOTFOUND) check(rc);
  }
  return Val_long(n);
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

/* the batch as a list */
value burrow_scan_items(value v) {
  CAMLparam0();
  CAMLlocal1(list);
  scan *s = Scan_val(v);
  heap h;
  list = Val_emptylist;
  if (s->count) begin(&h, s->count * (RAW + 3));
  for (uint32_t i = s->count; i-- > 0;) {
    room(&h, RAW + 3, (i + 1) * (RAW + 3));
    list = block2(&h, 0, raw_of(&h, &s->items[i]), list);
  }
  CAMLreturn(list);
}

/* one record by its key */
value burrow_raw_find(value txn, value table, value key) {
  MDB_val k = { string_size(key), (void *)String_val(key) };
  item found = { .key = k, .sure = 1 };
  int rc = mdb_get((MDB_txn *)Nativeint_val(txn), Int_val(table), &k, &found.document);
  if (rc == MDB_NOTFOUND) return Val_none;
  check(rc);
  heap h;
  begin(&h, RAW + 2);
  return block1(&h, Tag_some, raw_of(&h, &found));
}

value burrow_scan_ended(value v) { return Val_bool(Scan_val(v)->ended); }

value burrow_scan_close(value v) {
  scan *s = Scan_val(v);
  end_part(s);
  if (s->documents) mdb_cursor_close(s->documents);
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
value burrow_scan_open(value txn, value documents, value once, value room, value parts) {
  size_t n_parts = 0, n_runs = 0, n_ranges = 0, text = 0, entries = 0, capacity = Long_val(room);
  for_each(p, parts) {
    n_parts++;
    entries |= Bool_val(Field(p, 1));
    for_each(r, Field(p, 3)) {
      n_runs++;
      for_each(g, Field(r, 1)) {
        n_ranges++;
        text += string_size(Field(g, 0)) + 1;
        if (Is_some(Field(g, 1))) text += string_size(Some_val(Field(g, 1))) + 1;
      }
    }
  }
  size_t items = sizeof(scan) + capacity * sizeof(item);
  char *memory = malloc(items + n_parts * sizeof(part) + n_runs * (sizeof(run) + sizeof(uint32_t)) + n_ranges * sizeof(range) + text);
  if (!memory) check(ENOMEM);
  scan *s = (scan *)memory;
  memset(s, 0, sizeof(scan));
  s->txn = (MDB_txn *)Nativeint_val(txn);
  s->once = Bool_val(once);
  s->room = (uint32_t)capacity;
  s->runs = (run *)(memory + items);
  s->ranges = (range *)(s->runs + n_runs);
  part *p_ = (part *)(s->ranges + n_ranges);
  s->next = (uint32_t *)(p_ + n_parts);
  char *into = (char *)(s->next + n_runs);
  s->part = p_;
  s->parts_end = p_ + n_parts;
  uint32_t run_ = 0, range_ = 0;
  for_each(p, parts) {
    *p_ = (part){ Int_val(Field(p, 0)), Bool_val(Field(p, 1)), Bool_val(Field(p, 2)), run_, run_ };
    for_each(r, Field(p, 3)) {
      run *to = &s->runs[run_++];
      *to = (run){ .prefix = (uint32_t)Long_val(Field(r, 0)), .at = range_, .end = range_ };
      for_each(g, Field(r, 1)) {
        range *in = &s->ranges[range_++];
        in->lo = copied(Field(g, 0), &into);
        in->hi = (MDB_val){ 0, NULL };
        if (Is_some(Field(g, 1))) in->hi = copied(Some_val(Field(g, 1)), &into);
        to->end++;
      }
    }
    p_->end = run_;
    p_++;
  }
  int rc = MDB_SUCCESS;
  if (n_parts == 0) s->ended = 1, s->part = s->parts_end = NULL;
  if (entries) rc = mdb_cursor_open(s->txn, Int_val(documents), &s->documents);
  if (rc == MDB_SUCCESS && n_parts) rc = start_part(s);
  value v = caml_copy_nativeint((intnat)s);
  if (rc != MDB_SUCCESS) {
    burrow_scan_close(v);
    check(rc);
  }
  return v;
}

value burrow_raw_copy(value at, value size) { return caml_alloc_initialized_string(Long_val(size), (const char *)Long_val(at)); }
