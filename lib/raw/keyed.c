/* See keyed.mli. */

#include <caml/alloc.h>
#include <caml/memory.h>

#include "beside.h"
#include "found.h"

/* Keyed.way */
enum { RECORDS, ENTRIES };

typedef struct { MDB_txn *txn; MDB_dbi records; finder finder; value counts; size_t bytes; items *found; } search;

static inline MDB_val text_of(value s) { return (MDB_val){ string_size(s), (void *)String_val(s) }; }

/* the documents of these ids, each found for one of the keys */
static int look_up(search *s, entry *wanted, const uint32_t *of, uint32_t n, int must_be_there) {
  const int rc = find_all(&s->finder, s->txn, s->records, wanted, n);
  if (rc != MDB_SUCCESS) return rc;
  for (uint32_t i = 0; i < n; i++) {
    if (!wanted[i].data.mv_data) {
      if (must_be_there) return MDB_CORRUPTED;
      continue;
    }
    s->found->items[s->found->count++] = (item){ wanted[i].key, wanted[i].data, 1 };
    s->bytes += wanted[i].data.mv_size;
    Field(s->counts, of[i]) = Val_long(Long_val(Field(s->counts, of[i])) + 1);
  }
  return MDB_SUCCESS;
}

/* So many more at once, and never more than there is room for. A few large documents are as much as many small ones. */
static uint32_t so_many(const search *s, uint32_t before, uint32_t together) {
  const uint32_t most = so_many_after(before, together, 0, 1, s->bytes, s->found->count), left = s->found->room - s->found->count;
  return s->bytes >= BYTES ? 0 : most < left ? most : left;
}

static int by_records(search *s, value keys, uint32_t *at, uint32_t together) {
  const uint32_t all = (uint32_t)Wosize_val(keys);
  entry wanted[MOST_TOGETHER];
  uint32_t of[MOST_TOGETHER], n = AT_FIRST;
  for (int rc; *at < all && (n = so_many(s, n, together)) > 0;) {
    if (n > all - *at) n = all - *at;
    for (uint32_t i = 0; i < n; i++, ++*at) wanted[i] = (entry){ .key = text_of(Field(keys, *at)) }, of[i] = *at;
    if ((rc = look_up(s, wanted, of, n, 0)) != MDB_SUCCESS) return rc;
  }
  return MDB_SUCCESS;
}

/* The first key behind all that begin with this one, or nothing if there is none. */
static MDB_val behind_all(MDB_val key, uint8_t *room) {
  while (key.mv_size > 0 && ((bytes)key.mv_data)[key.mv_size - 1] == 0xff) key.mv_size--;
  if (key.mv_size == 0) return (MDB_val){ 0, NULL };
  memcpy(room, key.mv_data, key.mv_size);
  room[key.mv_size - 1]++;
  return (MDB_val){ key.mv_size, room };
}

/* It begins [behind] an entry of the first key, if that is one. If there are more of the last key, this is the last entry of it that was read. */
static int by_entries(search *s, MDB_dbi table, value keys, uint32_t *at, MDB_val *behind, uint32_t together) {
  const uint32_t all = (uint32_t)Wosize_val(keys);
  entry wanted[MOST_TOGETHER];
  uint32_t of[MOST_TOGETHER], n = AT_FIRST;
  uint8_t from[LONGEST_KEY + 1], ends[2][LONGEST_KEY]; /* a way looks back at the end of its last range when it goes to the next one */
  walk way = { 0 };
  MDB_val after = *behind, last = { 0, NULL };
  int rc, begun = 0;
  size_t steps = 0;
  if (after.mv_size > LONGEST_KEY) return MDB_BAD_VALSIZE;
  while (*at < all && steps < STEPS && (n = so_many(s, n, together)) > 0) {
    uint32_t m = 0, got;
    while (*at < all && m < n && steps < STEPS) {
      if (!begun) {
        const MDB_val key = text_of(Field(keys, *at));
        MDB_val lo = key;
        if (key.mv_size > LONGEST_KEY) return MDB_BAD_VALSIZE;
        if (after.mv_size > 0) {
          memcpy(from, after.mv_data, after.mv_size);
          from[after.mv_size] = 0;
          lo = (MDB_val){ after.mv_size + 1, from };
          after.mv_size = 0;
        }
        if ((rc = walk_on(&way, s->txn, table, lo, behind_all(key, ends[*at % 2]), 0)) != MDB_SUCCESS) return rc;
        begun = 1;
        steps++;
      }
      if ((rc = walk_next(&way, wanted + m, n - m, &got)) != MDB_SUCCESS) return rc;
      for (uint32_t i = m; i < m + got; i++) of[i] = *at;
      m += got;
      steps += got;
      if (got == 0 || walk_is_over(&way)) begun = 0, ++*at;
    }
    if (m == 0) continue;
    last = wanted[m - 1].key;
    for (uint32_t i = 0; i < m; i++) if ((wanted[i].key = id_of(&wanted[i])).mv_size == 0) return MDB_CORRUPTED;
    if ((rc = look_up(s, wanted, of, m, 1)) != MDB_SUCCESS) return rc;
  }
  *behind = begun ? last : (MDB_val){ 0, NULL };
  return MDB_SUCCESS;
}

value burrow_keyed_some(value txn, value way, value keys, value counts, value place) {
  CAMLparam0();
  CAMLlocal3(behind, found, next);
  union { items all; char room[sizeof(items) + GIVEN * sizeof(item)]; } of;
  search s = { .txn = (MDB_txn *)Nativeint_val(txn), .records = Int_val(Field(way, RECORDS)), .counts = counts, .found = &of.all };
  const value entries = Field(way, ENTRIES);
  uint32_t at = (uint32_t)Long_val(Field(place, 0));
  MDB_val last = text_of(Field(place, 1));
  of.all = (items){ 0, GIVEN };
  const uint32_t together = so_many_together(s.txn);
  check(Is_block(entries) ? by_entries(&s, Int_val(Field(entries, 0)), keys, &at, &last, together) : by_records(&s, keys, &at, together));
  behind = caml_alloc_initialized_string(last.mv_size, last.mv_size > 0 ? last.mv_data : "");
  next = caml_alloc_2(0, Val_long(at), behind);
  found = raw_list(of.all.items, of.all.count);
  CAMLreturn(caml_alloc_2(0, found, next));
}
