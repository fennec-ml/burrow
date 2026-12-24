/* Sorting the documents of a scan. Of each only the key is kept, and where it lies. They are sorted in piles, and those are
   merged when they are asked for, so that no call takes long, however many there are. If only the first so many are wanted, a
   pile is cut to them when it is full, and what comes after the last of them is not even added.

   A text is a key with the id of its document, so that those with equal keys come by their ids, and one page after the other shows each
   of them once. Behind it is its item.

   An entry of an index can have the whole key. Then its document is not fetched before it is given, unless it has to say whether it counts at all: that
   is asked before a pile is cut, of the first ones first, and of no more than it takes to know those that are wanted. If all of a pile are too few, it is
   not worth it, and the next ones are asked as they come until there are enough. And if it has only the beginning of the key, that can say already that the
   document comes after those. Where the entries come in this order, the scan needs no more of them then. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>

#include "beside.h"
#include "collate.h"
#include "held.h"
#include "key.h"
#include "lines.h"
#include "queue.h"
#include "scan.h"

typedef struct { buffer texts; line *lines, first; uint32_t count, room, at; } pile; /* first: of those that are left, from [at] on */

typedef struct {
  taker taker; /* the first of all, for this is what the scan knows */
  size_t wanted, most, taken; /* most: in a pile */
  pile *piles; /* the last one is being filled */
  size_t count, room;
  size_t open, seen; /* so many in that one have not said yet whether they count, and so many entries came by */
  int merging, bounded, asks_all; /* bounded: nothing after [last] counts, which is in the last pile */
  line last;
  buffer other; /* where the texts of that go next */
  MDB_txn *txn; /* and where the documents are */
  MDB_dbi records;
  finder finder;
  uint32_t together; /* so many of them are fetched at once */
  size_t fetched;
  size_t asked_of, counted; /* so many were asked whether they count, and so many may */
  size_t brought; /* so many documents came from the scan */
} sort;

#define Sort_val(v) ((sort *)Nativeint_val(v))

enum { PILE = 4096, FEW = 8, MOST_CUT = 32768, MOST_BYTES = 1 << 26 };

/* ---- piles ------------------------------------------------------------------------------------------------ */

static void drop(pile *p) { free(p->texts.at); free(p->lines); }

static inline item item_of_line(const pile *p, const line *l) {
  item i;
  memcpy(&i, p->texts.at + l->at + l->size, sizeof i);
  return i;
}

/* leaves the first so many, whose texts move together; false without memory, as all of these */
static int leave(sort *s, pile *p, size_t count) {
  buffer *b = &s->other, old = p->texts;
  b->size = 0;
  p->count = (uint32_t)count;
  for (line *l = p->lines; l < p->lines + count; l++) {
    if (!put(b, old.at + l->at, l->size + sizeof(item))) return 0;
    *l = line_of(b->at, b->size - l->size - sizeof(item), l->size);
  }
  p->texts = *b;
  s->other = old;
  return 1;
}

/* Where so many have to be asked until those are known that are wanted, a pile has room for four times as many: it is full when there are four times as many in all. */
static void widen(sort *s, size_t asked) {
  const size_t most = asked < FEW ? 4 * FEW : asked < MOST_CUT / 2 ? 4 * asked : 2 * MOST_CUT;
  if (most > s->most) s->most = most;
}

/* Only those that are wanted, which are the first of its lines, with the last of them behind the others. The next time it is worth it when there are twice as many. */
static int cut(sort *s, pile *p) {
  const size_t most = 2 * s->wanted > FEW ? 2 * s->wanted : FEW;
  if (!leave(s, p, s->wanted)) return 0;
  s->bounded = 1;
  s->last = p->lines[s->wanted - 1];
  if (s->most < most) s->most = most;
  return 1;
}

/* Where the next one goes: the last pile, or a new one. If some have to be asked before that is cut, it takes more than it should until then. */
static pile *with_room(sort *s) {
  pile *p = s->count ? &s->piles[s->count - 1] : NULL;
  if (p && (p->count >= s->most || p->texts.size > MOST_BYTES)) {
    const int is_cut = s->wanted <= MOST_CUT && p->count >= (s->bounded ? 2 * s->wanted : s->wanted);
    if (is_cut && s->open) s->taker.has_enough = 1;
    else if (!is_cut) {
      sort_lines(p->texts.at, p->lines, p->count);
      p = NULL;
    } else {
      first_lines(p->texts.at, p->lines, p->count, s->wanted);
      if (!cut(s, p)) return NULL;
      if (s->asks_all) s->asks_all = 0, widen(s, s->seen);
    }
  }
  if (!p) {
    if (s->count == s->room) {
      pile *more = realloc(s->piles, (2 * s->room + 4) * sizeof(pile));
      if (!more) return NULL;
      s->piles = more;
      s->room = 2 * s->room + 4;
    }
    p = &s->piles[s->count++];
    *p = (pile){ .count = 0 };
    s->open = 0;
    s->bounded = s->wanted == 0; /* by a text that has no bytes: nothing is before that */
  }
  if (p->count == p->room) {
    uint32_t room = p->room ? 4 * p->room : FEW;
    line *more = realloc(p->lines, room * sizeof(line));
    if (!more) return NULL;
    p->lines = more;
    p->room = room;
  }
  return p;
}

/* the key of a document is at the end of the texts, from there on */
static int add(sort *s, pile *p, size_t from, const item *found) {
  buffer *b = &p->texts;
  s->taken++;
  if (!s->bounded || first_eight(b->at + from, b->size - from) <= s->last.start) {
    if (!put(b, found->key.mv_data, found->key.mv_size)) return 0;
    line l = line_of(b->at, from, b->size - from);
    if (!s->bounded || is_before(b->at, &l, b->at, &s->last)) {
      p->lines[p->count++] = l;
      s->open += !found->sure;
      return put(b, found, sizeof(item)) && b->size <= UINT32_MAX;
    }
  }
  b->size = from;
  return 1;
}

/* ---- what goes in ------------------------------------------------------------------------------------------ */

/* the least that a text can begin with that has this at its beginning */
static inline uint64_t least_with(bytes p, size_t size, bytes end, uint8_t turn) {
  const uint64_t n = end - p >= 8 ? load_big(p) : first_eight(p, end - p), all = turn ? ~n : n;
  return size < 8 ? all >> (64 - 8 * size) << (64 - 8 * size) : all;
}

/* whether all texts with this beginning come after the last one that counts */
static int is_behind(const sort *s, const buffer *b, size_t from) {
  const size_t size = b->size - from;
  return s->bounded && memcmp(b->at + from, b->at + s->last.at, size < s->last.size ? size : s->last.size) > 0;
}

/* Whether the first field says that already. Of many nearly all are behind those that are wanted, so only as much is read as it takes for this. */
static inline int comes_after(const sort *s, const entry *e, const sort_key *key, size_t whole) {
  const int first = key->field[0].at;
  bytes p = (bytes)e->key.mv_data + key->from, end = (bytes)e->key.mv_data + e->key.mv_size, next;
  if (!s->bounded || first < 0 || e->key.mv_size >= whole) return 0;
  for (int i = key->known; i < first; i++) if (!(p = behind(p, end, key->turned[i]))) return 0;
  return (next = behind(p, end, key->turned[first])) && least_with(p, next - p, end, key->field[0].turn) > s->last.start;
}

/* the text of an entry, unless one of its values has lost its end, or it has not all of the key and may be one of the first */
static enum taken take_in(sort *s, const entry *e, const sort_key *key, size_t whole) {
  const MDB_val id = id_of(e);
  const size_t size = e->key.mv_size - id.mv_size;
  bytes at[MOST_VALUES + 1], start = e->key.mv_data, end = start + (size < whole ? size : whole);
  MDB_val values[MOST_VALUES];
  at[key->known] = start + key->from;
  for (uint32_t i = key->known; i < key->values; i++) if (!(at[i + 1] = behind(at[i], end, key->turned[i]))) return NEEDED;
  for (uint32_t i = 0; i < key->fields; i++) {
    const int k = key->field[i].at;
    if (k < 0 && id.mv_size >= LONGEST_ID) return NEEDED;
    values[i] = k < 0 ? id : (MDB_val){ (size_t)(at[k + 1] - at[k]), (void *)at[k] };
  }
  pile *p = with_room(s);
  if (!p) return NO_ROOM;
  const size_t from = p->texts.size;
  enum taken taken = NEEDED;
  for (uint32_t i = 0; i < key->fields && taken == NEEDED; i++) {
    const size_t before = p->texts.size;
    if (!put(&p->texts, values[i].mv_data, values[i].mv_size)) return NO_ROOM;
    if (key->field[i].turn) turn_around(&p->texts, before);
    if (i + 1 == key->leads && is_behind(s, &p->texts, from)) taken = BEHIND;
  }
  if (!key->is_whole && taken == NEEDED && is_behind(s, &p->texts, from)) taken = TAKEN;
  if (!key->is_whole || taken == BEHIND) {
    p->texts.size = from;
    s->taken += taken != NEEDED;
    return taken;
  }
  if (!e->sure) widen(s, s->wanted);
  return add(s, p, from, &(item){ id, { 0, NULL }, e->sure }) ? TAKEN : NO_ROOM;
}

static enum taken take_entry(taker *by, const entry *e, const sort_key *key, size_t whole) {
  sort *s = (sort *)by;
  s->seen++;
  if (key->is_whole ? s->asks_all && !e->sure : !s->bounded) return NEEDED;
  if (!comes_after(s, e, key, whole)) return take_in(s, e, key, whole);
  s->taken++;
  return key->leads ? BEHIND : TAKEN;
}

value burrow_sort_create(value wanted) {
  sort *s = calloc(1, sizeof(sort));
  if (!s) caml_raise_out_of_memory();
  s->taker = (taker){ take_entry, 0, AT_FIRST, AT_FIRST };
  s->together = AT_FIRST;
  s->wanted = Long_val(wanted);
  s->most = s->wanted > MOST_CUT ? PILE : s->wanted > 0 ? s->wanted : 1;
  return caml_copy_nativeint((intnat)s);
}

value burrow_sort_close(value v) {
  sort *s = Sort_val(v);
  for (size_t i = 0; i < s->count; i++) drop(&s->piles[i]);
  free(s->piles);
  free(s->other.at);
  free(s);
  return Val_unit;
}

/* Fetches the documents of those that have none yet, MOST_TOGETHER at most, and asks those that are not sure whether they count. One that is gone does not. */
static void look_at(sort *s, item *some, uint32_t n, value test, enum answer *counts, size_t *work, size_t *size) {
  entry at[MOST_TOGETHER];
  uint32_t m = 0;
  for (uint32_t i = 0; i < n; i++) if (!some[i].document.mv_data) at[m++].key = some[i].key;
  if (m > 0) check(find_all(&s->finder, s->txn, s->records, at, m));
  s->fetched += m;
  const size_t before = *work, others = *size;
  for (uint32_t i = 0, k = 0; i < n; i++) {
    if (!some[i].document.mv_data) some[i].key = at[k].key, some[i].document = at[k++].data;
    counts[i] = !some[i].document.mv_data ? NO : some[i].sure || test == Val_none ? YES : passes(Some_val(test), document(&some[i]), work);
    s->asked_of++;
    s->counted += counts[i] != NO;
    some[i].sure = counts[i] == YES;
    *size += some[i].document.mv_size;
  }
  s->together = so_many_after(s->together, so_many_together(s->txn), *work - before, n, *size - others, n);
}

/* On with a full pile, for so many steps. What only OCaml can say goes to the items. It is to be called again if the pile is full still. */
static void settle(sort *s, value test, items *left, size_t until) {
  pile *p = &s->piles[s->count - 1];
  uint32_t known = 0, at = 0, steps = 0;
  const uint32_t few = s->wanted < AT_FIRST ? (uint32_t)s->wanted : AT_FIRST;
  size_t work = 0, size = 0;
  sort_lines(p->texts.at, p->lines, p->count);
  while (known < s->wanted && at < p->count && left->count < left->room && size < BYTES && steps + work / A_STEP < until) {
    item some[MOST_TOGETHER];
    enum answer counts[MOST_TOGETHER];
    uint32_t place[MOST_TOGETHER], n = 0, to = at;
    const uint32_t room = left->room - left->count, most = room < s->together ? room : s->together;
    /* as many as are missing, and if one has to be fetched, a few */
    for (size_t missing = s->wanted - known, enough = so_many_for(missing, s->asked_of, s->counted); to < p->count && n < most && (n < enough || (n > 0 && n < few)); to++) {
      const item it = item_of_line(p, &p->lines[to]);
      if (!it.sure) some[n] = it, place[n++] = to;
      else if (missing > 0) enough = --missing > 0 ? so_many_for(missing, s->asked_of, s->counted) : 0;
    }
    look_at(s, some, n, test, counts, &work, &size);
    for (uint32_t i = 0; at < to; at++) {
      const line l = p->lines[at];
      if (i < n && place[i] == at) {
        const enum answer answer = counts[i];
        if (answer == MAYBE) left->items[left->count++] = some[i], s->taken--;
        if (answer == YES) memcpy(p->texts.at + l.at + l.size, &some[i], sizeof(item));
        i++;
        if (answer != YES) continue;
      }
      p->lines[known++] = l;
    }
    s->open -= n;
    steps += n;
  }
  int done;
  if (known >= s->wanted) widen(s, at), done = cut(s, p);
  else if (at == p->count) {
    done = leave(s, p, known);
    s->asks_all = 1;
    s->most = s->wanted;
  } else {
    memmove(&p->lines[known], &p->lines[at], (p->count - at) * sizeof(line));
    if (!leave(s, p, known + p->count - at)) caml_raise_out_of_memory();
    return;
  }
  if (!done) caml_raise_out_of_memory();
  s->open = 0;
  s->taker.has_enough = 0;
}

/* Whether there are more than are wanted, and some of them have not said yet whether they count. */
static int is_full(const sort *s, const scan *from) {
  return s->taker.has_enough || (s->open > 0 && scan_is_over(from) && s->count == 1 && s->wanted <= MOST_CUT && s->wanted < s->piles->count);
}

value burrow_sort_full(value v, value from) { return Val_bool(is_full(Sort_val(v), scan_of(from))); }

/* Sorter.t */
enum { FIELDS = 0, COLLATION = 5 };

/* The next ones of a scan, for which about so many documents are looked at if it takes [most] of them. Afterwards those are among its items that OCaml has to decide
   about, and those that have a key which only OCaml can tell. */
value burrow_sort_take(value v, value from, value test, value order, value most) {
  sort *s = Sort_val(v);
  items *all = items_of(from);
  const size_t steps = Long_val(most) < STEPS ? (Long_val(most) < 2 * TOGETHER ? 2 * TOGETHER : Long_val(most)) : STEPS;
  uint32_t left = 0, wanted = all->room;
  const value fields = Field(order, FIELDS), letters = letters_of(Field(order, COLLATION));
  const uint32_t paths = length(fields);
  records_of(scan_of(from), &s->txn, &s->records);
  if (is_full(s, scan_of(from))) {
    all->count = 0;
    settle(s, test, all, steps);
    return Val_unit;
  }
  /* where documents are fetched to be sorted, a pile is cut before the next ones come: fewer of these will do then, but the more were cut before the less that changes */
  const sort_key *key = sort_key_of(scan_of(from));
  if (key && (s->asks_all || !key->is_whole)) {
    const pile *p = with_room(s);
    if (!p) caml_raise_out_of_memory();
    const size_t enough = s->most - p->count + (s->bounded ? s->brought / 8 : 0);
    if (enough < wanted) wanted = (uint32_t)enough;
  }
  check(next_entries(scan_of(from), test, wanted, steps, &s->taker));
  s->brought += all->count;
  for (uint32_t i = 0; i < all->count; i++) {
    const item *found = &all->items[i];
    pile *p = with_room(s);
    if (!p) caml_raise_out_of_memory();
    size_t start = p->texts.size;
    if (found->sure && !is_too_large(found, paths) && encode_for_sort(&p->texts, fields, document(found), letters)) {
      if (!add(s, p, start, found)) caml_raise_out_of_memory();
    } else {
      p->texts.size = start;
      all->items[left++] = *found;
    }
  }
  all->count = left;
  return Val_unit;
}

/* one that counts */
value burrow_sort_add(value v, value raw_, value key) {
  item found = item_of(raw_);
  found.sure = 1;
  pile *p = with_room(Sort_val(v));
  size_t from = p ? p->texts.size : 0;
  if (!p || !put(&p->texts, String_val(key), string_size(key)) || !add(Sort_val(v), p, from, &found)) caml_raise_out_of_memory();
  return Val_unit;
}

value burrow_sort_taken(value v) { return Val_long(Sort_val(v)->taken); }
value burrow_sort_fetched(value v) { return Val_long(Sort_val(v)->fetched); }

value burrow_sort_sure(value v) {
  const sort *s = Sort_val(v);
  size_t n = 0;
  for (size_t i = 0; i < s->count; i++) n += s->piles[i].count;
  return Val_long(n - s->open);
}

/* ---- the result -------------------------------------------------------------------------------------- */

static int before(const void *a, const void *b) {
  const pile *p = a, *q = b;
  return is_before(p->texts.at, &p->first, q->texts.at, &q->first);
}

/* false if there is no other, as in a pile whose documents were all left to OCaml */
static int go_on(pile *p) {
  if (p->at == p->count) return 0;
  p->first = line_of(p->texts.at, p->lines[p->at].at, p->lines[p->at].size);
  p->at++;
  return 1;
}

/* the piles, of which the last one is not sorted yet, become a queue */
static void begin_to_merge(sort *s) {
  size_t piles = s->count;
  if (s->merging) return;
  if (piles) sort_lines(s->piles[piles - 1].texts.at, s->piles[piles - 1].lines, s->piles[piles - 1].count);
  s->count = 0;
  for (size_t i = 0; i < piles; i++) {
    pile p = s->piles[i];
    if (go_on(&p)) rise(s->piles, s->count++, sizeof p, &p, before);
    else drop(&p);
  }
  s->merging = 1;
}

static item next_of_all(sort *s) {
  pile p = s->piles[0];
  const item found = item_of_line(&p, &p.first);
  if (!go_on(&p)) {
    drop(&p);
    p = s->piles[--s->count];
  }
  sink(s->piles, s->count, sizeof p, &p, before);
  return found;
}

value burrow_sort_ended(value v) { return Val_bool(Sort_val(v)->merging && Sort_val(v)->count == 0); }

value burrow_sort_skip(value v, value most) {
  sort *s = Sort_val(v);
  long n = 0;
  begin_to_merge(s);
  for (; n < STEPS && n < Long_val(most) && s->count; n++) next_of_all(s);
  return Val_long(n);
}

/* Only OCaml can say of those that are not sure whether they count. [only_keys]: nobody needs their documents, nor asks these. */
value burrow_sort_next(value v, value test, value most, value steps_, value only_keys) {
  sort *s = Sort_val(v);
  const size_t until = Long_val(steps_) < STEPS ? Long_val(steps_) : STEPS;
  item found[GIVEN];
  const uint32_t all = Long_val(most) < GIVEN ? (uint32_t)Long_val(most) : GIVEN;
  uint32_t n = 0;
  size_t work = 0, size = 0;
  begin_to_merge(s);
  /* unless entries came by, all of them have their documents, and count */
  if (Bool_val(only_keys) || s->seen == 0) while (n < all && s->count) found[n++] = next_of_all(s);
  for (uint32_t steps = 0; n < all && s->count && size < BYTES && steps + work / A_STEP < until;) {
    item *some = &found[n];
    enum answer counts[MOST_TOGETHER];
    /* if nothing is asked of them, all of them are given */
    uint32_t m = 0, at_once = test == Val_none ? so_many_together(s->txn) : s->together;
    while (m < at_once && n + m < all && s->count) some[m++] = next_of_all(s);
    look_at(s, some, m, test, counts, &work, &size);
    for (uint32_t i = 0; i < m; i++) if (counts[i] != NO) found[n++] = some[i];
    steps += m;
  }
  return raw_list(found, n);
}
