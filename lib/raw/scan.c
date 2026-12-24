#include "scan.h"

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <errno.h>
#include <stddef.h>

#include "beside.h"
#include "held.h"
#include "key.h"
#include "queue.h"
#include "room.h"
#include "seen.h"

/* Its [ranges] at..end one after the other. The first [ask] is of the values in their keys, and the second one of those in a range that is inside of the
   areas, as [inside] says of the one that is being read. Of the entries that were read first..last are still to come; [stride] is how many are read
   before the next look at whether they fit, and [passed] how many were read at all. If it has [groups] they come from there, and its own walk goes through
   those that are large. */
typedef struct groups groups;
typedef struct {
  walk walk;
  const range *ranges;
  entry *entries;
  MDB_dbi table;
  int index, backwards, inside;
  uint32_t prefix, at, end, first, last, stride;
  struct { uint32_t at, end; } ask[2];
  size_t passed;
  groups *groups;
} run;

/* Entries that go down by their first values and up by the others, or the other way around. Those with the same [n] first values, which are [turned] in the
   keys as this says, are a group. The run [way] goes from one to the next, and what it has read is kept until the group is whole, and is turned around then:
   that is what is [ready]. A [large] one is not kept: it is gone through from its other end. */
enum { KEPT = 64 };
struct groups {
  run way;
  uint32_t n, ready;
  range large; /* no lo.mv_data if there is none */
  uint8_t turned[MOST_VALUES], end[LONGEST_KEY];
  entry kept[KEPT];
};

/* The runs at..end merged. [certain]: what they lead to is let through, unless a key is in doubt about its place. The [key] has no fields if there is none,
   as where not all of them are of the same index. Pointers lie behind them in one piece of memory. */
typedef struct { _Alignas(8) int index /* one of them is */; int certain; uint32_t at, end; sort_key key; } part;

struct scan {
  MDB_txn *txn;
  MDB_dbi records; /* where the entries of an index lead */
  finder finder;
  part *part, *parts_end;
  run *runs, *runs_end;
  questions asked;
  uint32_t room; /* for the entries of each run */
  run **next; /* of a part, those that are not at their end: a queue */
  uint32_t live;
  uint32_t each; /* only one document for all keys that begin with the same values, so many */
  uint64_t nulls; /* bit by bit, the values that must not be null for that */
  uint32_t together; /* so many documents are looked up at once */
  uint32_t first, last; /* of those that were looked up, for they are still to be asked: enough were found before */
  size_t asked_of, counted; /* so many were asked whether they count, and so many may */
  enum { NEVER, IF_SEVERAL, ALWAYS } once; /* as in scan.mli */
  int ended;
  size_t steps, documents; /* what was looked at */
  size_t until;            /* so many steps, and what is asked now comes to an end */
  size_t size;             /* of all this, in one piece */
  set seen;
  MDB_val group; /* the key of the last entry, if [each] */
  uint8_t ahead[LONGEST_KEY]; /* the key that a run goes on to */
  entry looked_up[MOST_TOGETHER];
  items *found;
};

#define Scan_val(v) ((scan *)Nativeint_val(v))

items *items_of(value v) { return Scan_val(v)->found; }
scan *scan_of(value v) { return Scan_val(v); }
void records_of(const scan *s, MDB_txn **txn, MDB_dbi *records) { *txn = s->txn, *records = s->records; }
int scan_is_over(const scan *s) { return s->ended && s->first == s->last; }
const sort_key *sort_key_of(const scan *s) { return !s->ended && s->part->key.fields ? &s->part->key : NULL; }

/* ---- the values in a key ------------------------------------------------------------------------ */

/* what is behind all that begins with these bytes; nothing if there is nothing */
static size_t successor(uint8_t *at, size_t n) {
  while (n > 0 && at[n - 1] == 255) n--;
  if (n > 0) at[n - 1]++;
  return n;
}

static int is_asked(const run *r) { return r->ask[r->inside].at < r->ask[r->inside].end; }

static enum answer fits_in(const scan *s, const run *r, const entry *e, border *to) {
  return fits(&s->asked, r->ask[r->inside].at, r->ask[r->inside].end, e->key, id_of(e).mv_size, r->backwards, to);
}

static void end_way(run *r) { r->walk.at = r->walk.end, r->walk.more = 0; }

/* On from the key to what is behind [shared] bytes of it and the bound, or behind all that begins so. */
static int go_to(scan *s, run *r, const MDB_val *key, size_t shared, const MDB_val *bound, int *far) {
  size_t n = shared, more = bound ? bound->mv_size : 0;
  uint8_t *to = s->ahead;
  *far = 0;
  if (n + more > LONGEST_KEY) return MDB_SUCCESS;
  memcpy(to, key->mv_data, n);
  if (bound) memcpy(to + n, bound->mv_data, more);
  if (!bound && !r->backwards) n = successor(to, n);
  n += more;
  if (n > s->asked.whole) n = r->backwards ? successor(to, s->asked.whole) : s->asked.whole;
  if (n == 0) {
    end_way(r);
    return MDB_SUCCESS;
  }
  /* what was cut must not lead back */
  int c = compare_text(to, n, key->mv_data, key->mv_size);
  if (r->backwards ? c > 0 : c <= 0) return MDB_SUCCESS;
  return walk_to(&r->walk, (MDB_val){ n, to }, far);
}

/* a jump takes as long as so many steps */
enum { JUMPED = 5 };

/* Where it was not worth it to jump more are read before the next time. */
static uint32_t next_stride(const run *r, int far) { return far ? 1 : r->stride < TOGETHER ? 2 * r->stride : TOGETHER; }

/* Of the entries that were read, those that fit. If the last one does not, the next that does can be far, and is looked for. */
static int fitting(scan *s, run *r, entry *read, uint32_t *n) {
  const uint32_t all = *n;
  uint32_t kept = 0;
  int far = 0, rc = MDB_SUCCESS;
  enum answer fit = YES;
  border to;
  const MDB_val last = read[all - 1].key;
  for (uint32_t i = 0; i < all;) {
    const MDB_val key = read[i].key;
    fit = fits_in(s, r, &read[i], &to);
    /* they are in their order, and so what holds for the last one does for those before it */
    uint32_t same = i + 1;
    if (same < all && holds(&s->asked, &to, &key, &read[same].key, r->backwards)) {
      if (holds(&s->asked, &to, &key, &last, r->backwards)) same = all;
      else while (holds(&s->asked, &to, &key, &read[++same].key, r->backwards));
    }
    if (fit == NO) i = same;
    for (; i < same; i++) {
      if (fit == MAYBE) read[i].sure = 0;
      read[kept++] = read[i];
    }
  }
  *n = kept;
  if (fit == NO && !to.unknown) rc = go_to(s, r, &last, to.shared, to.bound, &far);
  if (far) s->steps += JUMPED;
  r->stride = next_stride(r, far);
  return rc;
}

/* ---- one run --------------------------------------------------------------------------------- */

/* the next range of the run, or MDB_NOTFOUND */
static int next_range(scan *s, run *r) {
  if (r->at >= r->end) return MDB_NOTFOUND;
  const range *in = &r->ranges[r->at++];
  r->inside = in->inside;
  s->steps++;
  return walk_on(&r->walk, s->txn, r->table, in->lo, in->hi, r->backwards);
}

/* a range with room for one key only: it goes to what is next behind that */
static int is_one(const range *in) {
  return in->hi.mv_data && in->hi.mv_size == in->lo.mv_size + 1 && ((char *)in->hi.mv_data)[in->lo.mv_size] == 0
    && memcmp(in->lo.mv_data, in->hi.mv_data, in->lo.mv_size) == 0;
}

/* such ranges are looked up together */
static int read_single(scan *s, run *r, entry *into, uint32_t most, uint32_t *n) {
  uint32_t m = 0;
  while (m < most && r->at < r->end && is_one(&r->ranges[r->at])) into[m++].key = r->ranges[r->at++].lo;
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

static int next_groups(scan *s, run *r, entry *into, uint32_t most, uint32_t *n);
static int next_of_large(scan *s, run *r);

/* some entries, or MDB_NOTFOUND at the end; none if there were too many that do not fit */
static int read_on(scan *s, run *r, entry *into, uint32_t most, uint32_t *n) {
  *n = 0;
  while (*n < most && s->steps < s->until) {
    uint32_t m = 0, left = most - *n;
    entry *to = into + *n;
    int rc;
    if (walk_is_over(&r->walk)) {
      if (r->groups) rc = r->at < r->end ? next_of_large(s, r) : next_groups(s, r, to, left, &m);
      else if (r->at < r->end && is_one(&r->ranges[r->at])) rc = read_single(s, r, to, left, &m);
      else rc = next_range(s, r);
    } else {
      rc = walk_next(&r->walk, to, is_asked(r) && left > r->stride ? r->stride : left, &m);
      s->steps += m;
      r->passed += m;
      for (uint32_t i = 0; i < m; i++) to[i].sure = s->part->certain;
      if (rc == MDB_SUCCESS && m > 0 && is_asked(r)) rc = fitting(s, r, to, &m);
    }
    if (rc == MDB_NOTFOUND && *n > 0) return MDB_SUCCESS;
    if (rc != MDB_SUCCESS) return rc;
    *n += m;
  }
  return MDB_SUCCESS;
}

/* ---- groups, each of them the other way around ------------------------------------------------------ */

/* the first values of a key, which all of its group have */
static MDB_val group_of(const groups *g, const MDB_val *key) {
  bytes start = key->mv_data, p = start;
  for (uint32_t i = 0; i < g->n && p; i++) p = behind(p, start + key->mv_size, g->turned[i]);
  return (MDB_val){ p ? (size_t)(p - start) : key->mv_size, key->mv_data };
}

static int is_of(const MDB_val *group, const MDB_val *key) {
  return key->mv_size >= group->mv_size && memcmp(key->mv_data, group->mv_data, group->mv_size) == 0;
}

static void turn_entries(entry *first, entry *end) {
  while (first < --end) {
    const entry e = *first;
    *first++ = *end;
    *end = e;
  }
}

static int is_empty(const range *r) {
  return r->hi.mv_data && compare_text(r->lo.mv_data, r->lo.mv_size, r->hi.mv_data, r->hi.mv_size) >= 0;
}

static int is_in(const range *r, const MDB_val *key) {
  return compare_text(r->lo.mv_data, r->lo.mv_size, key->mv_data, key->mv_size) <= 0
    && (!r->hi.mv_data || compare_text(key->mv_data, key->mv_size, r->hi.mv_data, r->hi.mv_size) < 0);
}

/* what two ranges have in common */
static range both(const range *a, const range *b) {
  range r = *a;
  if (compare_text(b->lo.mv_data, b->lo.mv_size, a->lo.mv_data, a->lo.mv_size) > 0) r.lo = b->lo;
  if (!a->hi.mv_data || (b->hi.mv_data && compare_text(b->hi.mv_data, b->hi.mv_size, a->hi.mv_data, a->hi.mv_size) < 0)) r.hi = b->hi;
  return r;
}

/* It is not kept if it goes on in the next leaf, or has no room. */
static int is_large(const groups *g, const MDB_val *group) {
  entry first, last;
  if (g->way.last == KEPT) return 1;
  return g->way.last >= AT_FIRST && walk_around(&g->way.walk, &first, &last) && is_of(group, g->way.backwards ? &first.key : &last.key);
}

/* The ranges that have some of a large one are those of the run now, and it begins with the last of them. */
static int begin_large(run *r, const MDB_val *group) {
  groups *g = r->groups;
  run *way = &g->way;
  if (group->mv_size > LONGEST_KEY) return MDB_CORRUPTED;
  memcpy(g->end, group->mv_data, group->mv_size);
  const size_t n = successor(g->end, group->mv_size);
  g->large = (range){ .lo = *group, .hi = { n, n > 0 ? g->end : NULL } };
  for (r->at = way->at - 1; r->at > 0 && !is_in(&r->ranges[r->at], &g->kept[0].key);) r->at--;
  for (r->end = way->at; r->end < way->end; r->end++) {
    const range in = both(&r->ranges[r->end], &g->large);
    if (is_empty(&in)) break;
  }
  r->stride = 1;
  way->at = r->end;
  way->first = way->last = 0;
  return MDB_SUCCESS;
}

static int next_of_large(scan *s, run *r) {
  const range in = both(&r->ranges[--r->end], &r->groups->large);
  r->inside = in.inside;
  s->steps++;
  return is_empty(&in) ? MDB_SUCCESS : walk_start(&r->walk, s->txn, r->table, in.lo, in.hi, r->backwards);
}

/* The way from group to group goes on behind the large one, in the last range that it has come to. */
static int leave_large(scan *s, groups *g) {
  run *way = &g->way;
  range behind = g->large;
  if (way->backwards) { behind.hi = behind.lo; behind.lo = (MDB_val){ 0, "" }; }
  else { behind.lo = behind.hi; behind.hi = (MDB_val){ 0, NULL }; }
  g->large.lo.mv_data = NULL;
  end_way(way);
  if (!behind.lo.mv_data) return MDB_SUCCESS;
  behind = both(&way->ranges[way->at - 1], &behind);
  s->steps++;
  return is_empty(&behind) ? MDB_SUCCESS : walk_start(&way->walk, s->txn, way->table, behind.lo, behind.hi, way->backwards);
}

/* It reads on until there are whole groups, or a large one. */
static int read_groups(scan *s, run *r, uint32_t wanted) {
  groups *g = r->groups;
  run *way = &g->way;
  uint32_t n = way->last - way->first; /* the beginning of the next one */
  int rc = g->large.lo.mv_data ? leave_large(s, g) : MDB_SUCCESS;
  if (rc != MDB_SUCCESS) return rc;
  memmove(g->kept, g->kept + way->first, n * sizeof(entry));
  way->last = n;
  for (way->first = g->ready = 0; g->ready == 0;) {
    const uint32_t enough = wanted >= n ? wanted + 1 - n : AT_FIRST, room = KEPT - n;
    uint32_t m, begun = 0;
    rc = read_on(s, way, g->kept + n, enough < room ? enough : room, &m);
    if (rc == MDB_NOTFOUND && n > 0) {
      turn_entries(g->kept, g->kept + n);
      g->ready = n;
      return MDB_SUCCESS;
    }
    if (rc != MDB_SUCCESS || m == 0) return rc;
    MDB_val group = group_of(g, &g->kept[0].key);
    for (uint32_t i = n > 0 ? n : 1; i < n + m; i++)
      if (!is_of(&group, &g->kept[i].key)) {
        turn_entries(g->kept + begun, g->kept + i);
        begun = i;
        group = group_of(g, &g->kept[i].key);
      }
    way->last = n += m;
    g->ready = begun;
    if (begun == 0 && is_large(g, &group)) return begin_large(r, &group);
  }
  return MDB_SUCCESS;
}

/* The next entries of whole groups, or none if a large one comes next. MDB_NOTFOUND at the end. */
static int next_groups(scan *s, run *r, entry *into, uint32_t most, uint32_t *n) {
  groups *g = r->groups;
  run *way = &g->way;
  *n = 0;
  if (way->first == g->ready) {
    const int rc = read_groups(s, r, most);
    if (rc != MDB_SUCCESS) return rc;
  }
  while (*n < most && way->first < g->ready) into[(*n)++] = g->kept[way->first++];
  return MDB_SUCCESS;
}

/* ---- several, merged: the entry whose key is next behind the prefix of its run ---------------------

   A run whose next entry is not known yet comes before all others, and so it is read on. */

static int before(const void *a, const void *b) {
  const run *x = *(run *const *)a, *y = *(run *const *)b;
  if (x->first == x->last || y->first == y->last) return x->first == x->last && y->first < y->last;
  const MDB_val *k = &x->entries[x->first].key, *l = &y->entries[y->first].key;
  if (x->groups) {
    const MDB_val g = group_of(x->groups, k), h = group_of(y->groups, l);
    const int c = compare_text((bytes)g.mv_data + x->prefix, g.mv_size - x->prefix, (bytes)h.mv_data + y->prefix, h.mv_size - y->prefix);
    if (c != 0) return x->backwards ? c < 0 : c > 0;
  }
  int c = compare_text((bytes)k->mv_data + x->prefix, k->mv_size - x->prefix, (bytes)l->mv_data + y->prefix, l->mv_size - y->prefix);
  return x->backwards ? c > 0 : c < 0;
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
  if (merged(s)) for (uint32_t i = s->part->at; i < s->part->end; i++) s->next[s->live++] = &s->runs[i];
}

/* The next entries of this part, or MDB_NOTFOUND at its end. */
static int in_part(scan *s, entry *into, uint32_t most, uint32_t *n) {
  *n = 0;
  if (!merged(s)) {
    run *r = &s->runs[s->part->at];
    int rc = s->part->at < s->part->end ? read_on(s, r, into, most, n) : MDB_NOTFOUND;
    if (s->each && *n > 0) s->group = into[*n - 1].key;
    return rc;
  }
  if (s->live == 0) return MDB_NOTFOUND;
  while (*n < most && s->live > 0) {
    run *r = s->next[0];
    if (r->first < r->last) {
      into[*n] = r->entries[r->first++];
      /* beside the entries of an index a record is known by its key alone, and looked up with what they lead to */
      if (r->index != s->part->index) into[*n].data = (MDB_val){ 0, NULL };
      ++*n;
    } else {
      int rc = fill(s, r);
      if (rc == MDB_NOTFOUND) r = s->next[--s->live];
      else if (rc != MDB_SUCCESS) return rc;
      else if (r->last == 0) break;
    }
    sink(s->next, s->live, sizeof r, &r, before);
  }
  return MDB_SUCCESS;
}

/* ---- the whole ------------------------------------------------------------------------------------------ */

static void next_part(scan *s) {
  if (++s->part < s->parts_end) start_part(s);
  else s->ended = 1;
}

/* On from this entry to the next one with other values before the fields that lead, or to the end if there is nothing before them. */
static int leave_behind(scan *s, const sort_key *key, const MDB_val *last, int *far) {
  run *r = &s->runs[s->part->at];
  bytes start = last->mv_data, p = start;
  *far = 0;
  if (key->before == 0) {
    r->at = r->end;
    end_way(r);
    return MDB_SUCCESS;
  }
  for (int i = 0; i < key->before && p; i++) p = behind(p, start + last->mv_size, key->turned[i]);
  if (!p || (size_t)(p - start) >= s->asked.whole) return MDB_SUCCESS;
  int rc = go_to(s, r, last, p - start, NULL, far);
  if (*far) s->steps += JUMPED;
  return rc;
}

/* If there is only little to leave behind each time, it is tried after so many. */
enum { SELDOM = 1024 };

/* What the next entries lead to: the keys of documents, or those of the collection with their documents. It can be nothing before the end. Those that are sure are only
   counted with [passed], and those that [by] takes are not among them. */
static int advance(scan *s, entry *into, uint32_t most, uint32_t *n, size_t *passed, taker *by) {
  const sort_key *key = by && s->part->key.fields ? &s->part->key : NULL;
  if (key && most > by->left) most = by->left;
  int index = s->part->index, rc = in_part(s, into, most, n);
  if (rc == MDB_NOTFOUND) {
    next_part(s);
    return MDB_SUCCESS;
  }
  if (rc != MDB_SUCCESS) return rc;
  if (index || s->once || passed) {
    const uint32_t all = *n;
    const MDB_val last = all > 0 ? into[all - 1].key : (MDB_val){ 0, NULL };
    enum taken taken = NEEDED;
    *n = 0;
    for (uint32_t i = 0; i < all; i++) {
      entry *e = &into[i];
      taken = NEEDED;
      const int again = s->once == ALWAYS || (s->once == IF_SEVERAL && is_several(e)), counts = passed && e->sure;
      if (!counts || again) {
        /* an index leads to the keys of records */
        const MDB_val id = index && e->data.mv_data ? id_of(e) : e->key;
        if (id.mv_size == 0) return MDB_CORRUPTED;
        const int new = again ? is_new(&s->seen, &id) : 1;
        if (new < 0) return ENOMEM;
        if (!new) continue;
        if (key) {
          taken = by->take(by, e, key, s->asked.whole);
          if (taken == NO_ROOM) return ENOMEM;
          if (taken != NEEDED) continue;
        }
        e->key = id;
      }
      if (counts) { ++*passed; continue; }
      if (*n < i) into[*n] = *e;
      ++*n;
    }
    if (key && (by->left -= all) == 0) {
      int far = 0;
      if (taken == BEHIND && (rc = leave_behind(s, key, &last, &far)) != MDB_SUCCESS) return rc;
      if (far) by->stride = AT_FIRST;
      else if (by->stride < (taken == BEHIND ? SELDOM : TOGETHER)) by->stride *= 2;
      by->left = by->stride;
    }
  }
  return MDB_SUCCESS;
}

/* The next documents, so many at most. Of the entries of an index as many are read as it takes to look up all of them at once. */
static int look_up(scan *s, uint32_t most, size_t *passed, taker *by) {
  const part *of = s->part;
  uint32_t n = 0;
  int rc;
  s->first = s->last = 0;
  do {
    rc = advance(s, s->looked_up + n, most - n, &s->last, passed, by);
    n = s->last += n;
  } while (rc == MDB_SUCCESS && of->index && n < most && s->steps < s->until && s->part == of && !(by && by->has_enough));
  s->documents += n;
  if (rc != MDB_SUCCESS || !of->index) return rc;
  s->steps += n;
  return find_all(&s->finder, s->txn, s->records, s->looked_up, n);
}

/* on behind all keys that begin with the same values as the last one, unless it has a null where that does not say enough */
static int leave_group(scan *s) {
  const run *r = &s->runs[s->part->at];
  bytes start = s->group.mv_data, end = start + s->group.mv_size, p = start;
  size_t shared = 0;
  int far;
  for (uint32_t i = 0; i < s->each || s->nulls >> i; i++) {
    uint8_t turn = s->asked.values[r->ask[0].at + i].turn;
    if (s->nulls >> i & 1 && p < end && is_null(*p, turn)) return MDB_SUCCESS;
    if (!(p = behind(p, end, turn))) return MDB_SUCCESS;
    if (i + 1 == s->each) shared = p - start;
  }
  return shared >= s->asked.whole ? MDB_SUCCESS : go_to(s, &s->runs[s->part->at], &s->group, shared, NULL, &far);
}

/* whole leaves of them, unless each has to be looked at */
static int by_the_leaf(const scan *s) {
  const run *r = &s->runs[s->part->at];
  return !s->once && s->part->end - s->part->at == 1 && !is_asked(r) && !r->groups;
}

/* so many are passed over in the time of one step */
enum { PASSED = 16 };

static int pass_over(scan *s, size_t most, size_t *n) {
  run *r = &s->runs[s->part->at];
  int rc = walk_is_over(&r->walk) ? next_range(s, r) : MDB_SUCCESS;
  *n = 0;
  if (rc == MDB_NOTFOUND) {
    next_part(s);
    return MDB_SUCCESS;
  }
  if (rc == MDB_SUCCESS && !is_asked(r)) rc = walk_skip(&r->walk, most, n); /* of the next range something can be asked */
  s->steps += 1 + *n / PASSED;
  r->passed += *n;
  return rc;
}

/* no more than so many steps at once, since others may have to wait meanwhile */
static void begin_with(scan *s, size_t steps) { s->until = s->steps + (steps < STEPS ? steps : STEPS); }

/* What is found goes to the items, [wanted] at most. If somebody only wants to know of [sure] ones how many there are, they are not among them. Nothing here
   allocates, so what the selector is made of does not move. A [test] can be NOT_ASKED. */
#define NOT_ASKED Val_int(1)

static int go_on(scan *s, value test, uint32_t wanted, size_t *sure, taker *by) {
  size_t size = 0;
  items *b = s->found;
  int rc = MDB_SUCCESS;
  b->count = 0;
  while (rc == MDB_SUCCESS && s->steps < s->until && b->count < wanted && size < BYTES && !scan_is_over(s) && !(by && by->has_enough)) {
    size_t work = 0;
    if (s->first == s->last) {
      if (sure && s->part->certain && by_the_leaf(s)) {
        size_t passed = 0;
        rc = pass_over(s, PASSED * STEPS, &passed);
        *sure += passed;
        continue;
      }
      const uint32_t enough = s->each ? 1 : so_many_for(wanted - b->count, s->asked_of, s->counted);
      if ((rc = look_up(s, enough < s->together ? enough : s->together, sure, by)) != MDB_SUCCESS) break;
    }
    const entry *next = s->looked_up;
    const size_t before = b->count + (sure ? *sure : 0);
    uint32_t i = s->first;
    for (const uint32_t n = s->last; i < n;) {
      const entry *e = &next[i++];
      if (!e->data.mv_data) continue;
      item found = { e->key, e->data, 1 };
      enum answer a = e->sure || test == Val_none ? YES : test == NOT_ASKED ? MAYBE : passes(Some_val(test), document(&found), &work);
      if (a == NO) continue;
      found.sure = a == YES;
      if (found.sure && s->each && (rc = leave_group(s)) != MDB_SUCCESS) break;
      if (sure && found.sure) { ++*sure; continue; }
      b->items[b->count++] = found;
      size += found.document.mv_size;
      if (b->count == wanted) break;
    }
    const uint32_t asked = i - s->first;
    s->first = i;
    s->asked_of += asked;
    s->counted += b->count + (sure ? *sure : 0) - before;
    s->steps += work / A_STEP;
    s->together = so_many_after(s->together, so_many_together(s->txn), work, asked, size, b->count);
  }
  return rc;
}

value burrow_scan_next(value v, value test, value most, value steps) {
  items *b = items_of(v);
  begin_with(Scan_val(v), Long_val(steps));
  check(go_on(Scan_val(v), test, Long_val(most) < b->room ? (uint32_t)Long_val(most) : b->room, NULL, NULL));
  return Val_long(b->count);
}

value burrow_scan_count(value v, value test) {
  size_t sure = 0;
  begin_with(Scan_val(v), STEPS);
  check(go_on(Scan_val(v), test, items_of(v)->room, &sure, NULL));
  return Val_long(sure);
}

int next_documents(scan *s, uint32_t wanted, const items **found) {
  *found = s->found;
  if (scan_is_over(s)) return MDB_NOTFOUND;
  begin_with(s, STEPS);
  return go_on(s, NOT_ASKED, wanted < s->found->room ? wanted : s->found->room, NULL, NULL);
}

int next_entries(scan *s, value test, uint32_t wanted, size_t steps, taker *by) {
  begin_with(s, steps);
  return go_on(s, test, wanted < s->found->room ? wanted : s->found->room, NULL, by);
}

/* ---- in pieces ----------------------------------------------------------------------------------------- */

/* About how many entries it has, or some more than enough. */
enum { ENOUGH = 1024 /* pieces */, LOOKS = 32 };
static size_t entries_of(scan *s, size_t enough) {
  const run *r = s->runs;
  size_t all = 0, n;
  uint32_t i = 0;
  walk way;
  for (int looks = 0; i < r->end && all < enough && looks < LOOKS; i++) {
    const range *in = &r->ranges[i];
    if (is_one(in)) { all++; continue; }
    if (walk_estimate(&way, s->txn, r->table, in->lo, in->hi, &n) != MDB_SUCCESS) return 0;
    all += n;
    looks++;
  }
  return i > 0 ? all / i * r->end : 0;
}

int begin_cuts(cuts *c, scan *of, size_t *pieces) {
  const part *p = of->part;
  const size_t quarter = of->runs->passed / 4, entries = quarter > 0 ? quarter : 1;
  uint32_t leaves;
  int rc;
  *c = (cuts){ .of = of, .entries = (uint32_t)entries };
  if (of->ended || of->runs_end - of->runs != 1 || p->end - p->at != 1 || of->runs->groups || of->once || of->each || of->asked.n_places)
    return MDB_INCOMPATIBLE;
  if ((rc = walk_ready(of->txn, of->records, 1, &leaves)) != MDB_SUCCESS) return rc;
  if ((rc = walk_ready(of->txn, of->runs->table, c->entries, &c->leaves)) != MDB_SUCCESS) return rc;
  *pieces = entries_of(of, ENOUGH * entries) / entries;
  if (*pieces < WORTH_IT) return MDB_INCOMPATIBLE;
  of->steps = of->documents = of->runs->passed = 0;
  return MDB_SUCCESS;
}

scan *scan_of_pieces(const scan *of, uint32_t at_once) {
  const run *r = of->runs;
  scan *s = malloc(sizeof(scan) + sizeof(items) + at_once * sizeof(item) + sizeof(run) + sizeof(part));
  if (!s) return NULL;
  memset(s, 0, offsetof(scan, ahead));
  s->txn = of->txn;
  s->records = of->records;
  s->asked = of->asked;
  s->together = AT_FIRST;
  s->ended = 1;
  s->found = (items *)(s + 1);
  *s->found = (items){ 0, at_once };
  s->runs = (run *)&s->found->items[at_once];
  s->runs_end = s->runs + 1;
  *s->runs = (run){ .table = r->table, .index = r->index, .backwards = r->backwards, .stride = 1, .ask = { r->ask[0], r->ask[1] } };
  s->part = (part *)s->runs_end;
  s->parts_end = s->part + 1;
  *s->part = (part){ of->part->index, of->part->certain, 0, 1 };
  return s;
}

void begin_slice(scan *s, const slice *next) {
  s->runs->ranges = next->ranges ? next->ranges : &next->between;
  s->runs->at = next->at;
  s->runs->end = next->end;
  s->part = s->parts_end - 1;
  s->ended = 0;
}

int next_slice(cuts *c, slice *next) {
  const run *r = c->of->runs;
  const range *ranges = r->ranges;
  for (int rc; c->range < r->end; c->range++) {
    const range *in = &ranges[c->range];
    const uint32_t first = c->range;
    while (!c->is_open && c->range < r->end && c->range - first < c->entries && is_one(&ranges[c->range])) c->range++;
    if (c->range > first) { *next = (slice){ .ranges = ranges, .at = first, .end = c->range }; return MDB_SUCCESS; }
    if (!c->is_open) {
      if ((rc = walk_start(&c->way, c->of->txn, r->table, in->lo, in->hi, r->backwards)) != MDB_SUCCESS) return rc;
      if (walk_is_over(&c->way)) continue;
      c->is_open = 1;
      c->from = r->backwards ? in->hi : in->lo;
    }
    MDB_val to;
    *next = (slice){ .end = 1 };
    if ((rc = walk_leap(&c->way, c->leaves, &to, next->lies)) != MDB_SUCCESS) return rc;
    const int is_last = !to.mv_data;
    next->between = r->backwards ? (range){ is_last ? in->lo : to, c->from, in->inside } : (range){ c->from, is_last ? in->hi : to, in->inside };
    c->from = to;
    if (is_last) { c->is_open = 0; c->range++; }
    return MDB_SUCCESS;
  }
  return MDB_NOTFOUND;
}

void forget_scan_of_pieces(scan *s, scan *of) {
  if (!s) return;
  of->steps += s->steps;
  of->documents += s->documents;
  of->runs->passed += s->runs->passed;
  free(s);
}

value burrow_scan_skip(value v, value most) {
  scan *s = Scan_val(v);
  size_t all = Long_val(most) < PASSED * STEPS ? Long_val(most) : PASSED * STEPS, passed = 0;
  begin_with(s, STEPS);
  for (; passed < all && s->first < s->last; passed++) s->first++;
  while (s->steps < s->until && passed < all && !s->ended) {
    size_t left = all - passed, n;
    if (by_the_leaf(s)) check(pass_over(s, left, &n));
    else {
      entry next[TOGETHER];
      uint32_t m = 0;
      check(advance(s, next, left < TOGETHER ? (uint32_t)left : TOGETHER, &m, NULL, NULL));
      s->steps++;
      n = m;
    }
    passed += n;
  }
  return Val_long(passed);
}

value burrow_scan_items(value v) { return raw_list(items_of(v)->items, items_of(v)->count); }

value burrow_scan_ended(value v) { return Val_bool(scan_is_over(Scan_val(v))); }
value burrow_scan_documents(value v) { return Val_long(Scan_val(v)->documents); }

/* There is a step for each document. Five others take as long as one if something is asked of entries, or ten. */
value burrow_scan_spent(value v) {
  const scan *s = Scan_val(v);
  return Val_long(s->documents + (s->steps - s->documents) / (s->asked.n_values > 0 ? 5 : 10));
}

value burrow_scan_passed(value v) {
  scan *s = Scan_val(v);
  size_t runs = (size_t)(s->runs_end - s->runs);
  value passed = caml_alloc(runs, 0);
  for (size_t i = 0; i < runs; i++) {
    const run *r = &s->runs[i];
    Store_field(passed, i, Val_long(r->passed + (r->groups ? r->groups->way.passed : 0)));
  }
  return passed;
}

/* A way lies in the heap of OCaml, for there is nothing to close. Its [lo] and [hi] are those of somebody who may have moved them since. */
#define Way_val(v) ((walk *)Op_val(v))

value burrow_scan_nowhere(value u) {
  (void)u;
  value v = caml_alloc_small(Wsize_bsize(sizeof(walk)), Abstract_tag);
  memset(Way_val(v), 0, sizeof(walk));
  return v;
}

value burrow_scan_estimate(value txn, value table, value lo, value hi, value way) {
  MDB_val from = { string_size(lo), (void *)String_val(lo) }, to = { 0, NULL };
  size_t n;
  if (Is_some(hi)) to = (MDB_val){ string_size(Some_val(hi)), (void *)String_val(Some_val(hi)) };
  check(walk_estimate(Way_val(way), (MDB_txn *)Nativeint_val(txn), Int_val(table), from, to, &n));
  return Val_long(n);
}

/* The only range of a scan that was just opened. If it does not end in the leaf where it begins, that is not where a way backwards begins. */
value burrow_scan_go_on(value v, value way) {
  run *r = Scan_val(v)->runs;
  if (r->backwards && Way_val(way)->more) return Val_unit;
  const range *in = &r->ranges[r->at++];
  r->walk = *Way_val(way);
  r->walk.lo.key = in->lo;
  r->walk.hi.key = in->hi;
  r->walk.backwards = r->backwards;
  r->inside = in->inside;
  return Val_unit;
}

/* What so many steps come to: how many entries lie there, how many of them have to be read, where a jump is as much as a few of them, and how many fit, which was found out
   from so many. Those that are jumped over fit all or not at all, for it goes to the next of which the answer is another one: that is one answer for all of them. */
typedef struct { size_t gone, read, fit, asked; } trial;

static trial tried(scan *s, run *r, size_t most, size_t left) {
  trial t = { 0 };
  r->stride = 1;
  for (const size_t until = s->steps + most; !walk_is_over(&r->walk) && t.gone < left && s->steps < until;) {
    entry next[TOGETHER];
    border to;
    uint32_t n;
    int far = 0, fit = 0;
    check(walk_next(&r->walk, next, r->stride, &n));
    if (n == 0) break;
    for (uint32_t i = 0; i < n; i++) t.fit += fit = fits_in(s, r, &next[i], &to) != NO;
    t.gone += n;
    t.read += n;
    t.asked += n;
    s->steps += n;
    if (!to.unknown) {
      const walk here = r->walk;
      check(go_to(s, r, &next[n - 1].key, to.shared, to.bound, &far));
      const size_t jumped = !walk_is_over(&r->walk) ? walk_between(&here, &r->walk) : !walk_is_over(&here) && t.gone < left ? left - t.gone : 0;
      t.gone += jumped;
      t.fit += fit ? jumped : 0;
      t.read += fit || jumped < JUMPED ? jumped : JUMPED;
      if (far) s->steps += JUMPED;
    }
    r->stride = next_stride(r, far);
  }
  return t;
}

static value found_out(size_t all, double read, double fit) {
  value v = caml_alloc_small(3, 0);
  Field(v, 0) = Val_long((long)(read + 0.5));
  Field(v, 1) = Val_long((long)(fit + 0.5));
  Field(v, 2) = Val_long(all);
  return v;
}

/* Some steps through the only range of the scan, at a few places all over it: a Scan.trial. */
value burrow_scan_try(value v, value most) {
  enum { PLACES = 4 };
  scan *s = Scan_val(v);
  run *r = s->runs;
  const range *in = &r->ranges[0];
  r->inside = in->inside;
  walk ways[PLACES];
  size_t all, asked = 0;
  double passed = 0;
  check(walk_spread(s->txn, r->table, in->lo, in->hi, r->backwards, ways, PLACES, &all));
  if (all == 0) return found_out(0, 0, 0);
  /* at a place, and in all that was passed there */
  double read = 0, fit = 0, read_there = 0, fit_there = 0;
  for (size_t i = 0, n = 0; i < PLACES; i++) {
    r->walk = ways[i];
    const trial t = tried(s, r, Long_val(most) / PLACES, all - all / PLACES * i);
    if (i == 0 && (walk_is_over(&r->walk) || t.gone >= all)) return found_out(t.gone, t.read, t.fit);
    if (t.gone == 0) continue;
    /* how it is at each place counts as much as at the others, however far it goes there */
    n++;
    read += ((double)t.read / t.gone - read) / n;
    fit += ((double)t.fit / t.gone - fit) / n;
    asked += t.asked;
    const double here = t.gone < all / PLACES ? t.gone : (double)all / PLACES;
    passed += here;
    read_there += here * t.read / t.gone;
    fit_there += here * t.fit / t.gone;
  }
  /* Between them it is thought to be the same, but if a few were asked nobody knows that no other one fits, or that all do. Those that fit have to be read. */
  const double others = all - passed, may_fit = (fit * asked + 1) / (asked + 2), have_to = read - fit + may_fit;
  return found_out(all, read_there + others * (have_to < 1 ? have_to : 1), fit_there + others * may_fit);
}

value burrow_scan_close(value v) {
  scan *s = Scan_val(v);
  let_go(&s->asked);
  forget_keys(&s->seen);
  leave_room(s, s->size);
  return Val_unit;
}

/* A Plan.value list, how many bytes of a key are whole, a key, and the id that it ends with */
value burrow_scan_admits(value values, value whole, value key, value id) {
  counted n = { 0 };
  questions q;
  count_values(&n, values);
  void *at = malloc(size_of(&n) + 1);
  if (!at) caml_raise_out_of_memory();
  begin_copy(&q, &n, at);
  const uint32_t end = copy_values(&q, values);
  q.whole = Long_val(whole);
  border to;
  enum answer fit = fits(&q, 0, end, (MDB_val){ string_size(key), (void *)String_val(key) }, string_size(id), 0, &to);
  let_go(&q);
  free(at);
  return Val_bool(fit != NO);
}

/* where the value ends that begins there in a key, or -1 if that has lost it */
value burrow_scan_behind(value key, value at, value turned) {
  bytes start = (bytes)String_val(key), p = behind(start + Long_val(at), start + string_size(key), Bool_val(turned) ? 255 : 0);
  return Val_long(p ? p - start : -1);
}

/* ---- opening ------------------------------------------------------------------------------------------- */

/* a Scan.key option; nobody sorts by more fields */
static void copy_key(sort_key *key, value v) {
  int fields = 0, last = -1;
  key->fields = key->values = key->known = 0;
  key->from = 0;
  if (v == Val_none) return;
  key->is_whole = Bool_val(Field(Some_val(v), 2));
  for_each(turned, Field(Some_val(v), 0)) if (key->values < MOST_VALUES) key->turned[key->values++] = Bool_val(turned) ? 255 : 0;
  for_each(field, Field(Some_val(v), 1)) {
    const long at = Long_val(Field(field, 0));
    if (fields == MOST_VALUES || at >= key->values) return;
    if (at > last) last = (int)at;
    key->field[fields].at = (int8_t)at;
    key->field[fields++].turn = Bool_val(Field(field, 1));
  }
  const long leads = Long_val(Field(Some_val(v), 3)), before = Long_val(Field(Some_val(v), 4));
  const int is_led = leads <= fields && before <= key->values;
  key->fields = (uint8_t)fields;
  key->values = (uint8_t)(last + 1);
  key->leads = is_led ? (uint8_t)leads : 0;
  key->before = is_led ? (uint8_t)before : 0;
}

/* for a run in which all keys begin with these bytes */
static void pass_known(sort_key *key, bytes same, size_t size) {
  int first = key->values;
  for (uint32_t i = 0; i < key->fields; i++) if (key->field[i].at >= 0 && key->field[i].at < first) first = key->field[i].at;
  for (bytes p = same; key->known < first && (p = behind(p, same + size, key->turned[key->known])); key->known++) key->from = (uint32_t)(p - same);
}

/* Its entries come from groups with these first values. */
static void have_groups(run *r, groups *g, value turned) {
  memset(g, 0, offsetof(groups, end));
  for_each(down, turned) if (g->n < MOST_VALUES) g->turned[g->n++] = Bool_val(down) ? 255 : 0;
  g->way = *r;
  r->groups = g;
  r->backwards = !r->backwards;
  r->at = r->end = 0;
}

/* Scan.how, and Scan.part list */
value burrow_scan_open(value txn, value records, value how, value capacity, value parts) {
  size_t n_parts = 0, n_runs = 0, n_groups = 0, merging = 0;
  counted asked = { 0 };
  const uint32_t each = (uint32_t)Long_val(Field(how, 1));
  const uint64_t nulls = Long_val(Field(how, 2));
  uint32_t compared = each;
  while (compared < 64 && nulls >> compared) compared++;
  for_each(p, parts) {
    size_t runs = 0, turning = 0;
    n_parts++;
    for_each(r, Field(p, 1)) {
      runs++;
      for_each(in, Field(r, 3)) count_range(&asked, Field(in, 0));
      size_t before = asked.values;
      count_values(&asked, Field(r, 4));
      if (asked.values - before < compared) caml_invalid_argument("Scan.open_: each");
      count_values(&asked, Field(r, 5));
      turning += Field(r, 6) != Val_emptylist;
    }
    if (turning > 0 && (turning < runs || compared > 0)) caml_invalid_argument("Scan.open_: turns");
    n_groups += turning;
    n_runs += runs;
    if (runs > 1 && runs > merging) merging = runs;
  }
  uint32_t most = (uint32_t)Long_val(capacity), room = merging == 0 ? 0 : merging > 512 ? 8 : (uint32_t)(4096 / merging);
  if (room > 64) room = 64;
  size_t size = sizeof(scan) + sizeof(items) + most * sizeof(item) + n_runs * (sizeof(run) + room * sizeof(entry)) + n_parts * sizeof(part)
    + n_runs * sizeof(run *) + n_groups * sizeof(groups) + size_of(&asked);
  scan *s = take_room(size);
  if (!s) caml_raise_out_of_memory();
  memset(s, 0, offsetof(scan, ahead));
  s->size = size;
  s->txn = (MDB_txn *)Nativeint_val(txn);
  s->records = Int_val(records);
  s->once = Int_val(Field(how, 0));
  s->each = each;
  s->nulls = nulls;
  s->together = AT_FIRST;
  s->asked.whole = Long_val(Field(how, 3));
  s->room = room;
  s->found = (items *)(s + 1);
  s->found->room = most;
  s->found->count = 0;
  s->runs = (run *)&s->found->items[most];
  s->runs_end = s->runs + n_runs;
  entry *entries = (entry *)(s->runs + n_runs);
  s->part = s->parts_end = (part *)(entries + n_runs * room);
  s->next = (run **)(s->part + n_parts);
  groups *of_run = (groups *)(s->next + n_runs);
  begin_copy(&s->asked, &asked, of_run + n_groups);
  uint32_t n = 0;
  for_each(p, parts) {
    part *to = s->parts_end++;
    to->index = 0;
    to->certain = Bool_val(Field(p, 2));
    to->at = n;
    copy_key(&to->key, Field(p, 3));
    for_each(r, Field(p, 1)) {
      run *of = &s->runs[n++];
      memset(of, 0, sizeof(run));
      of->table = Int_val(Field(r, 0));
      of->index = Bool_val(Field(r, 1));
      of->backwards = Bool_val(Field(p, 0));
      of->entries = entries;
      of->ranges = s->asked.ranges;
      of->prefix = (uint32_t)Long_val(Field(r, 2));
      of->stride = 1;
      entries += room;
      to->index |= of->index;
      of->at = s->asked.n_ranges;
      for_each(in, Field(r, 3)) copy_range(&s->asked, Field(in, 0))->inside = Bool_val(Field(in, 1));
      of->end = s->asked.n_ranges;
      for (int k = 0; k < 2; k++) {
        of->ask[k].at = s->asked.n_values;
        of->ask[k].end = copy_values(&s->asked, Field(r, 4 + k));
      }
      if (Field(r, 6) != Val_emptylist) have_groups(of, of_run++, Field(r, 6));
    }
    to->end = n;
    const run *only = n - to->at == 1 ? &s->runs[to->at] : NULL;
    if (to->key.fields && only && only->at < only->end) {
      const MDB_val lo = s->asked.ranges[only->at].lo;
      if (lo.mv_size >= only->prefix) pass_known(&to->key, lo.mv_data, only->prefix);
    }
  }
  if (n_parts == 0) s->ended = 1;
  else start_part(s);
  return caml_copy_nativeint((intnat)s);
}
