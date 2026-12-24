#include "asked.h"

#include <caml/memory.h>

#include "area.h"
#include "compare.h"
#include "key.h"

typedef enum answer answer;

/* ---- copying ------------------------------------------------------------------------------------- */

void count_range(counted *n, value r) {
  n->ranges++;
  n->text += string_size(Field(r, 0)) + 1;
  if (Is_some(Field(r, 1))) n->text += string_size(Some_val(Field(r, 1))) + 1;
}

void count_values(counted *n, value values) {
  for_each(v, values) {
    n->values++;
    for_each(r, Field(v, 1)) count_range(n, r);
    n->places += Is_some(Field(v, 2));
  }
}

size_t size_of(const counted *n) { return n->ranges * sizeof(range) + n->values * sizeof(asked) + n->places * sizeof(located) + n->text; }

void begin_copy(questions *q, const counted *n, void *at) {
  q->ranges = at;
  q->values = (asked *)(q->ranges + n->ranges);
  q->places = (located *)(q->values + n->values);
  q->text = (char *)(q->places + n->places);
  q->n_ranges = q->n_values = q->n_places = 0;
}

static MDB_val copied(questions *q, value v) {
  MDB_val s = { string_size(v), q->text };
  memcpy(q->text, String_val(v), s.mv_size);
  q->text += s.mv_size + 1; /* so that no two are at one place, and none is nowhere */
  return s;
}

range *copy_range(questions *q, value r) {
  range *in = &q->ranges[q->n_ranges++];
  in->lo = copied(q, Field(r, 0));
  in->hi = Is_some(Field(r, 1)) ? copied(q, Some_val(Field(r, 1))) : (MDB_val){ 0, NULL };
  in->inside = 0;
  in->first.lo = first_eight(in->lo.mv_data, in->lo.mv_size);
  in->first.hi = in->hi.mv_data ? first_eight(in->hi.mv_data, in->hi.mv_size) : 0;
  return in;
}

/* a Plan.place */
static const located *locate(questions *q, value place) {
  located *l = &q->places[q->n_places++];
  l->frame = frame_of(Field(place, 0));
  l->areas = Field(place, 1);
  caml_register_generational_global_root(&l->areas);
  return l;
}

uint32_t copy_values(questions *q, value values) {
  uint32_t end = q->n_values;
  for_each(v, values) {
    asked *a = &q->values[q->n_values++];
    a->turn = Bool_val(Field(v, 0)) ? 255 : 0;
    a->at = q->n_ranges;
    for_each(r, Field(v, 1)) copy_range(q, r);
    a->end = q->n_ranges;
    a->place = Is_some(Field(v, 2)) ? locate(q, Some_val(Field(v, 2))) : NULL;
    if (a->at < a->end || a->place) end = q->n_values;
  }
  return end;
}

void let_go(questions *q) {
  for (uint32_t i = 0; i < q->n_places; i++) caml_remove_generational_global_root(&q->places[i].areas);
}

/* ---- asking ------------------------------------------------------------------------------------------ */

/* The key of what is no point is about a part of it, of which it says for sure only that it is elsewhere. Apart from what asks for a value, for its many
   numbers would be fetched for each of those as well. */
static __attribute__((noinline)) answer is_there(const located *l, bytes p, bytes end) {
  if (end - p != CELL) return NO;
  uint64_t cell = load_big(p);
  square s = square_of_key(&l->frame, cell);
  answer all = is_area(cell) ? MAYBE : YES;
  for_each(area, l->areas) {
    answer a = area_has(area, s);
    if (a == NO) return NO;
    if (a == MAYBE) all = MAYBE;
  }
  return all;
}

/* the first range that does not end before the value, or that where there is none */
static inline uint32_t range_of(const questions *q, const asked *a, bytes value, size_t size, uint64_t eight) {
  uint32_t in = a->at;
  for (uint32_t n = a->end - a->at; n > 0;) {
    const range *r = &q->ranges[in + n / 2];
    if (r->hi.mv_data && is_reached(&r->hi, r->first.hi, value, size, eight)) in += n / 2 + 1, n -= n / 2 + 1;
    else n /= 2;
  }
  return in;
}

/* whether a value can be it that goes on behind these bytes */
static __attribute__((noinline)) answer can_be(const questions *q, const asked *a, bytes value, size_t size) {
  if (a->place || a->at == a->end) return MAYBE;
  const uint64_t eight = first_eight(value, size);
  const uint32_t in = range_of(q, a, value, size, eight);
  if (in == a->end) return NO;
  const range *r = &q->ranges[in];
  return is_reached(&r->lo, r->first.lo, value, size, eight) || (r->lo.mv_size > size && memcmp(r->lo.mv_data, value, size) == 0) ? MAYBE : NO;
}

answer fits(const questions *q, uint32_t first, uint32_t last, MDB_val key, size_t id, int backwards, border *to) {
  const int is_cut = key.mv_size - id >= q->whole;
  bytes start = key.mv_data, end = start + (is_cut ? q->whole : key.mv_size), p = start, next;
  answer all = YES;
  int cells = 0;
  *to = (border){ .unknown = 1 };
  for (const asked *a = &q->values[first]; a < &q->values[last]; a++, p = next) {
    /* what comes behind the last one makes no difference to what is before or behind it, for no value begins another */
    if (a + 1 == &q->values[last] && !a->place && !is_cut) next = end;
    else if (!(next = behind(p, end, a->turn))) {
      *to = (border){ .unknown = 1 };
      return is_cut ? can_be(q, a, p, end - p) : MAYBE;
    }
    if (a->place) {
      const answer b = is_there(a->place, p, next);
      cells = 1;
      /* and not where a value before it says that one can go on, which is behind all that has that value */
      *to = (border){ .unknown = 1 };
      if (b == NO) return NO;
      if (b == MAYBE) all = MAYBE;
    }
    if (a->at == a->end) continue;
    const uint64_t eight = first_eight(p, next - p);
    const uint32_t in = range_of(q, a, p, next - p, eight);
    const range *r = &q->ranges[in];
    const int is_in = in < a->end && is_reached(&r->lo, r->first.lo, p, next - p, eight);
    *to = (border){ .shared = p - start, .unknown = is_in && cells };
    if (is_in == backwards) {
      if (in < a->end) to->bound = &r->lo, to->first = r->first.lo;
    } else if (!backwards || in > a->at) {
      const range *ends = r - backwards;
      if (ends->hi.mv_data) to->bound = &ends->hi, to->first = ends->first.hi;
    }
    if (!is_in) return NO;
  }
  return all;
}
