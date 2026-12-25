#include "ranking.h"

#include "queue.h"

static inline int compare_ranked(const ranked *a, const ranked *b) {
  if (a->start != b->start) return a->start < b->start ? -1 : 1;
  return compare_text(a->text, a->size, b->text, b->size);
}

static int is_earlier(const void *a, const void *b) {
  const ranked *x = a, *y = b;
  const int c = compare_ranked(x, y);
  return c < 0 || (c == 0 && x->turn < y->turn);
}

static int is_later(const void *a, const void *b) { return is_earlier(b, a); }

static inline int are_first(enum ranking_kind kind) { return kind == THE_FIRST || kind == THE_LEAST; }

int is_hopeless(const ranking *r, bytes text, uint32_t size) {
  const ranked *next = &r->all[0];
  const int c = memcmp(text, next->text, size < next->size ? size : next->size);
  return are_first(r->kind) ? c > 0 : c < 0;
}

static int is_wanted(const ranking *r, const ranked *one) {
  const int c = compare_ranked(one, &r->all[0]);
  return are_first(r->kind) ? c < 0 : r->kind == THE_LAST ? c >= 0 : c > 0;
}

/* a copy in a room that is there for the next one as well */
static int put_copy(uint8_t **own, uint32_t *room, bytes from, uint32_t size, arena **to) {
  if (size > *room) {
    const uint32_t more = size < 16 ? 16 : size < UINT32_MAX / 2 ? size + size / 2 : size;
    if (!(*own = allot(to, more))) return 0;
    *room = more;
  }
  if (size > 0) memcpy(*own, from, size);
  return 1;
}

static int make_room(ranking *r, uint64_t most, arena **to) {
  if (r->count < r->room) return 1;
  uint64_t room = r->room ? 2 * (uint64_t)r->room : 4;
  if (room > most) room = most;
  if (room > UINT32_MAX) room = UINT32_MAX;
  ranked *all = room > r->room ? allot(to, room * sizeof(ranked)) : NULL;
  if (!all) return 0;
  if (r->count > 0) memcpy(all, r->all, r->count * sizeof(ranked));
  r->all = all;
  r->room = (uint32_t)room;
  return 1;
}

int add_ranked(ranking *r, const rank *of, enum ranking_kind kind, bytes text, uint32_t size, const slot *v, int passing, arena **to, int *is_in) {
  ranked one = { .start = first_eight(text, size), .turn = r->turns++, .text = (uint8_t *)text, .size = size };
  const int full = is_full(r, of);
  r->kind = kind;
  *is_in = !full || is_wanted(r, &one);
  if (!*is_in) return 1;
  if (full) { const ranked *gone = &r->all[0]; one.text = gone->text; one.room = gone->room; one.own = gone->own; one.room_of_own = gone->room_of_own; }
  else if (!make_room(r, of->most, to)) return 0;
  else one.text = NULL;
  if (!put_copy(&one.text, &one.room, text, size, to)) return 0;
  one.value = *v;
  if (v->type == ABSENT) one.value.type = NOTHING;
  if (passing && !is_here(v->type) && v->size > 0) {
    if (!put_copy(&one.own, &one.room_of_own, v->at, v->size, to)) return 0;
    one.value.at = one.own;
  }
  const order goes_first = are_first(kind) ? is_later : is_earlier;
  if (full) sink(r->all, r->count, sizeof one, &one, goes_first);
  else rise(r->all, r->count++, sizeof one, &one, goes_first);
  return 1;
}

int write_ranking(const ranking *r, int single, arena **made, slot *to) {
  elements all = { 0 };
  if (single) { *to = r->count > 0 ? r->all[0].value : (slot){ .type = NOTHING, .at = (bytes) "" }; return 1; }
  /* The queue gives them from the end on. So what it has given is behind what it still has. */
  ranked *queue = keep(made, r->all, r->count * sizeof(ranked));
  if (!queue) return 0;
  const order goes_first = are_first(r->kind) ? is_later : is_earlier;
  for (uint32_t left = r->count; left > 1; left--) {
    const ranked first = queue[0], moved = queue[left - 1];
    sink(queue, left - 1, sizeof moved, &moved, goes_first);
    queue[left - 1] = first;
  }
  /* those of which the last ones are wanted lie the other way round now, as the greatest do that begin with the greatest */
  for (uint32_t i = 0; i < r->count; i++)
    if (!add_element(&all, &queue[r->kind == THE_LAST ? r->count - 1 - i : i].value, 0, made)) return 0;
  uint8_t *at = allot(made, size_of_array(&all));
  if (!at) return 0;
  *to = write_array(&all, at);
  return 1;
}
