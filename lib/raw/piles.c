#include "piles.h"

#include "queue.h"

enum { PILE = 4096, FEW = 8 };

void begin_piles(piles *all, size_t wanted, size_t behind) {
  *all = (piles){ .wanted = wanted, .most = wanted > MOST_CUT ? PILE : wanted > 0 ? wanted : 1, .behind = behind };
}

void forget_piles(piles *all) {
  for (size_t i = 0; i < all->count; i++) {
    free(all->all[i].texts.at);
    free(all->all[i].lines);
  }
  free(all->all);
  free(all->other.at);
}

/* ---- what goes in ------------------------------------------------------------------------------------------ */

static inline int is_full(const piles *all) { return last_pile(all)->count >= all->most || last_pile(all)->texts.size > MOST_IN_PILE; }

/* With as many as are wanted, or twice as many as there were left the last time. */
static inline int is_worth_it(const piles *all) {
  return all->wanted <= MOST_CUT && last_pile(all)->count >= (all->bounded ? 2 * all->wanted : all->wanted);
}

int is_to_be_cut(const piles *all) { return all->count > 0 && is_full(all) && is_worth_it(all); }

int leave_texts(piles *all, size_t count) {
  pile *p = last_pile(all);
  buffer *b = &all->other, old = p->texts;
  b->size = 0;
  p->count = (uint32_t)count;
  for (line *l = p->lines; l < p->lines + count; l++) {
    const bytes from = old.at + l->at;
    const size_t at = b->size, behind = all->behind ? all->behind : load32(from + l->size);
    if (!put(b, from, l->size + behind)) return 0;
    *l = line_of(b->at, at, l->size);
  }
  p->texts = *b;
  all->other = old;
  return 1;
}

int cut_pile(piles *all) {
  const size_t most = 2 * all->wanted > FEW ? 2 * all->wanted : FEW;
  if (!leave_texts(all, all->wanted)) return 0;
  all->bounded = 1;
  all->last = last_pile(all)->lines[all->wanted - 1];
  if (all->most < most) all->most = most;
  return 1;
}

void widen_piles(piles *all, size_t looked_at) {
  const size_t most = looked_at < FEW ? 4 * FEW : looked_at < MOST_CUT / 2 ? 4 * looked_at : 2 * MOST_CUT;
  if (most > all->most) all->most = most;
}

static int begin_pile(piles *all) {
  if (all->count == all->room) {
    pile *more = realloc(all->all, (2 * all->room + 4) * sizeof(pile));
    if (!more) return 0;
    all->all = more;
    all->room = 2 * all->room + 4;
  }
  all->all[all->count++] = (pile){ .count = 0 };
  all->bounded = all->wanted == 0; /* by a text that has no bytes: nothing is before that */
  return 1;
}

pile *pile_with_room(piles *all, int waits) {
  int is_new = all->count == 0;
  if (!is_new && is_full(all)) {
    pile *p = last_pile(all);
    if ((is_new = !is_worth_it(all))) sort_lines(p->texts.at, p->lines, p->count);
    else if (!waits) {
      first_lines(p->texts.at, p->lines, p->count, all->wanted);
      if (!cut_pile(all)) return NULL;
    }
  }
  if (is_new && !begin_pile(all)) return NULL;
  pile *p = last_pile(all);
  if (p->count == p->room) {
    const uint32_t room = p->room ? 4 * p->room : FEW;
    line *more = realloc(p->lines, room * sizeof(line));
    if (!more) return NULL;
    p->lines = more;
    p->room = room;
  }
  return p;
}

/* ---- what comes out ---------------------------------------------------------------------------------------- */

static int before(const void *a, const void *b) {
  const pile *p = a, *q = b;
  return is_before(p->texts.at, &p->first, q->texts.at, &q->first);
}

/* false if there is no other */
static int go_on(pile *p) {
  if (p->at == p->count) return 0;
  p->first = line_of(p->texts.at, p->lines[p->at].at, p->lines[p->at].size);
  p->at++;
  return 1;
}

/* The last one is not sorted yet. */
static void begin_to_merge(piles *all) {
  if (all->count > 0) sort_lines(last_pile(all)->texts.at, last_pile(all)->lines, last_pile(all)->count);
  for (size_t i = 0; i < all->count; i++) {
    pile p = all->all[i];
    if (!go_on(&p)) continue;
    all->all[i] = all->all[all->left];
    rise(all->all, all->left++, sizeof p, &p, before);
  }
  all->merging = 1;
}

bytes next_in_order(piles *all) {
  if (!all->merging) begin_to_merge(all);
  if (all->left == 0) return NULL;
  pile p = all->all[0];
  const bytes its = p.texts.at + p.first.at + p.first.size;
  if (!go_on(&p)) {
    const pile over = p;
    p = all->all[--all->left];
    all->all[all->left] = over;
  }
  if (all->left > 0) sink(all->all, all->left, sizeof p, &p, before);
  return its;
}
