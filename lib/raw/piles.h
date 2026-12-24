/* Texts in the order of their bytes, however many there are. They are sorted in piles, and those are merged when they are asked for, so that no call
   takes long. If only the first so many are wanted, a pile is cut to them when it is full, and what comes after the last of them is not even added. */

#ifndef BURROW_PILES_H
#define BURROW_PILES_H

#include "buffer.h"
#include "lines.h"

typedef struct { buffer texts; line *lines, first; uint32_t count, room, at; } pile; /* first: of those that are left, from [at] on */

typedef struct {
  size_t wanted, most;  /* most: in a pile */
  size_t behind;        /* so many bytes lie behind each text and belong to it; or if it is 0 a document, which says itself how many it has */
  pile *all;            /* the last one is being filled. When they are merged the first [left] of them are a queue, and the others have nothing more */
  size_t count, room, left;
  int merging, bounded; /* bounded: nothing after [last] counts, which is in the last pile */
  line last;
  buffer other;         /* where the texts of that go next */
} piles;

enum { MOST_IN_PILE = 1 << 26 /* bytes, or one more text */, MOST_CUT = 32768 /* if more are wanted no pile is cut */ };

void begin_piles(piles *all, size_t wanted, size_t behind);
void forget_piles(piles *all);

static inline pile *last_pile(const piles *all) { return &all->all[all->count - 1]; }

/* The one that is being filled, if there is room for one more text; or NULL. */
static inline pile *open_pile(const piles *all) {
  pile *p = all->count ? last_pile(all) : NULL;
  return p && p->count < all->most && p->count < p->room && p->texts.size <= MOST_IN_PILE ? p : NULL;
}

/* Where the next text goes: to that one, which is cut if it is full, or to a new one. If it [waits] it is not cut now, but takes more than it should.
   NULL without memory. */
pile *pile_with_room(piles *all, int waits);
int is_to_be_cut(const piles *all); /* whether it would be, if it did not wait */

/* The text that is at the end of this pile's texts from there on, with these bytes as its last ones, and behind it what belongs to it. 0 if it comes
   after all that are wanted, as nearly all of many do: then nothing of it stays. -1 without memory. */
static inline int add_text(piles *all, pile *p, size_t from, const void *last, size_t last_size, const void *its, size_t its_size) {
  buffer *b = &p->texts;
  if (!all->bounded || first_eight(b->at + from, b->size - from) <= all->last.start) {
    if (!put(b, last, last_size)) return -1;
    const line l = line_of(b->at, from, b->size - from);
    if (!all->bounded || is_before(b->at, &l, b->at, &all->last)) {
      p->lines[p->count++] = l;
      return put(b, its, its_size) && b->size <= UINT32_MAX ? 1 : -1;
    }
  }
  b->size = from;
  return 0;
}

/* Leaves the first so many lines of the last pile, whose texts move together. Or only those that are wanted, with the last of them behind the others:
   the next time it is worth it when there are twice as many. 0 without memory. */
int leave_texts(piles *all, size_t count);
int cut_pile(piles *all);

/* Where so many have to be looked at until those are known that are wanted, a pile has room for four times as many. */
void widen_piles(piles *all, size_t looked_at);

/* When all are there: what belongs to the next one in the order. It stays where it is until they are forgotten. NULL at the end. */
bytes next_in_order(piles *all);
static inline int are_over(const piles *all) { return all->merging && all->left == 0; }

#endif
