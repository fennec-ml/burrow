/* Cell.t in the key of an index: a number of eight bytes, of which the first says whether it is a point and on which face it is.
   Then come the bits of x and y by turns, so that all that is in a cell is a range of numbers. */

#ifndef BURROW_CELL_H
#define BURROW_CELL_H

#include "raw.h"

/* What is divided, a Cell.frame: from where on, both ways, and how wide a face of it is. */
typedef struct { int on_plane; double from, width; } frame;
static inline frame frame_of(value v) { return (frame){ Bool_val(Field(v, 0)), Double_val(Field(v, 1)), Double_val(Field(v, 2)) }; }

/* A square on a face of the cube around the earth, or on the plane: its middle, and half of its width. A point has none. */
typedef struct { int face; double u, v, half; } square;

enum { CELL = 8, DEEPEST = 28, PLANE = 6, POINTS = 0x20, AREAS = 0x28 };

static inline uint64_t load_cell(bytes p) { uint64_t n; memcpy(&n, p, CELL); return big64(n); }
static inline int is_area(uint64_t cell) { return cell >> 56 >= AREAS; }

/* every other bit, from the last one on */
static inline uint32_t gathered(uint64_t n) {
  n &= 0x5555555555555555ull;
  n = (n | n >> 1) & 0x3333333333333333ull;
  n = (n | n >> 2) & 0x0f0f0f0f0f0f0f0full;
  n = (n | n >> 4) & 0x00ff00ff00ff00ffull;
  n = (n | n >> 8) & 0x0000ffff0000ffffull;
  return (uint32_t)(n | n >> 16);
}

/* and back: a zero before each bit */
static inline uint64_t spread(uint64_t n) {
  n = (n | n << 16) & 0x0000ffff0000ffffull;
  n = (n | n << 8) & 0x00ff00ff00ff00ffull;
  n = (n | n << 4) & 0x0f0f0f0f0f0f0f0full;
  n = (n | n << 2) & 0x3333333333333333ull;
  return (n | n << 1) & 0x5555555555555555ull;
}

/* the smallest cell at a point of a face */
static inline uint64_t cell_at(const frame *f, int face, double u, double v) {
  double x = (u - f->from) / f->width * (1 << DEEPEST), y = (v - f->from) / f->width * (1 << DEEPEST), last = (1 << DEEPEST) - 1;
  x = x > 0 ? x < last ? x : last : 0, y = y > 0 ? y < last ? y : last : 0;
  return (uint64_t)(POINTS + face) << 56 | spread((uint64_t)x) << 1 | spread((uint64_t)y);
}

/* how many of the smallest cells are in one of a level, as a number of bits */
static inline int below(int level) { return 2 * (DEEPEST - level); }

/* where a cell is that begins with this one */
static inline square square_of(const frame *f, uint64_t first, int level) {
  uint64_t bits = first & ((1ull << 56) - 1);
  double one = f->width / (1 << DEEPEST), half = 0.5 * (1 << (DEEPEST - level));
  return (square){ f->on_plane ? PLANE : (int)(first >> 56 & 7), f->from + (gathered(bits >> 1) + half) * one, f->from + (gathered(bits) + half) * one, half * one };
}

/* The cell of something that is no point has a one behind the bits of its level, and says in the last bit whether all of the cell is
   inside of that. */
static inline square square_of_key(const frame *f, uint64_t cell) {
  if (!is_area(cell)) return square_of(f, cell, DEEPEST);
  uint64_t bits = cell & ~1ull;
  int level = bits ? DEEPEST - (__builtin_ctzll(bits) + 1) / 2 : DEEPEST;
  return square_of(f, bits & (bits - 1), level);
}

#endif
