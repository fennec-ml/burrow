/* How far squares are from the point where a search of what is near begins, a Geo.centre: the least and the greatest distance of
   anything in them. */

#ifndef BURROW_APART_H
#define BURROW_APART_H

#include "place.h"

enum metric { ROUND, DEGREES, FLAT }; /* on the earth, with squares on faces or on a plane of degrees; on a plane */

typedef struct {
  enum metric metric;
  double unit, blur; /* what an arc of 1 is; how far a place is from the middle of its smallest cell, at most */
  double x, y;
  point p;
  point seen[6]; /* from each face */
} centre;

/* the point, and for all that is on the earth the one on its other side */
void centre_of(centre *c, centre *opposite, value of, const frame *f);

/* Geo.measure for a point: infinity for one that is not on the earth */
double distance_to(const centre *c, double x, double y);

/* from the middle of a square */
double distance_to_middle(const centre *c, square s);

/* Nothing in the square is nearer. */
double nearest_in(const centre *c, square s);

/* The point is in the square, or on a plane that ends before it, and nothing outside of the square is nearer. */
double nearest_outside(const centre *c, square s);

/* Nothing in the square is farther. */
double farthest_in(const centre *c, const centre *opposite, square s);

/* the smallest cell that the point is in */
uint64_t own_cell(const centre *c, const frame *f);

#endif
