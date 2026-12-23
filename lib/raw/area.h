/* Area.t, which is read as it lies: whether a place is in it.

   This says YES or NO only where it is well away from a border. There the last bits count, and they come out in OCaml as they do
   there. */

#ifndef BURROW_AREA_H
#define BURROW_AREA_H

#include "cell.h"
#include "filter.h"

enum { Box, Disc, Flat, Cap, Round };

/* Whether all of a square is in the area, or nothing of it. */
enum answer area_has(value area, square s);

/* A point by its longitude and latitude, or x and y on a plane. */
enum answer area_at(value area, double x, double y);

/* about how many edges a point is held against */
size_t edges_around(value area);

/* The same for a value in a document, at the place where a selector asks for it. [asked] is a Geo.t. */
enum answer place_in(value asked, raw v);

#endif
