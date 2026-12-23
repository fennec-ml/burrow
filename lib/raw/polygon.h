/* A point of the earth against a polygon that a document has. */

#ifndef BURROW_POLYGON_H
#define BURROW_POLYGON_H

#include "filter.h"

/* Whether the point is in it, a GeoJSON Polygon or MultiPolygon. YES is only true of one that is valid, which is for Geojson to say.
   MAYBE is for all other shapes, for a point close to a border, and for a polygon that is very large or reaches a pole. */
enum answer polygon_has(raw v, double lng, double lat);

#endif
