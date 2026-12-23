/* One who walks from the point along its meridian to the north pole crosses an odd number of edges if the point is inside, for the
   pole is not. Between two corners the longitudes only grow, or only get less: so nearly every edge is known by two comparisons to
   stay on one side of the way. */

#include "polygon.h"

#include "place.h"

typedef enum answer answer;

/* An edge that stays on one side, and so many degrees of longitude away, does not come close to a point that is not close to a pole. */
#define BESIDE 1e-3
#define NOT_POLAR 89.9

/* That far from an edge neither rounding matters nor how large the square is that MongoDB takes a point for; and of an edge that is so
   short that little is left of its direction, more is asked. */
#define CLEAR 1e-8
#define ROUNDED 4e-15

typedef struct { double lng, lat, east; } corner; /* so many degrees to the east of the way, from -180 on */
typedef struct { double lng; point from; int is_odd; } way;

static double degrees_east(double lng, double of) { double d = lng - of; return d >= 180 ? d - 360 : d < -180 ? d + 360 : d; }

/* whether the walker crosses the edge between two corners; false if that is too close to say */
static int cross(way *w, const corner *a, const corner *b) {
  double apart = fabs(a->east - b->east);
  int is_crossed = (a->east >= 0) != (b->east >= 0) && apart < 180;
  if (!is_crossed && fmin(fabs(a->east), fabs(b->east)) > BESIDE) return 1;
  point p = on_earth(a->lng, a->lat), q = on_earth(b->lng, b->lat);
  /* what they have in common is taken away before anything is multiplied, as in Globe.across */
  double x = p.x + q.x, y = p.y + q.y, z = p.z + q.z, x2 = q.x - p.x, y2 = q.y - p.y, z2 = q.z - p.z;
  point left = { y * z2 - z * y2, z * x2 - x * z2, x * y2 - y * x2 };
  double side = left.x * w->from.x + left.y * w->from.y + left.z * w->from.z, length = sqrt(chord(left, (point){ 0, 0, 0 }));
  if (apart > 179 || fabs(side) <= CLEAR * length + ROUNDED) return 0;
  /* it is north of the point if that is to the right of who goes east */
  if (is_crossed) w->is_odd ^= (side < 0) == (b->east > a->east);
  return 1;
}

/* All that lies less than a quarter of the way around the earth from a corner is less than half of it, and has no pole inside. */
static int go_along(way *w, raw ring) {
  rest r = inside(ring);
  field f;
  corner first = { 0, 0, 0 }, last = first, c;
  int found, n = 0;
  for (; (found = next(&r, &f)) == FOUND; last = c, n++) {
    if (f.value.type != ARRAY || pair_of(f.value, &c.lng, &c.lat) != YES || !is_on_earth(c.lng, c.lat)) return 0;
    c.east = degrees_east(c.lng, w->lng);
    if (n == 0) first = c;
    if (fabs(degrees_east(c.lng, first.lng)) > 89 || fabs(c.lat) > 89.999) return 0;
    if (n > 0 && !cross(w, &last, &c)) return 0;
  }
  return found == END;
}

static answer is_in(way w, raw rings) {
  rest r = inside(rings);
  field f;
  int found;
  if (rings.type != ARRAY) return MAYBE;
  while ((found = next(&r, &f)) == FOUND)
    if (f.value.type != ARRAY || !go_along(&w, f.value)) return MAYBE;
  return found == BROKEN ? MAYBE : w.is_odd ? YES : NO;
}

static answer is_in_any(way w, raw polygons) {
  rest r = inside(polygons);
  field f;
  int found;
  answer any = NO;
  if (polygons.type != ARRAY) return MAYBE;
  while ((found = next(&r, &f)) == FOUND) {
    answer a = is_in(w, f.value);
    if (a == YES) return YES;
    if (a == MAYBE) any = MAYBE;
  }
  return found == BROKEN ? MAYBE : any;
}

answer polygon_has(raw v, double lng, double lat) {
  raw type, coordinates;
  if (fabs(lat) > NOT_POLAR || !geojson_of(v, &type, &coordinates)) return MAYBE;
  way w = { lng, on_earth(lng, lat), 0 };
  return is_text(type, "Polygon") ? is_in(w, coordinates) : is_text(type, "MultiPolygon") ? is_in_any(w, coordinates) : MAYBE;
}
