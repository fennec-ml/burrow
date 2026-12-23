/* Places as documents have them, and points of the earth as Globe and Cube do. */

#ifndef BURROW_PLACE_H
#define BURROW_PLACE_H

#include "cell.h"
#include "filter.h"
#include "sine.h"

/* Whether the value is one point, by its longitude and latitude or its x and y; NO if it is no place. Whatever else there is,
   lines and polygons and several places, is for Geojson to read. */
enum answer point_of(raw v, double *x, double *y);

/* The first two numbers of an array or of the fields of a document, as Geojson.pair: MAYBE if there are arrays or documents in it, for
   these can be places as well. */
enum answer pair_of(raw v, double *x, double *y);

/* The type and the coordinates of GeoJSON, or nothing for what is not there. False for what says how it is to be read, a crs. */
int geojson_of(raw v, raw *type, raw *coordinates);
static inline int is_text(raw v, const char *s) { size_t n = strlen(s); return v.type == STRING && text_size(v) == n && memcmp(text(v), s, n) == 0; }

/* The cell of one point, if it is sure to be the same that Placed finds: false for all else, for what an index refuses, and where
   rounding could decide. */
int cell_of(const frame *f, raw v, uint64_t *cell);

/* from the middle of the earth, whose radius is 1 */
typedef struct { double x, y, z; } point;

static inline int is_on_earth(double lng, double lat) { return fabs(lng) <= 180 && fabs(lat) <= 90; }

static inline point on_earth(double lng, double lat) {
  double degree = M_PI / 180;
  turn up = turned(lat * degree), around = turned(lng * degree);
  return (point){ up.cos * around.cos, up.cos * around.sin, up.sin };
}

/* the square of what is between them */
static inline double chord(point a, point b) {
  double x = a.x - b.x, y = a.y - b.y, z = a.z - b.z;
  return x * x + y * y + z * z;
}

/* Cube.toward and Cube.from: to the right, up, and toward someone who looks at the face from outside */
static inline point toward_face(int face, point p) {
  switch (face) {
    case 0: return (point){ p.y, p.z, p.x };
    case 1: return (point){ -p.y, p.z, -p.x };
    case 2: return (point){ -p.x, p.z, p.y };
    case 3: return (point){ p.x, p.z, -p.y };
    case 4: return p;
    default: return (point){ -p.x, p.y, -p.z };
  }
}

static inline point from_face(int face, double right, double up, double toward) {
  switch (face) {
    case 0: return (point){ toward, right, up };
    case 1: return (point){ -toward, -right, up };
    case 2: return (point){ -right, toward, up };
    case 3: return (point){ right, -toward, up };
    case 4: return (point){ right, up, toward };
    default: return (point){ -right, up, -toward };
  }
}

static inline int face_of(point p) {
  double x = fabs(p.x), y = fabs(p.y), z = fabs(p.z);
  if (x >= y && x >= z) return p.x > 0 ? 0 : 1;
  if (y >= z) return p.y > 0 ? 2 : 3;
  return p.z > 0 ? 4 : 5;
}

static inline square on_face(point p) {
  int face = face_of(p);
  point q = toward_face(face, p);
  return (square){ face, q.x / q.z, q.y / q.z, 0 };
}

#endif
