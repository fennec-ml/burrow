#include "apart.h"

#include "area.h"

#define DEGREE (M_PI / 180)
#define EARTH 6378100.0 /* Globe.earth */

/* ---- arcs ---- */

/* to the last digit as Globe.angle, for by this number documents have their order, and there it is what they show */
static double arc(point a, point b) {
  point n = { a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x };
  return atan2(sqrt(n.x * n.x + n.y * n.y + n.z * n.z), a.x * b.x + a.y * b.y + a.z * b.z);
}

static double arc_over(double chord) {
  return chord <= 2 ? 2 * asin(0.5 * sqrt(chord)) : M_PI - 2 * asin(0.5 * sqrt(fmax(0, 4 - chord)));
}

/* what may have been rounded away of one */
static double lost(double arc) { return arc < 3 ? 1e-12 : 1e-7; }

/* ---- a square of a face, whose sides are parts of great circles ------------------------------------- */

static int is_over(point p, square s) {
  return p.z > 0 && fabs(p.x - s.u * p.z) <= s.half * p.z && fabs(p.y - s.v * p.z) <= s.half * p.z;
}

/* The next point of its border is a corner, or on a side at the foot of a plumb line. */
static double to_border(point p, square s) {
  double at[2] = { p.x, p.y }, low[2] = { s.u - s.half, s.v - s.half }, high[2] = { s.u + s.half, s.v + s.half }, least = 4;
  for (int i = 0; i < 4; i++) {
    double u = i & 1 ? high[0] : low[0], v = i & 2 ? high[1] : low[1], z = 1 / sqrt(1 + u * u + v * v);
    least = fmin(least, chord(p, (point){ u * z, v * z, z }));
  }
  for (int i = 0; i < 4; i++) {
    int across = i >> 1, along = !across;
    double side = i & 1 ? high[across] : low[across], n = 1 + side * side, off = (at[across] - side * p.z) / n, z = p.z + side * off;
    if (z > 0 && at[along] >= low[along] * z && at[along] <= high[along] * z) {
      double sine = fmin(1, off * off * n); /* the square of it */
      least = fmin(least, 2 * sine / (1 + sqrt(1 - sine)));
    }
  }
  return arc_over(least);
}

/* ---- a square of degrees ------------------------------------------------------------------------------- */

/* The way to a parallel is along the own meridian, and to another meridian to where that is nearest, or as near to there as the
   square goes. A meridian on the other side of the earth may be nearest to a point over the pole, and the end of the square that is
   nearer to it is the one that is less than half a turn away. */
static double to_sides(const centre *c, square s, int outside) {
  double west = fmax(s.u - s.half, -180), east = fmin(s.u + s.half, 180), south = fmax(s.v - s.half, -90), north = fmin(s.v + s.half, 90);
  if (west > east || south > north) return INFINITY;
  double least = INFINITY, flat = sqrt(c->p.x * c->p.x + c->p.y * c->p.y);
  if (c->x >= west && c->x <= east) {
    if (!outside && c->y >= south && c->y <= north) return 0;
    least = DEGREE * fmin(fabs(c->y - south), fabs(c->y - north));
  }
  for (int i = 0; i < 2; i++) {
    double lng = i ? east : west, lat = atan2(c->p.z, flat * turned(DEGREE * (lng - c->x)).cos) / DEGREE, off = lat - (south + north) / 2;
    if (fabs(off) > 180) lat -= copysign(360, off);
    least = fmin(least, arc(c->p, on_earth(lng, fmax(south, fmin(north, lat)))));
  }
  return least;
}

/* ---- all of them ------------------------------------------------------------------------------------------ */

static double least_arc(const centre *c, square s, int outside) {
  if (c->metric == DEGREES) return outside && (fabs(s.u - c->x) > s.half || fabs(s.v - c->y) > s.half) ? 0 : to_sides(c, s, outside);
  point p = c->seen[s.face];
  return !outside && is_over(p, s) ? 0 : to_border(p, s);
}

static double shorter(const centre *c, double arc) { return c->unit * fmax(0, arc - lost(arc)); }

double nearest_in(const centre *c, square s) {
  if (c->metric != FLAT) return shorter(c, least_arc(c, s, 0));
  double x = fmax(0, fabs(s.u - c->x) - s.half - c->blur), y = fmax(0, fabs(s.v - c->y) - s.half - c->blur);
  return sqrt(x * x + y * y);
}

double nearest_outside(const centre *c, square s) {
  if (c->metric != FLAT) return shorter(c, least_arc(c, s, 1));
  return fmax(0, s.half - c->blur - fmax(fabs(s.u - c->x), fabs(s.v - c->y)));
}

double farthest_in(const centre *c, const centre *opposite, square s) {
  if (c->metric != FLAT) return c->unit * M_PI - shorter(c, least_arc(opposite, s, 0));
  double x = fabs(s.u - c->x) + s.half + c->blur, y = fabs(s.v - c->y) + s.half + c->blur;
  return sqrt(x * x + y * y);
}

/* Geo.on_earth */
static double apart(const centre *c, point a, point b) {
  double far = EARTH * arc(a, b);
  return c->unit == 1 ? far / EARTH : far;
}

double distance_to(const centre *c, double x, double y) {
  if (c->metric == FLAT) return sqrt((x - c->x) * (x - c->x) + (y - c->y) * (y - c->y));
  return is_on_earth(x, y) ? apart(c, c->p, on_earth(x, y)) : INFINITY;
}

double distance_to_middle(const centre *c, square s) {
  if (c->metric == FLAT) return distance_to(c, s.u, s.v);
  if (c->metric == DEGREES) return apart(c, c->p, on_earth(s.u, s.v));
  double z = 1 / sqrt(1 + s.u * s.u + s.v * s.v);
  return apart(c, c->seen[s.face], (point){ s.u * z, s.v * z, z });
}

/* ---- where it begins ------------------------------------------------------------------------------------------ */

static centre on_globe(enum metric metric, double unit, double blur, point p) {
  centre c = { .metric = metric, .unit = unit, .blur = blur, .x = atan2(p.y, p.x) / DEGREE, .y = atan2(p.z, sqrt(p.x * p.x + p.y * p.y)) / DEGREE, .p = p };
  for (int face = 0; face < 6; face++) c.seen[face] = toward_face(face, p);
  return c;
}

void centre_of(centre *c, centre *opposite, value of, const frame *f) {
  value around = Argument(Field(of, 0));
  double unit = Double_val(Field(of, 1)), middle = M_SQRT1_2 * f->width / (1 << DEEPEST), rounded = 1e-12 * f->width;
  if (Tag_val(Field(of, 0)) == Disc) {
    *c = (centre){ .metric = FLAT, .unit = 1, .blur = middle + rounded, .x = Double_flat_field(around, 0), .y = Double_flat_field(around, 1) };
    return;
  }
  point p = { Double_flat_field(around, 0), Double_flat_field(around, 1), Double_flat_field(around, 2) };
  double blur = unit * (middle + rounded) * (f->on_plane ? DEGREE : 1);
  *c = on_globe(f->on_plane ? DEGREES : ROUND, unit, blur, p);
  *opposite = on_globe(c->metric, unit, blur, (point){ -p.x, -p.y, -p.z });
}

uint64_t own_cell(const centre *c, const frame *f) {
  if (c->metric != ROUND) return cell_at(f, PLANE, c->x, c->y);
  square s = on_face(c->p);
  return cell_at(f, s.face, s.u, s.v);
}
