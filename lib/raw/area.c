#include "area.h"

#include <math.h>

#include "place.h"
#include "polygon.h"

/* Area.piece */
enum { FACE, AROUND, COUNTS, NEAR, FROM, UNTIL, WIDTH, LOW, HIGH, STARTS, EDGES };

typedef enum answer answer;

/* what is lost when numbers around 1 are calculated with, and more */
#define ROUNDED 1e-11

/* Area.near: how wide the border of a circle on the earth is */
#define BORDER 2.5e-9

/* between which two numbers something is, against the bounds of an area */
static inline answer between(double nearest, double farthest, double least, double most) {
  if (nearest > most || farthest < least) return NO;
  return nearest >= least && farthest <= most ? YES : MAYBE;
}

/* ---- on the plane --------------------------------------------------------------------------------- */

static answer box_has(value box, square s) {
  double x = Double_flat_field(box, 0), y = Double_flat_field(box, 1), x2 = Double_flat_field(box, 2), y2 = Double_flat_field(box, 3);
  double half = s.half > 0 ? s.half + ROUNDED * (1 + fabs(s.u) + fabs(s.v)) : 0;
  if (s.u + half < x || s.v + half < y || s.u - half > x2 || s.v - half > y2) return NO;
  return s.u - half >= x && s.v - half >= y && s.u + half <= x2 && s.v + half <= y2 ? YES : MAYBE;
}

static answer disc_has(value disc, square s) {
  double x = Double_flat_field(disc, 0), y = Double_flat_field(disc, 1), dx = s.u - x, dy = s.v - y;
  double far = sqrt(dx * dx + dy * dy), radius = M_SQRT2 * s.half + ROUNDED * (1 + fabs(x) + fabs(y) + far);
  return between(far > radius ? far - radius : 0, far + radius, Double_flat_field(disc, 2), Double_flat_field(disc, 3));
}

/* ---- a circle on the earth ---------------------------------------------------------------------------- */

static answer cap_has(value cap, point p, double radius) {
  point centre = { Double_flat_field(cap, 0), Double_flat_field(cap, 1), Double_flat_field(cap, 2) };
  double far = sqrt(chord(p, centre));
  radius += ROUNDED;
  return between(far > radius ? far - radius : 0, fmin(far + radius + BORDER, 2), sqrt(Double_flat_field(cap, 3)), sqrt(Double_flat_field(cap, 4)));
}

static answer cap_has_square(value cap, square s) {
  if (s.face == PLANE) {
    double degree = M_PI / 180;
    if (fabs(s.u) - s.half > 180 || fabs(s.v) - s.half > 90) return NO;
    answer a = cap_has(cap, on_earth(s.u, s.v), M_SQRT2 * s.half * degree);
    return is_on_earth(fabs(s.u) + s.half, fabs(s.v) + s.half) ? a : a == NO ? NO : MAYBE;
  }
  /* a circle around the middle that has all of the square, see Cover.on_sphere */
  double z = 1 / sqrt(1 + s.u * s.u + s.v * s.v);
  return cap_has(cap, from_face(s.face, s.u * z, s.v * z, z), M_SQRT2 * s.half * (z + 0.55 * s.half));
}

/* ---- polygons: Area.in_piece, and whether an edge comes near ------------------------------------------------ */

static inline int64_t band(double u, double from, double width, int64_t bands) {
  double k = (u - from) / width;
  return k < 0 ? 0 : k >= bands ? bands - 1 : (int64_t)k;
}

static answer piece_has(value piece, const square *s) {
  value starts = Field(piece, STARTS);
  const double *edges = (const double *)Field(piece, EDGES);
  double from = Double_val(Field(piece, FROM)), until = Double_val(Field(piece, UNTIL)), width = Double_val(Field(piece, WIDTH)), u = s->u, v = s->v;
  int64_t bands = Wosize_val(starts) - 1, around = Long_val(Field(piece, AROUND));
  double extent = fabs(from) + fabs(until) + fabs(Double_val(Field(piece, LOW))) + fabs(Double_val(Field(piece, HIGH)));
  double reach = s->half + Double_val(Field(piece, NEAR)) + ROUNDED * (isfinite(extent) ? 1 + extent : 1);
  if (u + reach >= from && u - reach <= until) {
    int64_t own = u >= from && u <= until ? band(u, from, width, bands) : -1, last = band(u + reach, from, width, bands);
    for (int64_t k = band(u - reach, from, width, bands); k <= last; k++)
      for (const double *e = edges + 4 * Long_val(Field(starts, k)), *end = edges + 4 * Long_val(Field(starts, k + 1)); e < end; e += 4) {
        double right = e[2] - e[0], up = e[3] - e[1], above = right * (v - e[1]) - up * (u - e[0]);
        if (fabs(above) <= reach * (fabs(right) + fabs(up)) && u >= fmin(e[0], e[2]) - reach && u <= fmax(e[0], e[2]) + reach
            && v >= fmin(e[1], e[3]) - reach && v <= fmax(e[1], e[3]) + reach)
          return MAYBE;
        if (k != own) continue;
        around += (e[0] <= u) & (u < e[2]) & (above > 0);
        around -= (e[2] <= u) & (u < e[0]) & (above < 0);
      }
  }
  return around & Long_val(Field(piece, COUNTS)) ? YES : NO;
}

static answer pieces_have(value pieces, const square *s) {
  answer any = NO;
  for (; any != YES && pieces != Val_emptylist; pieces = Field(pieces, 1))
    if (Long_val(Field(Field(pieces, 0), FACE)) == s->face) {
      answer a = piece_has(Field(pieces, 0), s);
      if (a != NO) any = a;
    }
  return any;
}

static size_t edges_in_a_band(value piece) { return Wosize_val(Field(piece, EDGES)) / (4 * (Wosize_val(Field(piece, STARTS)) - 1)); }

/* ---- any of them -------------------------------------------------------------------------------------------- */

answer area_has(value area, square s) {
  value x = Argument(area);
  switch (Tag_val(area)) {
    case Box: return box_has(x, s);
    case Disc: return disc_has(x, s);
    case Flat: return piece_has(x, &s);
    case Cap: return cap_has_square(x, s);
    case Round: return pieces_have(x, &s);
    default: return MAYBE;
  }
}

answer area_at(value area, double x, double y) {
  int on_sphere = Tag_val(area) == Cap || Tag_val(area) == Round;
  if (!on_sphere) return area_has(area, (square){ PLANE, x, y, 0 });
  if (!is_on_earth(x, y)) return NO;
  point p = on_earth(x, y);
  return Tag_val(area) == Cap ? cap_has(Argument(area), p, 0) : area_has(area, on_face(p));
}

size_t edges_around(value area) {
  value x = Argument(area);
  size_t n = 0;
  if (Tag_val(area) == Flat) return edges_in_a_band(x);
  if (Tag_val(area) == Round) for (; x != Val_emptylist; x = Field(x, 1)) n += edges_in_a_band(Field(x, 0));
  return n;
}

/* Geo.t */
enum { AREA, HOLDS, POINT, VOUCHED };

answer place_in(value asked, raw v) {
  double x, y;
  answer is_point = point_of(v, &x, &y);
  if (is_point == YES) return area_at(Field(asked, AREA), x, y);
  if (is_point == NO || v.type != DOCUMENT || Is_none(Field(asked, POINT))) return is_point;
  value point = Some_val(Field(asked, POINT));
  answer a = polygon_has(v, Double_val(Field(point, 0)), Double_val(Field(point, 1)));
  return a == YES && !Bool_val(Field(asked, VOUCHED)) ? MAYBE : a;
}
