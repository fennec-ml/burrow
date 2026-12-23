#include "place.h"

typedef enum answer answer;

/* Geojson.pair: the first two of an array or of the fields of a document */
static answer number(raw v, double *f) {
  switch (v.type) {
    case DOUBLE: *f = load_double(v.at); return isfinite(*f) ? YES : NO;
    case INT32: *f = (int32_t)load32(v.at); return YES;
    case INT64: *f = (double)(int64_t)load64(v.at); return YES;
    case DECIMAL: return MAYBE;
    default: return NO;
  }
}

static int is_container(int type) { return type == DOCUMENT || type == ARRAY || type == POINTER; }

/* [1, 2] as nearly everybody writes it: two doubles */
static int is_plain(raw v) { return v.size == 27 && v.at[4] == DOUBLE && v.at[6] == 0 && v.at[15] == DOUBLE && v.at[17] == 0; }

answer pair_of(raw v, double *x, double *y) {
  if (is_plain(v)) {
    *x = load_double(v.at + 7), *y = load_double(v.at + 18);
    return isfinite(*x) && isfinite(*y) ? YES : NO;
  }
  rest r = inside(v);
  field f;
  int found, n = 0;
  answer all = YES;
  while ((found = next(&r, &f)) == FOUND) {
    if (is_container(f.value.type)) return MAYBE;
    answer a = n == 0 ? number(f.value, x) : n == 1 ? number(f.value, y) : YES;
    if (a == MAYBE) return MAYBE;
    if (a == NO) all = NO;
    n++;
  }
  return found == BROKEN ? MAYBE : n < 2 ? NO : all;
}

int geojson_of(raw v, raw *type, raw *coordinates) {
  rest r = inside(v);
  field f;
  int found;
  *type = *coordinates = (raw){ NULL, 0, 0 };
  while ((found = next(&r, &f)) == FOUND) {
    if (f.name_size == 4 && !type->at && memcmp(f.name, "type", 4) == 0) *type = f.value;
    else if (f.name_size == 11 && !coordinates->at && memcmp(f.name, "coordinates", 11) == 0) *coordinates = f.value;
    else if (f.name_size == 3 && memcmp(f.name, "crs", 3) == 0) return 0;
  }
  return found == END;
}

/* {type: "Point", coordinates: [1, 2]}, or a document whose first two fields are numbers */
static answer point_in(raw v, double *x, double *y) {
  raw type, coordinates;
  if (!geojson_of(v, &type, &coordinates)) return MAYBE;
  if (type.type != STRING) return pair_of(v, x, y);
  if (!is_text(type, "Point") || coordinates.type != ARRAY) return MAYBE;
  answer a = pair_of(coordinates, x, y);
  return a == YES && !is_on_earth(*x, *y) ? NO : a;
}

answer point_of(raw v, double *x, double *y) { return v.type == ARRAY ? pair_of(v, x, y) : v.type == DOCUMENT ? point_in(v, x, y) : v.type == POINTER ? MAYBE : NO; }

/* That close to the next cell another way to round could lead there. */
static int is_sure(const frame *f, double u) {
  double x = (u - f->from) / f->width * (1 << DEEPEST), part = x - floor(x);
  return part > 1e-5 && part < 1 - 1e-5;
}

int cell_of(const frame *f, raw v, uint64_t *cell) {
  double x, y;
  if (point_of(v, &x, &y) != YES) return 0;
  if (f->on_plane) {
    if (v.type != ARRAY || x < f->from || y < f->from || x > f->from + f->width || y > f->from + f->width) return 0;
    *cell = cell_at(f, PLANE, x, y);
    return 1;
  }
  if (!is_on_earth(x, y)) return 0;
  square s = on_face(on_earth(x, y));
  *cell = cell_at(f, s.face, s.u, s.v);
  return is_sure(f, s.u) && is_sure(f, s.v);
}
