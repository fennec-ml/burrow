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

/* [1, 2], but not the array that has places behind these or instead */
static answer pair_of(raw v, double *x, double *y) {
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

static int is_named(const field *f, const char *name, size_t n) { return f->name_size == n && memcmp(f->name, name, n) == 0; }

/* {type: "Point", coordinates: [1, 2]}, or a document whose first two fields are numbers */
static answer point_in(raw v, double *x, double *y) {
  rest r = inside(v);
  field f;
  raw type = { NULL, 0, 0 }, coordinates = type;
  int found, n = 0;
  answer first = NO;
  while ((found = next(&r, &f)) == FOUND) {
    if (is_named(&f, "type", 4) && !type.at) type = f.value;
    else if (is_named(&f, "coordinates", 11) && !coordinates.at) coordinates = f.value;
    else if (is_named(&f, "crs", 3)) return MAYBE;
    if (n < 2) {
      answer a = number(f.value, n ? y : x);
      if (a == MAYBE) return MAYBE;
      first = n && first == NO ? NO : a;
      n++;
    }
  }
  if (found == BROKEN) return MAYBE;
  if (type.type != STRING) return n < 2 ? NO : first;
  if (text_size(type) != 5 || memcmp(text(type), "Point", 5) != 0 || coordinates.type != ARRAY) return MAYBE;
  answer a = pair_of(coordinates, x, y);
  return a == YES && !is_on_earth(*x, *y) ? NO : a;
}

answer point_of(raw v, double *x, double *y) { return v.type == ARRAY ? pair_of(v, x, y) : v.type == DOCUMENT ? point_in(v, x, y) : v.type == POINTER ? MAYBE : NO; }
