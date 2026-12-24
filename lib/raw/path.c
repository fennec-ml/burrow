#include "path.h"

int value_at(value path, raw *v, size_t *others) { return follow_counting(&path, v, others) && !path; }

/* The type and the name of an element, which is its number, if there is room for them and for a value of this size; or else NULL. */
static uint8_t *put_name(uint8_t *to, const uint8_t *end, uint8_t type, uint32_t n, uint32_t size) {
  uint32_t digits = 1;
  for (uint32_t left = n; left >= 10; left /= 10) digits++;
  if (end - to < (ptrdiff_t)size + digits + 2) return NULL;
  *to = type;
  for (uint32_t i = digits; i > 0; i--, n /= 10) to[i] = (uint8_t)('0' + n % 10);
  to[digits + 1] = 0;
  return to + digits + 2;
}

/* Behind [to], or NULL. It calls itself for each name of the path at most. */
static uint8_t *collect(value path, raw array, uint8_t *to, const uint8_t *end) {
  uint8_t *const from = to;
  rest r = inside(array);
  field f;
  int found;
  if (end - to < 5) return NULL;
  to += 4;
  for (uint32_t n = 0; (found = next(&r, &f)) == FOUND;) {
    value left = path;
    raw v = f.value;
    if (v.type == POINTER) return NULL;
    if (v.type != DOCUMENT) continue;
    if (!follow(&left, &v)) return NULL;
    if (v.type == ABSENT) continue;
    if (!(to = put_name(to, end, v.type, n++, left ? 0 : v.size))) return NULL;
    if (!left) to = (uint8_t *)memcpy(to, v.at, v.size) + v.size;
    else if (!(to = collect(left, v, to, end))) return NULL;
  }
  if (found != END || to == end) return NULL;
  *to++ = 0;
  const uint32_t size = little32((uint32_t)(to - from));
  memcpy(from, &size, 4);
  return to;
}

uint32_t values_inside(value path, raw array, uint8_t *at) {
  const uint8_t *behind = collect(path, array, at, at + array.size);
  return behind ? (uint32_t)(behind - at) : 0;
}

int values_in_part(value path, raw v, size_t *done, int (*visit)(void *, raw), void *context) {
  if (!follow(&path, &v)) return 0;
  if (v.type != ARRAY) return visit(context, v);
  const raw nothing = { v.at, 0, path ? ABSENT : EMPTY };
  rest r = inside(v);
  field f;
  int found;
  if (path && number_in(path) >= 0) {
    for (intnat left = number_in(path); (found = next(&r, &f)) == FOUND && left > 0; left--);
    if (found == FOUND) return values_in_part(rest_of(path), f.value, done, visit, context);
    return found == END && visit(context, nothing);
  }
  const bytes start = r.at;
  r.at += *done;
  while ((found = next(&r, &f)) == FOUND) {
    if (path && f.value.type == ARRAY) f.value = nothing; /* only documents are looked into */
    if (!(path ? values_at(path, f.value, visit, context) : visit(context, f.value))) return 0;
    if ((size_t)(r.at - start) - *done >= PART) { *done = r.at - start; return 1; }
  }
  const int any = r.at > start;
  *done = 0;
  return found == END && (any || visit(context, nothing));
}

int values_at(value path, raw v, int (*visit)(void *, raw), void *context) {
  size_t done = 0;
  do if (!values_in_part(path, v, &done, visit, context)) return 0; while (done);
  return 1;
}
