#include "path.h"

int value_at(value path, raw *v, size_t *others) { return follow_counting(&path, v, others) && !path; }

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
