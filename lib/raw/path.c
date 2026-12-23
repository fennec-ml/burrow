#include "path.h"

int value_at(value path, raw *v) { return follow(&path, v) && !path; }

int values_at(value path, raw v, int (*visit)(void *, raw), void *context) {
  if (!follow(&path, &v)) return 0;
  if (v.type != ARRAY) return visit(context, v);
  const raw nothing = { v.at, 0, path ? ABSENT : EMPTY };
  rest r = inside(v);
  field f;
  int found, any = 0;
  if (path && number_in(path) >= 0) {
    for (intnat left = number_in(path); (found = next(&r, &f)) == FOUND && left > 0; left--);
    if (found == FOUND) return values_at(rest_of(path), f.value, visit, context);
    return found == END && visit(context, nothing);
  }
  for (; (found = next(&r, &f)) == FOUND; any = 1) {
    if (path && f.value.type == ARRAY) f.value = nothing; /* only documents are looked into */
    if (!(path ? values_at(path, f.value, visit, context) : visit(context, f.value))) return 0;
  }
  return found == END && (any || visit(context, nothing));
}
