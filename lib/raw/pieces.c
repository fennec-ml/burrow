/* Documents and arrays, what is in them and what they are made of: what objects.ml, arrays.ml, types.ml and gather.ml of lib/core/query/expr do, without loops. */

#include "frame.h"
#include "moments.h"

/* ---- what is made ------------------------------------------------------------------------------------------ */

/* What stands in a document in place of nothing. */
static inline int written_type(int type) { return type == ABSENT || type == UNDEFINED ? NOTHING : type; }

static uint8_t *write_field(uint8_t *to, const void *name, size_t size, const slot *v) {
  uint8_t room[8];
  const raw r = as_raw(v, room);
  *to++ = (uint8_t)written_type(r.type);
  memcpy(to, name, size);
  to[size] = 0;
  to += size + 1;
  if (r.size) memcpy(to, r.at, r.size);
  return to + r.size;
}

static slot written(uint8_t *at, uint8_t *end, int type) {
  *end++ = 0;
  const uint32_t size = (uint32_t)(end - at), first = little32(size);
  memcpy(at, &first, 4);
  return (slot){ .type = (uint8_t)type, .size = size, .at = at };
}

/* a document without what is missing */
static slot object_of(frame *f, const node *n, uint64_t i) {
  size_t size = 5;
  for (uint32_t k = 0; k < n->n_parts; k++) size += known_at(f, n->parts[k])[i].size + n->names[k].size + 2;
  uint8_t *at = make_room_at(f, n->level, size), *to = at + 4;
  if (!at) return odd_value;
  for (uint32_t k = 0; k < n->n_parts; k++) {
    const slot *v = &known_at(f, n->parts[k])[i];
    if (v->type != ABSENT) to = write_field(to, n->names[k].at, n->names[k].size, v);
  }
  return written(at, to, DOCUMENT);
}

static uint32_t write_number(char name[10], uint32_t n) {
  uint32_t digits = 1;
  for (uint32_t left = n; left >= 10; left /= 10) digits++;
  for (uint32_t i = digits; i > 0; i--, n /= 10) name[i - 1] = (char)('0' + n % 10);
  return digits;
}

/* an array, in which what is missing is null */
static slot array_of(frame *f, const node *n, uint64_t i) {
  size_t size = 5;
  for (uint32_t k = 0; k < n->n_parts; k++) size += known_at(f, n->parts[k])[i].size + 12;
  uint8_t *at = make_room_at(f, n->level, size), *to = at + 4;
  if (!at) return odd_value;
  for (uint32_t k = 0; k < n->n_parts; k++) {
    char name[10];
    to = write_field(to, name, write_number(name, k), &known_at(f, n->parts[k])[i]);
  }
  return written(at, to, ARRAY);
}

/* ---- what is there ----------------------------------------------------------------------------------------------- */

/* a text as it is in a document */
#define TEXT(size, s) { (bytes) size "\0\0\0" s, 4 + sizeof s }

/* Schema.type_name, of what OCaml reads: something undefined is null there. */
static slot type_of(const slot *v) {
  static const struct { bytes at; uint32_t size; } names[256] = {
    [DOUBLE] = TEXT("\x07", "double"), [STRING] = TEXT("\x07", "string"), [DOCUMENT] = TEXT("\x07", "object"), [ARRAY] = TEXT("\x06", "array"),
    [BINARY] = TEXT("\x08", "binData"), [UNDEFINED] = TEXT("\x05", "null"), [OBJECT_ID] = TEXT("\x09", "objectId"), [BOOL] = TEXT("\x05", "bool"),
    [DATE] = TEXT("\x05", "date"), [NOTHING] = TEXT("\x05", "null"), [REGEX] = TEXT("\x06", "regex"), [CODE] = TEXT("\x0b", "javascript"),
    [SYMBOL] = TEXT("\x07", "symbol"), [CODE_WITH_SCOPE] = TEXT("\x14", "javascriptWithScope"), [INT32] = TEXT("\x04", "int"),
    [TIMESTAMP] = TEXT("\x0a", "timestamp"), [INT64] = TEXT("\x05", "long"), [DECIMAL] = TEXT("\x08", "decimal"), [MIN_KEY] = TEXT("\x07", "minKey"),
    [MAX_KEY] = TEXT("\x07", "maxKey"), [ABSENT] = TEXT("\x08", "missing")
  };
  return names[v->type].at ? (slot){ .type = STRING, .size = names[v->type].size, .at = names[v->type].at } : odd_value;
}

static slot size_in_bytes(const slot *v) {
  if (NOTHINGS & ONE_TYPE(v->type)) return null_value;
  return v->type == DOCUMENT ? small_number((int32_t)v->size) : odd_value;
}

static raw raw_of(const slot *v) { return (raw){ v->at, v->size, v->type }; }

static slot field_of(frame *f, const slot *name, const slot *v) {
  if (name->type != STRING) return odd_value;
  if (v->type != DOCUMENT) return NOTHINGS & ONE_TYPE(v->type) ? *v : no_value;
  const bytes wanted = text(raw_of(name));
  const uint32_t size = text_size(raw_of(name));
  rest r = inside(raw_of(v));
  field g;
  int found;
  for (; (found = next(&r, &g)) == FOUND; f->work++) if (g.name_size == size && memcmp(g.name, wanted, size) == 0) return as_slot(g.value);
  return found == END ? no_value : odd_value;
}

/* How many elements there are, or -1. */
static int32_t elements_in(frame *f, const slot *v) {
  if (v->type != ARRAY) return -1;
  rest r = inside(raw_of(v));
  field g;
  int found;
  int32_t n = 0;
  while ((found = next(&r, &g)) == FOUND) n++;
  f->work += (uint32_t)n;
  return found == END ? n : -1;
}

/* From behind, if it is less than zero. */
static slot element_at(frame *f, const slot *array, int64_t place) {
  if (array->type != ARRAY) return NOTHINGS & ONE_TYPE(array->type) ? null_value : odd_value;
  rest r = inside(raw_of(array));
  field g;
  int found = END;
  if (place < 0) {
    const int32_t n = elements_in(f, array);
    if (n < 0) return odd_value;
    if ((place += n) < 0) return no_value;
  }
  for (int64_t i = 0; i <= place && (found = next(&r, &g)) == FOUND; i++) f->work++;
  return found == FOUND ? as_slot(g.value) : found == END ? no_value : odd_value;
}

/* a whole number of 32 bits, whatever its type */
static int is_place(const slot *v, int64_t *n) {
  if (v->type == DOUBLE && !(v->real >= INT32_MIN && v->real <= INT32_MAX)) return 0;
  *n = v->type == DOUBLE ? (int64_t)v->real : v->whole;
  return (NUMBERS & ONE_TYPE(v->type)) && *n == (int32_t)*n && (v->type != DOUBLE || (double)*n == v->real);
}

static slot one_of_elements(frame *f, const slot *array, const slot *place) {
  int64_t n;
  if ((NOTHINGS & ONE_TYPE(array->type)) || (NOTHINGS & ONE_TYPE(place->type))) return null_value;
  return array->type == ARRAY && is_place(place, &n) ? element_at(f, array, n) : odd_value;
}

/* ---- of some values one -------------------------------------------------------------------------------------------- */

/* The least or the greatest of them, and of equal ones the first. */
static slot best_of(frame *f, const node *n, uint64_t i, int sign) {
  slot best = null_value;
  int c;
  for (uint32_t k = 0; k < n->n_parts; k++) {
    const slot *v = &known_at(f, n->parts[k])[i];
    if (NOTHINGS & ONE_TYPE(v->type)) continue;
    if (best.type == NOTHING) { best = *v; continue; }
    if (are_numbers(v, &best)) c = compare_numbers(v, &best);
    else if (!compare_others(v, &best, f->letters, &f->room, &c)) return odd_value;
    if (sign * c < 0) best = *v;
  }
  return best;
}

static slot sum_of(frame *f, const node *n, uint64_t i) {
  decimals d = { 0 };
  total t = { 0 };
  for (uint32_t k = 0; k < n->n_parts; k++) add_any(&t, &known_at(f, n->parts[k])[i], &d);
  return total_number(f, n->level, &t, n->operator == AVERAGE);
}

static slot deviation_of(frame *f, const node *n, uint64_t i) {
  moments m = { 0 };
  for (uint32_t k = 0; k < n->n_parts; k++) add_any_moment(&m, &known_at(f, n->parts[k])[i]);
  return deviation_in(&m, n->operator == DEVIATION_OF_SOME);
}

/* ---- all of them ------------------------------------------------------------------------------------------------------- */

static slot piece(frame *f, const node *n, uint64_t i) {
  if (n->kind == OBJECT) return object_of(f, n, i);
  const slot *v = n->n_parts ? &known_at(f, n->parts[0])[i] : NULL;
  switch (n->operator) {
    case TYPE_OF: return type_of(v);
    case SIZE_IN_BYTES: return size_in_bytes(v);
    case FIELD_OF: return field_of(f, v, &known_at(f, n->parts[1])[i]);
    case ARRAY_OF: return array_of(f, n, i);
    case SIZE: { const int32_t size = elements_in(f, v); return size < 0 ? odd_value : small_number(size); }
    case ELEMENT_AT: return one_of_elements(f, v, &known_at(f, n->parts[1])[i]);
    case FIRST_ONE: return element_at(f, v, 0);
    case LAST_ONE: return element_at(f, v, -1);
    case SUM: case AVERAGE: return sum_of(f, n, i);
    case LEAST_ONE: return best_of(f, n, i, 1);
    case GREATEST_ONE: return best_of(f, n, i, -1);
    case DEVIATION_OF_ALL: case DEVIATION_OF_SOME: return deviation_of(f, n, i);
    default: return odd_value;
  }
}

int compute_piece(frame *f, const node *n, state *s, uint64_t rows) {
  arguments a;
  if (!have_arguments(f, n, rows, ~ONE_TYPE(POINTER), 0, &a)) return 0;
  slot *to = room_of(f, s);
  if (!to) return 0;
  /* OCaml makes a document of a DBPointer */
  a.odd |= a.others;
  settle(s, a.odd, put_for(to, a.odd, odd_value));
  for_each_bit(i, rows & ~a.odd) {
    if (f->work > f->much_work) return stop(f, PAUSE);
    const slot v = piece(f, n, i);
    if (f->why != DONE) return 0;
    to[i] = v;
    settle(s, 1ull << i, ONE_TYPE(v.type));
    f->work += 4;
  }
  return 1;
}
