#include "unwound.h"

#include "found.h"
#include "gather.h"

/* Calculation.place */
enum { ELEMENT, ITS_NUMBER };
enum { ABOVE, INSIDE_OF_IT };

struct unwound {
  const unwinding *asked;
  arena **all;
  gathering *gathering; /* of what is in the elements, or NULL */
  const batch *above;
  uint64_t rows[WORDS]; /* of these */
  uint32_t row;         /* and this one is next, or its array is [open] */
  int is_open;
  rest left;
  uint32_t number;      /* of its next element */
  uint64_t first;
  uint32_t room;        /* of what follows, a row each: */
  int is_full;          /* the last ones have taken all of it */
  slot *its, *its_number;
  uint32_t *rows_above, *numbers;
  item *documents;      /* where it is looked for what is in there: in an empty one, if the element is none, and in a broken one, if only OCaml knows */
  vector *vectors;
  slot **slots;         /* of the fields that the row above has */
};

/* A few documents have few elements, and they are not to pay for many: there is room for more once they are more. */
enum { FEWEST = 64, MORE_EACH_TIME = 4 };

unwound *unwound_of(const unwinding *asked, arena **all) {
  const uint32_t fields = (uint32_t)Wosize_val(asked->places);
  unwound *e = allot(all, sizeof(unwound));
  if (!e) return NULL;
  *e = (unwound){ .asked = asked, .all = all, .vectors = allot(all, fields * sizeof(vector) + 1), .slots = allot(all, fields * sizeof(slot *) + 1) };
  if (!e->vectors || !e->slots) return NULL;
  if (Wosize_val(asked->inside) > 0 && !(e->gathering = gathering_of(asked->inside, 0, all))) return NULL;
  return e;
}

static int make_room(unwound *e) {
  const value places = e->asked->places;
  const uint32_t rows = e->room ? MORE_EACH_TIME * e->room : FEWEST;
  e->room = 0;
  e->its = allot(e->all, rows * sizeof(slot));
  e->its_number = allot(e->all, rows * sizeof(slot));
  e->rows_above = allot(e->all, rows * sizeof(uint32_t));
  e->numbers = allot(e->all, rows * sizeof(uint32_t));
  e->documents = allot(e->all, rows * sizeof(item));
  if (!e->its || !e->its_number || !e->rows_above || !e->numbers || !e->documents) return 0;
  for (mlsize_t i = 0; i < Wosize_val(places); i++)
    if (Is_block(Field(places, i)) && Tag_val(Field(places, i)) == ABOVE && !(e->slots[i] = allot(e->all, rows * sizeof(slot)))) return 0;
  e->room = rows;
  return 1;
}

void begin_unwound(unwound *e, const batch *above, const uint64_t *rows) {
  e->above = above;
  memcpy(e->rows, rows, words(above->rows) * 8);
  e->row = 0;
  e->is_open = 0;
}

static const uint8_t empty[] = { 5, 0, 0, 0, 0 };

static void put_row(unwound *e, uint32_t n, slot its, int has_number) {
  e->its[n] = its;
  e->its_number[n] = has_number ? (slot){ .type = INT64, .size = 8, .whole = e->number } : (slot){ .type = NOTHING, .at = empty };
  e->rows_above[n] = e->row;
  e->numbers[n] = has_number ? e->number : 0;
  if (!e->gathering) return;
  const int is_unknown = its.type == ODD || its.type == POINTER;
  e->documents[n].document = its.type == DOCUMENT ? (MDB_val){ its.size, (void *)its.at } : (MDB_val){ is_unknown ? 0 : sizeof empty, (void *)empty };
}

/* The next one that has a row, or all of them. */
static void pass_over(unwound *e) { while (e->row < e->above->rows && !has_bit(e->rows, e->row)) e->row++; }

static uint32_t take_some(unwound *e, uint64_t *arrays, size_t *size) {
  const vector *with = &e->above->fields[e->asked->array];
  const slot nothing = { .type = ABSENT, .at = empty };
  uint32_t n = 0;
  while (n < e->room && *size < BYTES) {
    if (!e->is_open) {
      pass_over(e);
      if (e->row == e->above->rows) break;
      const slot s = slot_at(with, e->row);
      e->number = 0;
      if (s.type == ARRAY) {
        e->left = inside((raw){ s.at, s.size, ARRAY });
        e->is_open = 1;
      } else {
        /* an array on the way to it is not looked into */
        const int is_none = s.type == INSIDE || ONE_TYPE(s.type) & NOTHINGS;
        if (s.type == INSIDE) set_bit(arrays, n);
        if (!is_none || e->asked->keeps) put_row(e, n++, s, 0);
        e->row++;
        continue;
      }
    }
    field f;
    const int found = next(&e->left, &f);
    if (found == FOUND) {
      if (f.value.type == ARRAY) set_bit(arrays, n);
      put_row(e, n++, as_slot(f.value), 1);
      e->number++;
      *size += f.value.size;
      continue;
    }
    if (found == BROKEN) put_row(e, n++, (slot){ .type = ODD, .at = empty }, 1);
    else if (e->number == 0 && e->asked->keeps) put_row(e, n++, nothing, 0);
    e->is_open = 0;
    e->row++;
  }
  return n;
}

/* What the rows above have is the same for all elements that one of them has. */
static void take_from_above(const unwound *e, const vector *from, slot *to, uint32_t n) {
  if (from->form == SLOTS) for (uint32_t i = 0; i < n; i++) to[i] = from->slots[e->rows_above[i]];
  else for (uint32_t i = 0; i < n; i++) to[i] = slot_at(from, e->rows_above[i]);
}

/* An array among the elements, or on the way to where they should be, is one on the way to what is in there: with the names that lead to it. */
static void put_arrays(const unwound *e, slot *to, const uint64_t *arrays, uint32_t n) {
  for_each_row(row, arrays, n) {
    to[row] = e->its[row];
    if (to[row].type == ARRAY) to[row] = (slot){ .type = INSIDE, .names = (uint8_t)e->asked->names, .size = to[row].size, .at = to[row].at };
  }
}

/* The paths that were gathered begin behind those names. */
static void add_names(const unwound *e, slot *to, uint32_t n) { for (uint32_t i = 0; i < n; i++) if (to[i].type == INSIDE) to[i].names += (uint8_t)e->asked->names; }

int next_unwound(unwound *e, batch *b) {
  uint64_t arrays[WORDS] = { 0 };
  batch within = { .plain = 1 };
  size_t size = 0;
  *b = (batch){ .rows = 0 };
  if (!e->above) return 1;
  if ((!e->room || (e->is_full && e->room < ROWS)) && !make_room(e)) return 0;
  const uint32_t n = take_some(e, arrays, &size);
  if (n == 0) { e->above = NULL; return 1; }
  e->is_full = n == e->room;
  if (e->gathering && !gather_rows(e->gathering, e->documents, n, &within)) return 0;
  const vector *with = &e->above->fields[e->asked->array];
  const uint8_t passing = (uint8_t)goes_by(e->above, with);
  const int has_arrays = count_bits(arrays, n) > 0;
  int is_plain = e->above->plain && within.plain && !has_arrays;
  for (mlsize_t i = 0; i < Wosize_val(e->asked->places); i++) {
    const value place = Field(e->asked->places, i);
    vector *to = &e->vectors[i];
    if (Is_long(place)) {
      *to = (vector){ .form = SLOTS, .passing = passing, .slots = Int_val(place) == ELEMENT ? e->its : e->its_number };
      continue;
    }
    const int number = Int_val(Field(place, 0));
    if (Tag_val(place) == ABOVE) {
      const vector *from = &e->above->fields[number];
      *to = (vector){ .form = SLOTS, .passing = (uint8_t)goes_by(e->above, from), .slots = e->slots[i] };
      take_from_above(e, from, e->slots[i], n);
      continue;
    }
    *to = within.fields[number];
    to->passing = passing;
    if (!within.plain) add_names(e, (slot *)to->slots, n);
    if (has_arrays) put_arrays(e, (slot *)to->slots, arrays, n);
  }
  *b = (batch){ .rows = n, .passing = e->above->passing, .plain = is_plain, .size = size, .first = e->first, .fields = e->vectors };
  e->first += n;
  return 1;
}

uint32_t row_above(const unwound *e, uint32_t row) { return e->rows_above[row]; }
uint32_t number_there(const unwound *e, uint32_t row) { return e->numbers[row]; }
