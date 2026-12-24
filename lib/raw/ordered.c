#include "ordered.h"

#include <errno.h>

#include "key.h"
#include "piles.h"

/* the parts of a Calculation.result, and of a Sorter.t: all fields and whether the only one is taken as a whole; a field has a direction */
enum { BY, PLACES, SKIP, MOST };
enum { ALL_FIELDS = 0, IS_WHOLE = 4, DIRECTION = 2 };

typedef struct { int column, is_down; } key_part;

struct ordered {
  sequence rows;
  value fields;
  const key_part *parts; /* none: they stay as they come */
  uint32_t n_parts;
  int is_whole;
  size_t skip, most;     /* so many are passed over, and so many are wanted of the others */
  piles piles;           /* of what they go by, with what came first before others, and behind that the group */
  buffer places;         /* or only the groups */
  size_t at;             /* of these so many have been given */
  uint64_t asking[WORDS], asked[WORDS];
  int is_asking;
};

static const record *next_row(sequence *of);

ordered *ordered_of(value rows, arena **to) {
  const value sorter = Field(rows, BY), places = Field(rows, PLACES);
  ordered *o = allot(to, sizeof(ordered));
  if (!o) return NULL;
  *o = (ordered){ .rows = { next_row }, .skip = (size_t)Long_val(Field(rows, SKIP)), .most = (size_t)Long_val(Field(rows, MOST)) };
  o->fields = Field(sorter, ALL_FIELDS);
  o->is_whole = Bool_val(Field(sorter, IS_WHOLE));
  o->n_parts = (uint32_t)Wosize_val(places);
  key_part *parts = allot(to, o->n_parts * sizeof(key_part));
  if (!parts) return NULL;
  o->parts = parts;
  value fields = o->fields;
  for (uint32_t k = 0; k < o->n_parts; k++, fields = Field(fields, 1))
    parts[k] = (key_part){ Int_val(Field(places, k)), Long_val(Field(Field(fields, 0), DIRECTION)) < 0 };
  begin_piles(&o->piles, o->skip + o->most, sizeof(record *));
  return o;
}

void forget_ordered(ordered *o) {
  if (!o) return;
  forget_piles(&o->piles);
  free(o->places.at);
}

/* ---- what goes in --------------------------------------------------------------------------------------------- */

/* what a row goes by; or 0, if only OCaml can say that, or something went wrong */
static int write_text(const ordered *o, buffer *to, const batch *b, uint32_t row, grouped *from, value letters, int *rc) {
  const size_t before = to->size;
  for (uint32_t k = 0; k < o->n_parts; k++) {
    const slot s = slot_at(&b->fields[o->parts[k].column], row);
    const size_t start = to->size;
    uint8_t room[8];
    if (s.type == ODD || s.type == INSIDE || (s.type == ARRAY && !o->is_whole)) {
      item found;
      to->size = before;
      *rc = source_of(from)->document(source_of(from), row, &found);
      return *rc == 0 && encode_for_sort(to, o->fields, document(&found), letters);
    }
    if (!encode(to, as_raw(&s, room), letters)) return 0;
    if (o->parts[k].is_down) turn_around(to, start);
  }
  return 1;
}

/* The text is at the end of the last pile, from there on. */
static int add(ordered *o, size_t from, const batch *b, uint32_t row, const record *its) {
  const uint64_t came = big64(b->first + row);
  return add_text(&o->piles, last_pile(&o->piles), from, &came, sizeof came, &its, sizeof its) >= 0;
}

int has_enough(const ordered *o) { return o->n_parts == 0 && o->places.size / sizeof(record *) >= o->skip + o->most; }

static int take_as_they_come(ordered *o, const uint64_t *rows, uint32_t n, const record *const *its) {
  for_each_row(row, rows, n) {
    if (has_enough(o)) break;
    if (!put(&o->places, &its[row], sizeof(record *))) return ENOMEM;
  }
  return 0;
}

static int take(ordered *o, const batch *b, const uint64_t *rows, grouped *from, value letters) {
  const record *const *its = records_in(from);
  for_each_row(row, rows, b->rows) {
    pile *p = pile_with_room(&o->piles, 0);
    if (!p) return ENOMEM;
    const size_t start = p->texts.size;
    int rc = 0;
    if (write_text(o, &p->texts, b, row, from, letters, &rc)) {
      if (!add(o, start, b, row, its[row])) return ENOMEM;
    } else {
      if (rc) return rc;
      p->texts.size = start;
      set_bit(o->asking, row);
    }
  }
  return 0;
}

enum outcome order_rows(ordered *o, const batch *b, const uint64_t *rows, grouped *from, value letters, int *rc) {
  if (!o->is_asking) {
    memset(o->asking, 0, sizeof o->asking);
    *rc = o->n_parts > 0 ? take(o, b, rows, from, letters) : take_as_they_come(o, rows, b->rows, records_in(from));
    if (*rc) return NO_MEMORY;
  }
  o->is_asking = count_bits(o->asking, b->rows) > 0;
  return o->is_asking ? ASKS : DONE;
}

uint64_t *rows_in_question(ordered *o) { return memcpy(o->asked, o->asking, sizeof o->asked); }

int take_texts(ordered *o, const batch *b, const grouped *from, value texts) {
  for_each_row(row, o->asked, b->rows) {
    const value its = Field(texts, 0);
    pile *p = pile_with_room(&o->piles, 0);
    const size_t start = p ? p->texts.size : 0;
    if (!p || !put(&p->texts, String_val(its), caml_string_length(its)) || !add(o, start, b, row, records_in(from)[row])) return 0;
    o->asking[row / 64] &= ~(1ull << row % 64);
    texts = Field(texts, 1);
  }
  return 1;
}

/* ---- what comes out --------------------------------------------------------------------------------------------- */

/* the next one, whether it is wanted or not */
static const record *next_of_all(ordered *o) {
  const record *r;
  const bytes its = o->n_parts > 0 ? next_in_order(&o->piles) : o->at < o->places.size / sizeof r ? o->places.at + o->at * sizeof r : NULL;
  if (!its) return NULL;
  o->at++;
  memcpy(&r, its, sizeof r);
  return r;
}

int pass_over(ordered *o) {
  for (int steps = 0; o->at < o->skip; steps++) {
    if (steps == STEPS) return 0;
    if (!next_of_all(o)) break;
  }
  return 1;
}

static const record *next_row(sequence *of) {
  ordered *o = (ordered *)of;
  return o->at < o->skip + o->most ? next_of_all(o) : NULL;
}

size_t so_many_rows(const ordered *o) {
  size_t all = o->places.size / sizeof(record *);
  for (size_t i = 0; i < o->piles.count; i++) all += o->piles.all[i].count;
  all = all < o->skip ? 0 : all - o->skip;
  return all < o->most ? all : o->most;
}

sequence *in_order(ordered *o) { return &o->rows; }
