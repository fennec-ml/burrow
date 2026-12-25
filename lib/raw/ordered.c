#include "ordered.h"

#include <errno.h>

#include "key.h"
#include "piles.h"

/* the parts of a Calculation.result, and of a Sorter.t: all fields and whether the only one is taken as a whole; a field has a direction */
enum { BY, PLACES, SKIP, MOST, TURNED };
enum { ALL_FIELDS = 0, IS_WHOLE = 4, DIRECTION = 2 };

typedef struct { int column, is_down; } key_part;

struct ordered {
  sequence rows;
  value fields;
  const key_part *parts;
  uint32_t n_parts;
  int is_whole;
  int is_turned;         /* the last ones first, of those that are the same in all parts: if there are none and it is not, they stay as they come */
  size_t skip, most;     /* so many are passed over, and so many are wanted of the others */
  piles piles;           /* of what they go by, with what came first before others, and behind that what is kept of the row */
  buffer places;         /* or only that */
  size_t at;             /* of these so many have been given */
  uint64_t asking[WORDS], asked[WORDS];
  int is_asking;
};

static const record *next_group(sequence *of);

ordered *ordered_of(value rows, arena **to) {
  const value sorter = Field(rows, BY), places = Field(rows, PLACES);
  ordered *o = allot(to, sizeof(ordered));
  if (!o) return NULL;
  *o = (ordered){ .rows = { next_group }, .skip = (size_t)Long_val(Field(rows, SKIP)), .most = (size_t)Long_val(Field(rows, MOST)) };
  o->fields = Field(sorter, ALL_FIELDS);
  o->is_whole = Bool_val(Field(sorter, IS_WHOLE));
  o->is_turned = Bool_val(Field(rows, TURNED));
  o->n_parts = (uint32_t)Wosize_val(places);
  key_part *parts = allot(to, o->n_parts * sizeof(key_part));
  if (!parts) return NULL;
  o->parts = parts;
  value fields = o->fields;
  for (uint32_t k = 0; k < o->n_parts; k++, fields = Field(fields, 1))
    parts[k] = (key_part){ Int_val(Field(places, k)), Long_val(Field(Field(fields, 0), DIRECTION)) < 0 };
  begin_piles(&o->piles, o->skip + o->most, 0);
  return o;
}

void forget_ordered(ordered *o) {
  if (!o) return;
  forget_piles(&o->piles);
  free(o->places.at);
}

/* ---- what goes in --------------------------------------------------------------------------------------------- */

/* What a row goes by, see encode_for_sort; NOT_ENCODED if only OCaml can say that, or something went wrong. */
static int write_text(const ordered *o, buffer *to, const batch *b, uint32_t row, source *from, value letters, int *rc) {
  const size_t before = to->size;
  const key_text last = { o->piles.last.at, o->piles.last.size };
  for (uint32_t k = 0; k < o->n_parts; k++) {
    const slot s = slot_at(&b->fields[o->parts[k].column], row);
    const size_t start = to->size;
    uint8_t room[8];
    if (s.type == ODD || s.type == INSIDE || (s.type == ARRAY && !o->is_whole)) {
      item found;
      to->size = before;
      *rc = from->document(from, row, &found);
      return *rc != 0 ? NOT_ENCODED : encode_for_sort(to, o->fields, document(&found), letters, NULL);
    }
    if (!encode(to, as_raw(&s, room), letters)) return NOT_ENCODED;
    if (o->parts[k].is_down) turn_around(to, start);
    if (o->piles.bounded && may_stop_behind(k, o->n_parts) && is_beyond(to, before, &last)) {
      to->size = before;
      return BEYOND_LAST;
    }
  }
  return ENCODED;
}

/* The text is at the end of the last pile, from there on. Most rows come after all that are wanted, and of those nothing is kept. */
static int add(ordered *o, size_t text, const batch *b, uint32_t row, source *from) {
  const uint64_t came = big64(o->is_turned ? ~(b->first + row) : b->first + row);
  pile *p = last_pile(&o->piles);
  const int is_wanted = add_text(&o->piles, p, text, &came, sizeof came, "", 0);
  return is_wanted < 0 ? ENOMEM : is_wanted ? from->keep(from, row, &p->texts) : 0;
}

/* whether they stay as they come, and whether nothing but what is kept of them is needed for that: it always has the same number of bytes then */
static inline int as_they_come(const ordered *o) { return o->n_parts == 0 && !o->is_turned; }
static inline int stay(const ordered *o) { return as_they_come(o) && o->piles.behind > 0; }
static inline size_t so_many_places(const ordered *o) { return o->places.size > 0 ? o->places.size / o->piles.behind : 0; }

int has_enough(const ordered *o) { return as_they_come(o) && so_many_rows(o) >= o->most; }

static int take_as_they_come(ordered *o, const uint64_t *rows, uint32_t n, source *from) {
  for_each_row(row, rows, n) {
    if (so_many_places(o) >= o->skip + o->most) break;
    const int rc = from->keep(from, row, &o->places);
    if (rc) return rc;
  }
  return 0;
}

static int take(ordered *o, const batch *b, const uint64_t *rows, source *from, value letters) {
  for_each_row(row, rows, b->rows) {
    pile *p = pile_with_room(&o->piles, 0);
    if (!p) return ENOMEM;
    const size_t start = p->texts.size;
    int rc = 0;
    const int written = write_text(o, &p->texts, b, row, from, letters, &rc);
    if (written == ENCODED) {
      if ((rc = add(o, start, b, row, from))) return rc;
    } else if (written == NOT_ENCODED) {
      if (rc) return rc;
      p->texts.size = start;
      set_bit(o->asking, row);
    }
  }
  return 0;
}

enum outcome order_rows(ordered *o, const batch *b, const uint64_t *rows, source *from, value letters, int *rc) {
  if (!o->is_asking) {
    memset(o->asking, 0, sizeof o->asking);
    o->piles.behind = from->kept;
    *rc = stay(o) ? take_as_they_come(o, rows, b->rows, from) : take(o, b, rows, from, letters);
    if (*rc) return NO_MEMORY;
  }
  o->is_asking = count_bits(o->asking, b->rows) > 0;
  return o->is_asking ? ASKS : DONE;
}

uint64_t *rows_in_question(ordered *o) { return memcpy(o->asked, o->asking, sizeof o->asked); }

int take_texts(ordered *o, const batch *b, source *from, value texts) {
  for_each_row(row, o->asked, b->rows) {
    const value its = Field(texts, 0);
    pile *p = pile_with_room(&o->piles, 0);
    const size_t start = p ? p->texts.size : 0;
    if (!p || !put(&p->texts, String_val(its), caml_string_length(its))) return ENOMEM;
    const int rc = add(o, start, b, row, from);
    if (rc) return rc;
    o->asking[row / 64] &= ~(1ull << row % 64);
    texts = Field(texts, 1);
  }
  return 0;
}

/* ---- what comes out --------------------------------------------------------------------------------------------- */

/* the next one, whether it is wanted or not */
static bytes next_of_all(ordered *o) {
  const bytes its = !stay(o) ? next_in_order(&o->piles) : o->at < so_many_places(o) ? o->places.at + o->at * o->piles.behind : NULL;
  if (its) o->at++;
  return its;
}

int pass_over(ordered *o) {
  for (int steps = 0; o->at < o->skip; steps++) {
    if (steps == STEPS) return 0;
    if (!next_of_all(o)) break;
  }
  return 1;
}

bytes next_kept(ordered *o) { return o->at < o->skip + o->most ? next_of_all(o) : NULL; }

static const record *next_group(sequence *of) {
  const record *r = NULL;
  const bytes its = next_kept((ordered *)of);
  if (its) memcpy(&r, its, sizeof r);
  return r;
}

size_t so_many_rows(const ordered *o) {
  size_t all = so_many_places(o);
  for (size_t i = 0; i < o->piles.count; i++) all += o->piles.all[i].count;
  all = all < o->skip ? 0 : all - o->skip;
  return all < o->most ? all : o->most;
}

sequence *in_order(ordered *o) { return &o->rows; }
