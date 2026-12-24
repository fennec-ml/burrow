#include "stored.h"

#include <errno.h>

#include "blocks.h"
#include "gather.h"

/* Fields that are read at the same time: those that decide, or the others. */
typedef struct {
  uint32_t first, count; /* so many, from that one on, in the order in which they are asked for */
  column **columns;      /* those of them that the index has, as it numbers them */
  uint32_t n_columns;
  int has_room;          /* for notes */
  value paths;           /* and out of a document all of them are read */
  gathering *gathering;
} side;

typedef struct {
  source source;
  blocks blocks;
  MDB_dbi documents;
  side sides[2];
  column **columns; /* of each field, or NULL */
  vector *vectors;
  slot **own;       /* the slots of a field of which a document had to say something */
  uint64_t first;
  finder finder;
  uint64_t *looked_up;
  /* for documents that are looked up together */
  uint8_t (*keys)[LONGEST_ID];
  entry *found;
  item *items;
  arena **all;
} stored;

/* ---- what only the documents say ------------------------------------------------------------------------------ */

static const slot unknown = { .type = ASK }, nothing = { .type = ABSENT, .at = (bytes) "" };

static int make_room(stored *t, side *s) {
  if (!t->keys) {
    t->keys = allot(t->all, MOST_TOGETHER * sizeof *t->keys);
    t->found = allot(t->all, MOST_TOGETHER * sizeof(entry));
    t->items = allot(t->all, MOST_TOGETHER * sizeof(item));
  }
  if (!s->gathering) s->gathering = gathering_of(s->paths, s->count, t->all);
  return t->keys && t->found && t->items && s->gathering;
}

/* The documents that have the keys of [found]. */
static int find_them(stored *t, entry *found, uint32_t n, int sure, item *to) {
  const int rc = find_all(&t->finder, t->blocks.txn, t->documents, found, n);
  if (rc) return rc;
  for (uint32_t k = 0; k < n; k++) {
    if (!found[k].data.mv_data) return MDB_CORRUPTED;
    to[k] = (item){ found[k].key, found[k].data, sure };
  }
  return MDB_SUCCESS;
}

/* Those of these rows. Nobody knows of them whether they count. */
static int find_documents(stored *t, const uint32_t *rows, uint32_t n) {
  const int rc = need_keys(&t->blocks);
  if (rc) return rc;
  for (uint32_t k = 0; k < n; k++) t->found[k].key = key_of_row(&t->blocks, rows[k], t->keys[k]);
  *t->looked_up += n;
  return find_them(t, t->found, n, 0, t->items);
}

/* The slots of this field are its own from now on, for these rows. */
static int own_slots(stored *t, uint32_t field, const uint64_t *rows, uint32_t n) {
  vector *v = &t->vectors[field];
  if (!t->own[field] && !(t->own[field] = allot(t->all, ROWS * sizeof(slot)))) return 0;
  for_each_row(row, rows, n) t->own[field][row] = slot_at(v, row);
  *v = (vector){ .form = SLOTS, .slots = t->own[field] };
  return 1;
}

static int ask_documents(stored *t, batch *b, side *s, const uint64_t *asking) {
  uint32_t rows[ROWS], n = 0;
  const uint32_t together = so_many_together(t->blocks.txn);
  if (!make_room(t, s)) return ENOMEM;
  for_each_row(row, asking, b->rows) rows[n++] = row;
  for (uint32_t from = 0, some; from < n; from += some) {
    batch found;
    some = n - from < together ? n - from : together;
    const int rc = find_documents(t, rows + from, some);
    if (rc) return rc;
    if (!gather_rows(s->gathering, t->items, some, &found)) return ENOMEM;
    b->plain &= found.plain;
    for (uint32_t i = 0; i < s->count; i++) {
      slot *own = t->own[s->first + i];
      if (t->vectors[s->first + i].slots != own) continue;
      for (uint32_t k = 0; k < some; k++) if (own[rows[from + k]].type == ASK) own[rows[from + k]] = found.fields[i].slots[k];
    }
  }
  return MDB_SUCCESS;
}

/* ---- the source ------------------------------------------------------------------------------------------------- */

static int make_room_for_notes(stored *t, side *s) {
  if (s->has_room || t->blocks.noted == 0) return 1;
  for (uint32_t i = 0; i < s->n_columns; i++) if (!(s->columns[i]->said = allot(t->all, ROWS * sizeof(slot)))) return 0;
  return s->has_room = 1;
}

/* The fields of one side, for these rows. */
static int read_side(stored *t, batch *b, side *s, const uint64_t *rows) {
  uint64_t asking[WORDS] = { 0 };
  int any = 0, rc;
  if (!make_room_for_notes(t, s)) return ENOMEM;
  if ((rc = read_columns(&t->blocks, all_of(&t->blocks), s->columns, s->n_columns))) return rc;
  for (uint32_t i = s->first; i < s->first + s->count; i++) {
    const column *c = t->columns[i];
    t->vectors[i] = c ? c->now : (vector){ .form = SAME, .slots = &unknown };
    if (c) b->size += c->packed.mv_size;
    if (!(types_in(&t->vectors[i], rows, b->rows) & ONE_TYPE(ASK)) || !find_types(ONE_TYPE(ASK), &t->vectors[i], rows, b->rows, asking)) continue;
    any = 1;
    if (!own_slots(t, i, rows, b->rows)) return ENOMEM;
  }
  return any ? ask_documents(t, b, s, asking) : MDB_SUCCESS;
}

static int next_batch(source *s, batch *b) {
  stored *t = (stored *)s;
  uint64_t all[WORDS];
  int rc;
  while (is_through(&t->blocks)) if ((rc = next_block(&t->blocks))) return rc;
  if ((rc = next_rows(&t->blocks, ROWS))) return rc;
  *b = (batch){ .rows = t->blocks.count, .plain = 1, .first = t->first, .fields = t->vectors };
  t->first += b->rows;
  set_all(all, b->rows);
  return b->rows > 0 ? read_side(t, b, &t->sides[0], all) : MDB_SUCCESS;
}

static int fill_batch(source *s, batch *b) {
  stored *t = (stored *)s;
  side *others = &t->sides[1];
  if (count_bits(b->chosen, b->rows) > 0) return read_side(t, b, others, b->chosen);
  for (uint32_t i = 0; i < others->count; i++) t->vectors[others->first + i] = (vector){ .form = SAME, .slots = &nothing };
  return MDB_SUCCESS;
}

static int find_document(source *s, uint32_t row, item *to) {
  stored *t = (stored *)s;
  if (!make_room(t, &t->sides[0])) return ENOMEM;
  const int rc = find_documents(t, &row, 1);
  *to = t->items[0];
  return rc;
}

/* ---- some of its rows, once all have been read --------------------------------------------------------------------- */

/* the key of the document, behind how long it is */
static int keep_key(source *s, uint32_t row, buffer *to) {
  stored *t = (stored *)s;
  uint8_t room[LONGEST_ID];
  const int rc = need_keys(&t->blocks);
  if (rc) return rc;
  const MDB_val key = key_of_row(&t->blocks, row, room);
  const uint32_t size = little32((uint32_t)(sizeof size + key.mv_size));
  return put(to, &size, sizeof size) && put(to, key.mv_data, key.mv_size) ? MDB_SUCCESS : ENOMEM;
}

int stored_documents(source *of, const bytes *kept, uint32_t n, int only_keys, item *to) {
  for (uint32_t k = 0; k < n; k++) to[k] = (item){ .key = { load32(kept[k]) - sizeof(uint32_t), (uint8_t *)kept[k] + sizeof(uint32_t) }, .sure = 1 };
  for (uint32_t from = 0, some; !only_keys && from < n; from += some) {
    entry found[MOST_TOGETHER];
    some = n - from < MOST_TOGETHER ? n - from : MOST_TOGETHER;
    for (uint32_t k = 0; k < some; k++) found[k].key = to[from + k].key;
    const int rc = find_them((stored *)of, found, some, 1, to + from);
    if (rc) return rc;
  }
  return MDB_SUCCESS;
}

/* ---- the whole ----------------------------------------------------------------------------------------------------- */

static int begin_side(stored *t, side *s, value paths, uint32_t first, uint32_t count, const int *numbers) {
  value *some = allot(t->all, (count + 1) * sizeof(value));
  *s = (side){ .first = first, .count = count, .columns = allot(t->all, count * sizeof(column *)) };
  if (!some || !s->columns) return 0;
  some[0] = (value)Caml_out_of_heap_header(count, 0);
  s->paths = (value)(some + 1);
  for (uint32_t i = 0; i < count; i++) {
    some[1 + i] = Field(paths, first + i);
    t->columns[first + i] = NULL;
    if (numbers[first + i] < 0) continue;
    column *c = allot(t->all, sizeof(column));
    if (!c) return 0;
    c->number = (uint32_t)numbers[first + i];
    c->turn = 0;
    c->said = NULL;
    memset(&c->finder, 0, sizeof(finder));
    t->columns[first + i] = c;
    uint32_t at = s->n_columns++;
    for (; at > 0 && s->columns[at - 1]->number > c->number; at--) s->columns[at] = s->columns[at - 1];
    s->columns[at] = c;
  }
  return 1;
}

int stored_of(source **to, index_of_columns index, value paths, uint32_t deciding, const int *numbers, uint64_t *looked_up, arena **all) {
  const uint32_t fields = (uint32_t)Wosize_val(paths);
  stored *t = allot(all, sizeof(stored));
  if (!t) return ENOMEM;
  *t = (stored){ .source = { next_batch, fill_batch, find_document, keep_key, 0 }, .documents = index.documents, .looked_up = looked_up, .all = all };
  t->columns = allot(all, fields * sizeof(column *));
  t->vectors = allot(all, fields * sizeof(vector));
  t->own = allot(all, fields * sizeof(slot *));
  t->blocks.runs = allot(all, ROWS * sizeof(run));
  t->blocks.said = allot(all, ROWS * sizeof(entry));
  if (!t->columns || !t->vectors || !t->own || !t->blocks.runs || !t->blocks.said) return ENOMEM;
  memset(t->own, 0, fields * sizeof(slot *));
  if (!begin_side(t, &t->sides[0], paths, 0, deciding, numbers) || !begin_side(t, &t->sides[1], paths, deciding, fields - deciding, numbers)) return ENOMEM;
  *to = &t->source;
  return start_blocks(&t->blocks, index.txn, index.table, NULL, NULL);
}
