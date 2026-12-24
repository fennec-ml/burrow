/* Writing an index of columns: notes, and the blocks that are made of them or of the documents. See blocks.h and blocks.mli.

   A block is not written again for one document. New and changed ones are noted, and once there are more notes than wanted those of one block after the other
   go into it, in turns through the whole table. So with documents that come in any order, each block has gathered as many as it can when its turn comes. */

#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/signals.h>
#include <errno.h>

#include "blocks.h"
#include "env.h"
#include "gather.h"
#include "outside.h"

enum {
  FORMAT = 1,
  SMALL = FULL / 4,  /* a block with fewer rows is given up, and the one before it gets them */
  MANY = 4 * ROWS,   /* at most so many rows are packed at once, and those that the block has besides */
  PIECES = (MANY + ROWS) / FULL + 1,
  GROUP = 8,         /* of fields that are read together */
  LARGE = 1 << 26    /* a block of documents that have so many bytes gets no more */
};

static const MDB_val no_key = { 0, "" };

/* ---- what there is at all ---------------------------------------------------------------------------------------- */

/* Behind it in its record are so many rows for each field of which only their documents know the value, and then the key where the round goes on. */
typedef struct { uint64_t format, others, fields; /* records that are no notes, with this one */ } about_all;
typedef struct { about_all all; int is_there; uint8_t after[LONGEST_ID]; size_t after_size; uint64_t notes; } state;

/* The rows of its fields are added to those that are [asking], if they are given. Each of them is in a block, which has a record. */
static int read_state(state *s, MDB_txn *txn, MDB_dbi table, uint64_t *asking, uint32_t fields) {
  MDB_val key = { 1, "a" }, data;
  MDB_stat stat;
  int rc = mdb_stat(txn, table, &stat);
  if (rc) return rc;
  *s = (state){ .all = { .format = FORMAT } };
  rc = mdb_get(txn, table, &key, &data);
  if (rc == MDB_SUCCESS) {
    bytes at = data.mv_data;
    size_t left = data.mv_size;
    if (left < sizeof s->all) return MDB_CORRUPTED;
    memcpy(&s->all, at, sizeof s->all);
    at += sizeof s->all, left -= sizeof s->all;
    if (s->all.format != FORMAT || s->all.others > stat.ms_entries || s->all.fields > left / 8 || (asking && s->all.fields != fields)) return MDB_CORRUPTED;
    for (uint32_t i = 0; asking && i < fields; i++) {
      const uint64_t rows = load64(at + 8 * (size_t)i);
      if (rows / ROWS > s->all.others) return MDB_CORRUPTED;
      asking[i] += rows;
    }
    at += 8 * s->all.fields, left -= 8 * s->all.fields;
    if (left > LONGEST_ID) return MDB_CORRUPTED;
    memcpy(s->after, at, s->after_size = left);
    s->is_there = 1;
  } else if (rc != MDB_NOTFOUND) return rc;
  s->notes = stat.ms_entries - s->all.others;
  return MDB_SUCCESS;
}

static int write_state(state *s, MDB_txn *txn, MDB_dbi table, const uint64_t *asking, uint32_t fields) {
  const size_t of_fields = 8 * (size_t)fields;
  MDB_val key = { 1, "a" }, data = { sizeof s->all + of_fields + s->after_size, NULL };
  MDB_stat stat;
  int rc = mdb_stat(txn, table, &stat);
  if (rc) return rc;
  s->all.others = stat.ms_entries - s->notes + !s->is_there;
  s->all.fields = fields;
  if ((rc = mdb_put(txn, table, &key, &data, MDB_RESERVE))) return rc;
  uint8_t *to = data.mv_data;
  memcpy(to, &s->all, sizeof s->all);
  memcpy(to + sizeof s->all, asking, of_fields);
  memcpy(to + sizeof s->all + of_fields, s->after, s->after_size);
  return MDB_SUCCESS;
}

static void go_on_at(state *s, MDB_val key) { memcpy(s->after, key.mv_data, s->after_size = key.mv_size); }

/* ---- what is to be written ----------------------------------------------------------------------------------------------- */

/* A record that is to be put, or that goes. Its key is in the bytes, and behind it what it has, up to the key of the next. */
typedef struct { size_t at; uint32_t key; int goes; } change;

typedef struct {
  uint32_t fields;
  blocks b;
  column columns[GROUP], *each[GROUP];
  slot values[GROUP][ROWS]; /* what the notes say of these */
  slot line[ROWS];          /* one field of all rows */
  bench bench;
  buffer bytes, changes;
  buffer rests;             /* of the keys of a block, */
  uint32_t ends[ROWS];      /* and where each ends */
  run runs[MANY + ROWS];
  entry said[MANY + ROWS];
  item items[ROWS];
  uint64_t asking[];        /* of each field, so many rows that have an ASK */
} packer;

static packer *packer_of(uint32_t fields) {
  packer *p = calloc(1, sizeof(packer) + fields * sizeof(uint64_t));
  if (!p) return NULL;
  p->fields = fields;
  p->b.runs = p->runs;
  p->b.said = p->said;
  for (uint32_t i = 0; i < GROUP; i++) { p->each[i] = &p->columns[i]; p->columns[i].said = p->values[i]; }
  return p;
}

static void forget_packer(packer *p) {
  if (!p) return;
  free(p->bytes.at);
  free(p->changes.at);
  free(p->rests.at);
  free(p);
}

/* The fields from this one on, as many as go together. Something may have been written since the last ones were read, and then no page is where it was. */
static uint32_t group_from(packer *p, uint32_t field) {
  const uint32_t n = p->fields - field < GROUP ? p->fields - field : GROUP;
  for (uint32_t i = 0; i < n; i++) {
    column *c = &p->columns[i];
    c->number = field + i;
    c->turn = 0;
    memset(&c->finder, 0, sizeof(finder));
  }
  return n;
}

static int add_change(packer *p, MDB_val key, int goes) {
  const change c = { p->bytes.size, (uint32_t)key.mv_size, goes };
  return put(&p->bytes, key.mv_data, key.mv_size) && put(&p->changes, &c, sizeof c);
}

static void read_line(packer *p, const vector *v, uint32_t rows) { for (uint32_t row = 0; row < rows; row++) p->line[row] = slot_at(v, row); }

static uint32_t asking_in(const vector *v, uint32_t rows) {
  uint64_t all[WORDS], found[WORDS] = { 0 };
  set_all(all, rows);
  return types_in(v, all, rows) & ONE_TYPE(ASK) && find_types(ONE_TYPE(ASK), v, all, rows, found) ? count_bits(found, rows) : 0;
}

/* a column that is read will not be there any more */
static void forget_asking(packer *p, const column *c) { p->asking[c->number] -= asking_in(&c->lying, p->b.rows); }

/* The line becomes a column of the block with this key, or it goes if there was one and nobody has anything there any more. */
static int change_column(packer *p, uint32_t field, MDB_val begins, uint32_t rows, int was_there) {
  record_key room;
  const MDB_val key = column_record(&room, field, begins);
  uint32_t row = 0;
  while (row < rows && p->line[row].type == ABSENT) row++;
  if (row == rows) return !was_there || add_change(p, key, 1);
  p->asking[field] += asking_in(&(vector){ .form = SLOTS, .slots = p->line }, rows);
  return add_change(p, key, 0) && pack(&p->bytes, p->line, rows, &p->bench);
}

/* The keys of these rows become the record of the block with this one. */
static int change_keys(packer *p, part r, MDB_val begins) {
  const blocks *b = &p->b;
  uint8_t rooms[3][LONGEST_ID];
  const MDB_val first = key_of_row(b, r.row, rooms[0]), last = key_of_row(b, r.row + r.rows - 1, rooms[1]);
  const bytes x = first.mv_data, y = last.mv_data;
  size_t shared = 0, size = first.mv_size;
  while (shared < first.mv_size && shared < last.mv_size && x[shared] == y[shared]) shared++;
  p->rests.size = 0;
  const run *its = run_of(b, r.row);
  for (uint32_t i = 0; i < r.rows; i++) {
    if (r.row + i == end_of_run(b, its)) its++;
    const MDB_val key = key_in_run(b, its, r.row + i, rooms[2]);
    if (key.mv_size != size) size = shared;
    if (!put(&p->rests, (bytes)key.mv_data + shared, key.mv_size - shared)) return 0;
    p->ends[i] = little32((uint32_t)p->rests.size);
  }
  const keys_head h = { (uint16_t)r.rows, (uint16_t)shared, (uint16_t)(size - shared), 0 };
  record_key room;
  return add_change(p, record_of(&room, 'b', begins), 0) && put(&p->bytes, &h, sizeof h) && put(&p->bytes, x, shared)
      && (size > shared || put(&p->bytes, p->ends, r.rows * sizeof *p->ends)) && put(&p->bytes, p->rests.at, p->rests.size);
}

static int write_changes(const packer *p, MDB_cursor *c) {
  const change *all = (const change *)p->changes.at, *end = all + p->changes.size / sizeof(change);
  int rc = MDB_SUCCESS;
  for (const change *it = all; it < end && rc == MDB_SUCCESS; it++) {
    const size_t from = it->at + it->key, until = it + 1 < end ? it[1].at : p->bytes.size;
    MDB_val key = { it->key, p->bytes.at + it->at }, data = { until - from, p->bytes.at + from };
    if (!it->goes) rc = mdb_cursor_put(c, &key, &data, 0);
    else if ((rc = mdb_cursor_get(c, &key, &data, MDB_SET)) == MDB_NOTFOUND) rc = MDB_SUCCESS;
    else if (rc == MDB_SUCCESS) rc = mdb_cursor_del(c, 0);
  }
  return rc;
}

/* ---- packing ---------------------------------------------------------------------------------------------------------------- */

/* On to the block whose turn it is: that of the next note, from where the round has come to or from the beginning. */
static int find_turn(packer *p, const state *s, MDB_txn *txn, MDB_dbi table) {
  MDB_val after = { s->after_size, (void *)s->after };
  record_key lo, hi;
  entry note, block;
  walk w;
  int rc;
  for (;; after = no_key) {
    if ((rc = walk_start(&w, txn, table, record_of(&lo, 'n', after), record_of(&hi, 'n' + 1, no_key), 0)) || (rc = next_entry(&w, &note))) return rc;
    if (note.key.mv_data || after.mv_size == 0) break;
  }
  if (!note.key.mv_data) return MDB_CORRUPTED;
  /* the last one that begins with its key or before it */
  MDB_val behind = record_of(&hi, 'b', key_in(&note));
  hi.at[behind.mv_size++] = 0;
  if ((rc = walk_start(&w, txn, table, record_of(&lo, 'b', no_key), behind, 1)) || (rc = next_entry(&w, &block))) return rc;
  const MDB_val begins = block.key.mv_data ? key_in(&block) : no_key;
  rc = start_blocks(&p->b, txn, table, block.key.mv_data ? &begins : NULL, NULL);
  return rc ? rc : next_block(&p->b);
}

/* All rows of the block with what is noted of it. Of very many notes some are left for the next time. */
static int all_rows(blocks *b) {
  const int rc = next_rows(b, MANY);
  if (rc) return rc;
  if (b->row < b->rows) add_run(b, (int32_t)b->row, b->rows - b->row);
  b->row = b->rows;
  return need_keys(b);
}

/* The documents are the same, and some have other values. */
static int change_values(packer *p) {
  const blocks *b = &p->b;
  for (uint32_t field = 0, n; field < p->fields; field += n) {
    n = group_from(p, field);
    const int rc = read_columns(b, all_of(b), p->each, n);
    if (rc) return rc;
    for (const column *c = p->columns; c < p->columns + n; c++) {
      int same = 1;
      for (const run *r = b->runs; r < b->runs + b->n_runs && same; r++) {
        if (r->from >= 0) continue;
        const slot was = slot_at(&c->lying, r->row);
        same = is_equal(&was, &c->said[noted_as(r->from)]);
      }
      if (same) continue;
      forget_asking(p, c);
      read_line(p, &c->now, b->count);
      if (!change_column(p, c->number, b->begins, b->count, c->packed.mv_data != NULL)) return ENOMEM;
    }
  }
  return MDB_SUCCESS;
}

/* The rows become blocks, of which the first one keeps the key. The last block of all is filled up, for what comes then is mostly new and behind it. Others are
   parted equally. */
static int make_blocks(packer *p) {
  const blocks *b = &p->b;
  const int is_last = !b->block.key.mv_data;
  const uint32_t n = (b->count + FULL - 1) / FULL;
  part parts[PIECES];
  MDB_val begins[PIECES];
  uint8_t rooms[PIECES][LONGEST_ID];
  const run *its = b->runs, *const last = b->runs + b->n_runs;
  for (uint32_t i = 0, note = 0; i < n; i++) {
    const uint32_t row = is_last ? i * FULL : b->count * i / n, end = i + 1 == n ? b->count : is_last ? row + FULL : b->count * (i + 1) / n;
    parts[i] = (part){ row, end - row, note, 0 };
    for (; its < last && its->row < end; its++) note += its->from < 0;
    parts[i].notes = note - parts[i].note;
    begins[i] = i == 0 ? b->begins : key_of_row(b, row, rooms[i]);
  }
  for (uint32_t field = 0, some; field < p->fields; field += some) {
    some = group_from(p, field);
    for (uint32_t i = 0; i < n; i++) {
      const int rc = read_columns(b, parts[i], p->each, some);
      if (rc) return rc;
      for (const column *c = p->columns; c < p->columns + some; c++) {
        if (i == 0) forget_asking(p, c);
        read_line(p, &c->now, parts[i].rows);
        if (!change_column(p, c->number, begins[i], parts[i].rows, i == 0 && c->packed.mv_data != NULL)) return ENOMEM;
      }
    }
  }
  for (uint32_t i = 0; i < n; i++) if (!change_keys(p, parts[i], begins[i])) return ENOMEM;
  return MDB_SUCCESS;
}

static int drop_block(packer *p) {
  const blocks *b = &p->b;
  record_key room;
  int all = !b->is_written || add_change(p, record_of(&room, 'b', b->begins), 1);
  for (uint32_t i = 0; i < p->fields && all && b->is_written; i++) all = add_change(p, column_record(&room, i, b->begins), 1);
  return all ? MDB_SUCCESS : ENOMEM;
}

/* Its rows, if any are left, are notes again, and belong to the block before it from now on. */
static int give_up(packer *p, slot *values) {
  const blocks *b = &p->b;
  for (uint32_t field = 0, n; field < p->fields; field += n) {
    n = group_from(p, field);
    const int rc = read_columns(b, all_of(b), p->each, n);
    if (rc) return rc;
    for (uint32_t i = 0; i < n; i++) {
      forget_asking(p, &p->columns[i]);
      for (uint32_t row = 0; row < b->count; row++) values[(size_t)(field + i) * b->count + row] = slot_at(&p->columns[i].now, row);
    }
  }
  for (uint32_t row = 0; row < b->count; row++) {
    uint8_t own[LONGEST_ID];
    record_key room;
    if (!add_change(p, record_of(&room, 'n', key_of_row(b, row, own)), 0) || !put_note(&p->bytes, values + row, b->count, p->fields)) return ENOMEM;
  }
  return drop_block(p);
}

/* the notes that are taken lie one behind the other */
static int write_packed(const packer *p, MDB_cursor *c, uint64_t taken) {
  MDB_val key = p->b.notes.lo.key, data;
  int rc = taken > 0 ? mdb_cursor_get(c, &key, &data, MDB_SET_RANGE) : MDB_SUCCESS;
  while (taken > 0 && rc == MDB_SUCCESS) {
    rc = mdb_cursor_del(c, 0);
    if (--taken > 0 && rc == MDB_SUCCESS) rc = mdb_cursor_get(c, &key, &data, MDB_NEXT);
  }
  return rc ? rc : write_changes(p, c);
}

/* What is noted of one block goes into it. */
static int pack_one(packer *p, state *s, MDB_txn *txn, MDB_dbi table) {
  blocks *b = &p->b;
  MDB_cursor *c;
  uint64_t come = 0;
  int rc = find_turn(p, s, txn, table);
  if (!rc) rc = all_rows(b);
  if (rc) return rc;
  const uint64_t taken = b->passed;
  const int is_small = b->count < SMALL && b->begins.mv_size > 0 && b->block.key.mv_data;
  p->bytes.size = p->changes.size = 0;
  if (b->count == 0 || (b->moved && is_small)) {
    slot *values = malloc((size_t)p->fields * b->count * sizeof(slot) + 1);
    come = b->count;
    rc = values ? give_up(p, values) : ENOMEM;
    free(values);
  } else rc = b->moved ? make_blocks(p) : change_values(p);
  if (rc) return rc;
  go_on_at(s, !is_through(b) ? key_in(&b->note) : b->block.key.mv_data ? key_in(&b->block) : no_key);
  s->notes += come - taken;
  /* once something is written, what was read may lie nowhere any more */
  burrow_make_room(txn, p->bytes.size);
  if ((rc = mdb_cursor_open(txn, table, &c))) return rc;
  rc = write_packed(p, c, taken);
  mdb_cursor_close(c);
  return rc;
}

/* a call takes some milliseconds */
enum { PACKED_AT_ONCE = 32 };

static int pack_some(packer *p, state *s, MDB_txn *txn, MDB_dbi table, uint64_t enough) {
  int rc = read_state(s, txn, table, p->asking, p->fields), some = 0;
  for (; !rc && s->notes > enough && some < PACKED_AT_ONCE; some++) rc = pack_one(p, s, txn, table);
  return rc || some == 0 ? rc : write_state(s, txn, table, p->asking, p->fields);
}

/* ---- made of documents ----------------------------------------------------------------------------------------------------------- */

typedef struct {
  uint32_t fields;
  arena *all;
  gathering *gathering;
  slot *line;   /* the values of one document, */
  buffer note;  /* and what is noted of them */
  packer *made; /* some blocks that are not written yet, */
  uint8_t last[LONGEST_ID]; /* and the key of the last document in them */
  size_t last_size;
  int has_put;  /* some of them */
} writer;

#define Writer_val(v) (*(writer **)Data_custom_val(v))

static void remember_last(writer *w, MDB_val key) { memcpy(w->last, key.mv_data, w->last_size = key.mv_size); }

/* The next documents as one block. There is nothing more to come if they are not as many. */
static int make_block(writer *w, walk *documents, int is_first, int *over) {
  packer *p = w->made;
  blocks *b = &p->b;
  size_t size = 0;
  batch now;
  b->count = b->n_runs = 0;
  while (b->count < FULL && size < LARGE) {
    entry *e = &p->said[b->count];
    const int rc = next_entry(documents, e);
    if (rc) return rc;
    if (!e->key.mv_data) { *over = 1; break; }
    if (e->key.mv_size > LONGEST_ID) return MDB_CORRUPTED;
    p->items[b->count] = (item){ e->key, e->data, 1 };
    size += e->data.mv_size;
    add_run(b, noted_as((int32_t)b->count), 1);
  }
  if (b->count == 0) return MDB_SUCCESS;
  const MDB_val begins = is_first ? no_key : p->said[0].key;
  if (!gather_rows(w->gathering, p->items, b->count, &now)) return ENOMEM;
  for (uint32_t i = 0; i < w->fields; i++) {
    for (uint32_t row = 0; row < b->count; row++) p->line[row] = kept(now.fields[i].slots[row]);
    if (!change_column(p, i, begins, b->count, 0)) return ENOMEM;
  }
  remember_last(w, p->said[b->count - 1].key);
  return change_keys(p, all_of(b), begins) ? MDB_SUCCESS : ENOMEM;
}

static int make_some(writer *w, MDB_txn *txn, MDB_dbi documents, MDB_val from, uint32_t most, int *over) {
  walk way;
  if (!w->made && !(w->made = packer_of(w->fields))) return ENOMEM;
  w->made->bytes.size = w->made->changes.size = 0;
  memset(w->made->asking, 0, w->fields * sizeof(uint64_t));
  int rc = walk_start(&way, txn, documents, from, (MDB_val){ 0, NULL }, 0);
  for (uint32_t i = 0; i < most && !rc && !*over; i++) rc = make_block(w, &way, i == 0 && from.mv_size == 0, over);
  return rc;
}

/* Not if there were others before its first ones. */
static int put_made(writer *w, packer *p, MDB_txn *txn, MDB_dbi table, int *is_put) {
  state s;
  MDB_cursor *c;
  int rc = read_state(&s, txn, table, p->asking, p->fields);
  if (rc) return rc;
  *is_put = w->has_put |= !s.is_there;
  if (!*is_put || (rc = mdb_cursor_open(txn, table, &c))) return rc;
  rc = write_changes(p, c);
  mdb_cursor_close(c);
  return rc ? rc : write_state(&s, txn, table, p->asking, p->fields);
}

/* ---- for OCaml --------------------------------------------------------------------------------------------------------------------- */

static void finalize(value v) {
  writer *w = Writer_val(v);
  if (!w) return;
  forget_packer(w->made);
  forget(w->all);
  free(w->note.at);
  free(w);
}

static struct custom_operations operations = {
  "burrow.blocks", finalize, custom_compare_default, custom_hash_default, custom_serialize_default, custom_deserialize_default,
  custom_compare_ext_default, custom_fixed_length_default };

/* of an array of paths */
value burrow_blocks_make(value paths) {
  CAMLparam1(paths);
  CAMLlocal1(v);
  v = caml_alloc_custom(&operations, sizeof(writer *), 0, 1);
  Writer_val(v) = NULL;
  writer *w = calloc(1, sizeof(writer));
  if (!w) caml_raise_out_of_memory();
  Writer_val(v) = w;
  w->fields = (uint32_t)Wosize_val(paths);
  const value own = outside(paths, 0, 0, &w->all);
  w->line = allot(&w->all, w->fields * sizeof(slot) + 1);
  if (!own || !w->line || !(w->gathering = gathering_of(own, 0, &w->all))) caml_raise_out_of_memory();
  CAMLreturn(v);
}

/* what is noted of this document */
static value note_of(writer *w, MDB_val document) {
  const item it = { { 0, NULL }, document, 1 };
  batch b;
  int all = gather_rows(w->gathering, &it, 1, &b);
  for (uint32_t i = 0; i < w->fields && all; i++) w->line[i] = kept(b.fields[i].slots[0]);
  w->note.size = 0;
  if (!all || !put_note(&w->note, w->line, 1, w->fields)) caml_raise_out_of_memory();
  return caml_alloc_initialized_string(w->note.size, (const char *)w->note.at);
}

value burrow_blocks_note(value v, value document) { return note_of(Writer_val(v), (MDB_val){ string_size(document), (void *)String_val(document) }); }
value burrow_blocks_note_of(value v, value found) { return note_of(Writer_val(v), item_of(found).document); }

value burrow_blocks_notes(value txn, value table) {
  state s;
  check(read_state(&s, (MDB_txn *)Nativeint_val(txn), Int_val(table), NULL, 0));
  return Val_long(s.notes);
}

value burrow_blocks_asking(value txn, value table, value of_fields) {
  const uint32_t fields = (uint32_t)Long_val(of_fields);
  state s;
  uint64_t *asking = calloc(fields + 1, sizeof(uint64_t));
  if (!asking) caml_raise_out_of_memory();
  const int rc = read_state(&s, (MDB_txn *)Nativeint_val(txn), Int_val(table), asking, fields);
  value all = Atom(0);
  if (!rc && fields > 0) {
    all = caml_alloc(fields, 0);
    for (uint32_t i = 0; i < fields; i++) Field(all, i) = Val_long(asking[i]);
  }
  free(asking);
  check(rc);
  return all;
}

/* Whether there are still more notes than so many. */
value burrow_blocks_pack(value v, value txn, value table, value most) {
  CAMLparam1(v);
  const uint32_t fields = Writer_val(v)->fields;
  MDB_txn *t = (MDB_txn *)Nativeint_val(txn);
  const MDB_dbi dbi = Int_val(table);
  const uint64_t enough = (uint64_t)Long_val(most);
  state s;
  caml_enter_blocking_section();
  packer *p = packer_of(fields);
  const int rc = p ? BURROW_WATCHED(t, pack_some(p, &s, t, dbi, enough)) : ENOMEM;
  forget_packer(p);
  caml_leave_blocking_section();
  check(rc);
  CAMLreturn(Val_bool(s.notes > enough));
}

/* Makes some blocks of the documents from this key on. Whether these were the last. */
value burrow_blocks_gather(value v, value txn, value documents, value from) {
  CAMLparam1(v);
  writer *w = Writer_val(v);
  MDB_txn *t = (MDB_txn *)Nativeint_val(txn);
  const MDB_dbi dbi = Int_val(documents);
  uint8_t first[LONGEST_ID + 1];
  const size_t size = string_size(from);
  int over = 0;
  if (size > sizeof first) caml_invalid_argument("Blocks.gather");
  memcpy(first, String_val(from), size);
  caml_enter_blocking_section();
  const int rc = make_some(w, t, dbi, (MDB_val){ size, first }, 4, &over);
  caml_leave_blocking_section();
  check(rc);
  CAMLreturn(Val_bool(over));
}

value burrow_blocks_last(value v) { return caml_alloc_initialized_string(Writer_val(v)->last_size, (const char *)Writer_val(v)->last); }

value burrow_blocks_put(value v, value txn, value table) {
  CAMLparam1(v);
  writer *w = Writer_val(v);
  packer *p = w->made;
  MDB_txn *t = (MDB_txn *)Nativeint_val(txn);
  const MDB_dbi dbi = Int_val(table);
  int is_put = 1;
  if (!p) CAMLreturn(Val_true);
  w->made = NULL;
  caml_enter_blocking_section();
  burrow_make_room(t, p->bytes.size);
  const int rc = BURROW_WATCHED(t, put_made(w, p, t, dbi, &is_put));
  forget_packer(p);
  caml_leave_blocking_section();
  check(rc);
  CAMLreturn(Val_bool(is_put));
}

/* ---- whether it is right --------------------------------------------------------------------------------------------------------------------- */

/* So many documents have no row, rows no document, and rows other values than their document; and the first of those is this one. */
typedef struct { uint64_t missing, extra, wrong, notes; uint8_t first[LONGEST_ID]; size_t first_size; } findings;

static void find_fault(findings *f, uint64_t *what, MDB_val key) {
  const int is_first = f->missing + f->extra + f->wrong == 0 || compare_text(key.mv_data, key.mv_size, f->first, f->first_size) < 0;
  if (is_first && key.mv_size <= LONGEST_ID) memcpy(f->first, key.mv_data, f->first_size = key.mv_size);
  ++*what;
}

/* The next rows, whose documents are the next ones of this way. */
static int check_rows(writer *w, packer *p, walk *way, entry *document, findings *f) {
  blocks *b = &p->b;
  uint64_t wrong[WORDS] = { 0 };
  uint8_t room[LONGEST_ID];
  uint32_t n = 0;
  batch now;
  int rc = next_rows(b, ROWS);
  if (!rc) rc = need_keys(b);
  for (uint32_t row = 0; row < b->count && !rc; row++) {
    const MDB_val key = key_of_row(b, row, room);
    int order = 1;
    while (document->key.mv_data && (order = compare_text(document->key.mv_data, document->key.mv_size, key.mv_data, key.mv_size)) < 0) {
      find_fault(f, &f->missing, document->key);
      if ((rc = next_entry(way, document))) return rc;
    }
    if (!document->key.mv_data || order > 0) { find_fault(f, &f->extra, key); continue; }
    p->items[n] = (item){ document->key, document->data, 1 };
    p->ends[n++] = row;
    rc = next_entry(way, document);
  }
  if (rc || n == 0) return rc;
  if (!gather_rows(w->gathering, p->items, n, &now)) return ENOMEM;
  for (uint32_t field = 0, some; field < p->fields; field += some) {
    some = group_from(p, field);
    if ((rc = read_columns(b, all_of(b), p->each, some))) return rc;
    for (const column *c = p->columns; c < p->columns + some; c++)
      for (uint32_t i = 0; i < n; i++) {
        const slot is = slot_at(&c->now, p->ends[i]), wanted = kept(now.fields[c->number].slots[i]);
        if (!is_equal(&is, &wanted)) set_bit(wrong, i);
      }
  }
  for_each_row(i, wrong, n) find_fault(f, &f->wrong, p->items[i].key);
  return MDB_SUCCESS;
}

/* The block that begins with this key, or the first one, and the documents there. [over] if it is the last. */
static int check_block(writer *w, packer *p, MDB_txn *txn, MDB_dbi table, MDB_dbi documents, MDB_val from, findings *f, int *over) {
  blocks *b = &p->b;
  walk way;
  entry document;
  int rc = start_blocks(b, txn, table, from.mv_size ? &from : NULL, NULL);
  if (!rc && (rc = next_block(b)) == MDB_NOTFOUND) rc = MDB_SUCCESS;
  if (rc) return rc;
  const MDB_val until = b->block.key.mv_data ? key_in(&b->block) : (MDB_val){ 0, NULL };
  if (!(rc = walk_start(&way, txn, documents, from, until, 0))) rc = next_entry(&way, &document);
  while (!rc && !is_through(b)) rc = check_rows(w, p, &way, &document, f);
  for (; !rc && document.key.mv_data; rc = next_entry(&way, &document)) find_fault(f, &f->missing, document.key);
  f->notes += b->passed;
  *over = !until.mv_data;
  if (!*over) remember_last(w, until);
  return rc;
}

/* The findings of the next block, and whether there are others from [last] on. */
value burrow_blocks_check(value v, value txn, value table, value documents, value from) {
  CAMLparam1(v);
  CAMLlocal2(found, first);
  writer *w = Writer_val(v);
  MDB_txn *t = (MDB_txn *)Nativeint_val(txn);
  const MDB_dbi dbi = Int_val(table), all = Int_val(documents);
  uint8_t begins[LONGEST_ID];
  const size_t size = string_size(from);
  findings f = { 0 };
  int over = 0;
  if (size > sizeof begins) caml_invalid_argument("Blocks.check");
  memcpy(begins, String_val(from), size);
  caml_enter_blocking_section();
  packer *p = packer_of(w->fields);
  const int rc = p ? check_block(w, p, t, dbi, all, (MDB_val){ size, begins }, &f, &over) : ENOMEM;
  forget_packer(p);
  caml_leave_blocking_section();
  check(rc);
  first = caml_alloc_initialized_string(f.first_size, (const char *)f.first);
  found = caml_alloc_small(6, 0);
  Field(found, 0) = Val_long(f.missing);
  Field(found, 1) = Val_long(f.extra);
  Field(found, 2) = Val_long(f.wrong);
  Field(found, 3) = Val_long(f.notes);
  Field(found, 4) = first;
  Field(found, 5) = Val_bool(over);
  CAMLreturn(found);
}
