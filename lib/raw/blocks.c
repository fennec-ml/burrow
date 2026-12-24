/* Reading an index of columns. See blocks.h. */

#include "blocks.h"

/* ---- the keys of a block ------------------------------------------------------------------------------------------ */

static uint32_t end_of(const keys_in *k, uint32_t row) { return load32(k->ends + 4 * (size_t)row); }

static int read_keys(keys_in *k, MDB_val v) {
  keys_head h;
  memcpy(&h, v.mv_data, sizeof h);
  *k = (keys_in){ h.rows, h.shared, h.size, (bytes)v.mv_data + sizeof h, NULL, NULL };
  size_t left = v.mv_size - sizeof h;
  if (h.shared > LONGEST_ID || h.shared > left) return 0;
  k->rests = k->begin + h.shared;
  left -= h.shared;
  if (h.size) return left == (size_t)k->rows * h.size && h.shared + h.size <= LONGEST_ID;
  if (left < 4 * (size_t)k->rows) return 0;
  k->ends = k->rests;
  k->rests += 4 * (size_t)k->rows;
  left -= 4 * (size_t)k->rows;
  /* None ends before the one in front of it, so with the last one they are all inside. A size below nothing is a very large one. */
  const uint32_t most = LONGEST_ID - h.shared;
  uint32_t wrong = end_of(k, 0) > most || end_of(k, k->rows - 1) > left;
  for (uint32_t row = 1; row < k->rows; row++) wrong |= end_of(k, row) - end_of(k, row - 1) > most;
  return !wrong;
}

static MDB_val rest_of_key(const keys_in *k, uint32_t row) {
  if (k->size) return (MDB_val){ k->size, (void *)(k->rests + (size_t)row * k->size) };
  const uint32_t from = row ? end_of(k, row - 1) : 0;
  return (MDB_val){ end_of(k, row) - from, (void *)(k->rests + from) };
}

/* The first row from this one on whose key is not before that one, and whether it is the same. */
static uint32_t row_with(const keys_in *k, uint32_t row, MDB_val key, int *same) {
  *same = 0;
  const int begun = memcmp(key.mv_data, k->begin, key.mv_size < k->shared ? key.mv_size : k->shared);
  if (begun < 0 || (begun == 0 && key.mv_size < k->shared)) return row;
  if (begun > 0) return k->rows;
  const bytes rest = (bytes)key.mv_data + k->shared;
  const size_t size = key.mv_size - k->shared;
  uint32_t end = k->rows;
  while (row < end) {
    const uint32_t middle = row + (end - row) / 2;
    const MDB_val there = rest_of_key(k, middle);
    const int order = compare_text(there.mv_data, there.mv_size, rest, size);
    if (order == 0) { *same = 1; return middle; }
    if (order < 0) row = middle + 1; else end = middle;
  }
  return row;
}

/* ---- the blocks one after the other --------------------------------------------------------------------------------- */

static const MDB_val nothing_before = { 0, "" };

/* from this key to before that one, among the records of one kind */
static int start_walk(walk *w, entry *first, const blocks *b, char kind, const MDB_val *from, const MDB_val *to, record_key *lo, record_key *hi) {
  const MDB_val begin = record_of(lo, kind, from ? *from : nothing_before), end = record_of(hi, to ? kind : kind + 1, to ? *to : nothing_before);
  const int rc = walk_start(w, b->txn, b->table, begin, end, 0);
  return rc ? rc : next_entry(w, first);
}

int start_blocks(blocks *b, MDB_txn *txn, MDB_dbi table, const MDB_val *from, const MDB_val *to) {
  *b = (blocks){ .txn = txn, .table = table, .runs = b->runs, .said = b->said };
  const int rc = start_walk(&b->blocks, &b->block, b, 'b', from, to, &b->lo[0], &b->hi[0]);
  return rc ? rc : start_walk(&b->notes, &b->note, b, 'n', from, to, &b->lo[1], &b->hi[1]);
}

/* whether the next note is of this block, and not of one that comes later */
static int is_noted(const blocks *b) {
  if (!b->note.key.mv_data) return 0;
  if (!b->block.key.mv_data) return 1;
  const MDB_val note = key_in(&b->note), next = key_in(&b->block);
  return compare_text(note.mv_data, note.mv_size, next.mv_data, next.mv_size) < 0;
}

int next_block(blocks *b) {
  const entry *next = &b->block;
  b->has_keys = 0;
  b->row = b->rows = 0;
  b->begins = nothing_before;
  /* notes before the first block that is written are of one that is not */
  b->is_written = b->turn++ > 0 || !is_noted(b);
  if (!b->is_written) return MDB_SUCCESS;
  if (!next->key.mv_data) return MDB_NOTFOUND;
  keys_head h;
  b->begins = key_in(next);
  b->packed = next->data;
  if (b->begins.mv_size > LONGEST_ID || b->packed.mv_size < sizeof h) return MDB_CORRUPTED;
  memcpy(&h, b->packed.mv_data, sizeof h);
  b->rows = h.rows;
  return h.rows == 0 || h.rows > ROWS ? MDB_CORRUPTED : next_entry(&b->blocks, &b->block);
}

int need_keys(blocks *b) {
  if (b->has_keys || !b->is_written) return MDB_SUCCESS;
  b->has_keys = 1;
  return read_keys(&b->keys, b->packed) ? MDB_SUCCESS : MDB_CORRUPTED;
}

int next_rows(blocks *b, uint32_t most) {
  int some = is_noted(b), rc;
  b->count = b->noted = b->n_runs = 0;
  b->moved = 0;
  b->whole = !some && b->row == 0 && b->rows <= most;
  if (b->whole) {
    b->count = b->row = b->rows;
    return MDB_SUCCESS;
  }
  if ((rc = need_keys(b))) return rc;
  while (b->count < most) {
    uint32_t until = b->rows;
    MDB_val key;
    int same = 0;
    if (some) {
      key = key_in(&b->note);
      if (key.mv_size > LONGEST_ID) return MDB_CORRUPTED;
      if (b->row < until) until = row_with(&b->keys, b->row, key, &same);
    }
    const uint32_t left = most - b->count, rows = until - b->row < left ? until - b->row : left;
    if (rows > 0) add_run(b, (int32_t)b->row, rows);
    b->row += rows;
    if (!some || b->row < until || b->count == most) break;
    const int gone = b->note.data.mv_size == 0;
    b->row += (uint32_t)same;
    b->moved |= same == gone;
    if (!gone) {
      b->said[b->noted] = (entry){ key, b->note.data, 1 };
      add_run(b, noted_as((int32_t)b->noted++), 1);
    }
    b->passed++;
    if ((rc = next_entry(&b->notes, &b->note))) return rc;
    some = is_noted(b);
  }
  return MDB_SUCCESS;
}

int is_through(const blocks *b) { return b->turn == 0 || (b->row == b->rows && !is_noted(b)); }

const run *run_of(const blocks *b, uint32_t row) {
  const run *first = b->runs;
  for (uint32_t n = b->n_runs; n > 1;) {
    const uint32_t half = n / 2;
    if (first[half].row <= row) first += half;
    n -= half;
  }
  return first;
}

MDB_val key_in_run(const blocks *b, const run *r, uint32_t row, uint8_t room[LONGEST_ID]) {
  if (r->from < 0) return b->said[noted_as(r->from)].key;
  const MDB_val rest = rest_of_key(&b->keys, (uint32_t)r->from + (row - r->row));
  memcpy(room, b->keys.begin, b->keys.shared);
  memcpy(room + b->keys.shared, rest.mv_data, rest.mv_size);
  return (MDB_val){ b->keys.shared + rest.mv_size, room };
}

MDB_val key_of_row(const blocks *b, uint32_t row, uint8_t room[LONGEST_ID]) {
  static const run all = { 0, 0 };
  return key_in_run(b, b->whole ? &all : run_of(b, row), row, room);
}

/* ---- notes -------------------------------------------------------------------------------------------------------------- */

/* Behind a byte that says that there is a document, each field that it has: the number of it, the type and the value. */
int put_note(buffer *to, const slot *values, size_t step, uint32_t fields) {
  const uint8_t there = 1;
  if (!put(to, &there, 1)) return 0;
  for (uint32_t i = 0; i < fields; i++) {
    const slot *s = &values[i * step];
    if (s->type == ABSENT) continue;
    uint8_t bytes[8], about[3] = { (uint8_t)i, (uint8_t)(i >> 8), s->type };
    const raw v = as_raw(s, bytes);
    if (!put(to, about, sizeof about) || (s->type != ASK && !put(to, v.at, v.size))) return 0;
  }
  return 1;
}

/* What the notes from this one on say of some fields, whose numbers go up as those in a note do. */
static int read_notes(const blocks *b, uint32_t first, uint32_t notes, column *const *columns, uint32_t n) {
  for (uint32_t k = 0; k < notes; k++) {
    const MDB_val *note = &b->said[first + k].data;
    bytes p = (bytes)note->mv_data + 1, end = (bytes)note->mv_data + note->mv_size;
    uint32_t i = 0;
    while (i < n && p < end) {
      if (end - p < 3) return 0;
      const uint32_t field = p[0] | (uint32_t)p[1] << 8;
      const uint8_t type = p[2];
      uint32_t size = 0;
      p += 3;
      if (type != ASK && !measure(type, p, end, &size)) return 0;
      while (i < n && columns[i]->number < field) columns[i++]->said[k] = (slot){ .type = ABSENT };
      if (i < n && columns[i]->number == field) columns[i++]->said[k] = as_slot((raw){ p, size, type });
      p += size;
    }
    while (i < n) columns[i++]->said[k] = (slot){ .type = ABSENT };
  }
  return 1;
}

/* ---- the values of a field ------------------------------------------------------------------------------------------------ */

static const slot nothing = { .type = ABSENT };

static int read_column(const blocks *b, column *c) {
  if (c->turn == b->turn) return MDB_SUCCESS;
  record_key room;
  entry e = { .key = column_record(&room, c->number, b->begins) };
  const int rc = b->is_written ? find_all(&c->finder, b->txn, b->table, &e, 1) : MDB_SUCCESS;
  if (rc) return rc;
  c->packed = e.data;
  if (!c->packed.mv_data) c->lying = (vector){ .form = SAME, .slots = &nothing };
  else if (!unpack(&c->lying, c->packed, b->rows, &c->at)) return MDB_CORRUPTED;
  c->turn = b->turn;
  return MDB_SUCCESS;
}

/* Rows of a part: so many from this one on, and which one of the block the first of them is, or nothing but what is [said]. */
typedef struct { uint32_t to, rows, from; const slot *said; } piece;

static piece piece_of(const blocks *b, const run *r, part p, const slot *said) {
  const uint32_t first = r->row > p.row ? r->row : p.row, end = end_of_run(b, r), until = p.row + p.rows;
  piece it = { first - p.row, (end < until ? end : until) - first, 0, NULL };
  if (r->from < 0) it.said = &said[(uint32_t)noted_as(r->from) - p.note]; else it.from = (uint32_t)r->from + (first - r->row);
  return it;
}

/* So many bits from there on to here, where none is set yet. */
static void copy_bits(uint64_t *to, uint32_t at, const uint64_t *bits, uint32_t from, uint32_t n) {
  while (n > 0) {
    const uint32_t left = 64 - (at % 64 > from % 64 ? at % 64 : from % 64), some = n < left ? n : left;
    to[at / 64] |= (bits[from / 64] >> from % 64 & (~0ull >> (64 - some))) << at % 64;
    at += some, from += some, n -= some;
  }
}

/* The rows of this part as they are now. Codes stay codes as long as there are enough of them, and numbers stay numbers: what is noted are others among
   them. */
static void mix_in(column *c, const blocks *b, part p) {
  const vector *v = &c->lying;
  room *r = &c->other;
  if (p.notes == p.rows) { c->now = (vector){ .form = SLOTS, .slots = c->said }; return; }
  const run *const first = run_of(b, p.row), *const last = run_of(b, p.row + p.rows - 1);
  const uint32_t codes = v->form == SAME ? 1 : v->form == CODES ? v->count : ROWS;
  if (codes + p.notes <= 256) {
    memcpy(r->slots, v->slots, codes * sizeof(slot));
    if (p.notes > 0) memcpy(r->slots + codes, c->said, p.notes * sizeof(slot));
    for (const run *its = first; its <= last; its++) {
      const piece it = piece_of(b, its, p, c->said);
      if (it.said) r->codes[it.to] = (uint8_t)(codes + (uint32_t)(it.said - c->said));
      else if (v->form == SAME) memset(r->codes + it.to, 0, it.rows);
      else memcpy(r->codes + it.to, v->codes + it.from, it.rows);
    }
    c->now = (vector){ .form = CODES, .count = codes + p.notes, .slots = r->slots, .codes = r->codes };
    return;
  }
  if (v->form < DOUBLES) {
    for (const run *its = first; its <= last; its++) {
      const piece it = piece_of(b, its, p, c->said);
      if (it.said) r->slots[it.to] = *it.said;
      else for (uint32_t i = 0; i < it.rows; i++) r->slots[it.to + i] = slot_at(v, it.from + i);
    }
    c->now = (vector){ .form = SLOTS, .slots = r->slots };
    return;
  }
  const uint64_t *numbers = v->form == DOUBLES ? (const uint64_t *)v->doubles : (const uint64_t *)v->longs;
  memset(r->ints, 0, sizeof r->ints);
  memset(r->others, 0, sizeof r->others);
  for (const run *its = first; its <= last; its++) {
    const piece it = piece_of(b, its, p, c->said);
    if (it.said) {
      r->numbers[it.to] = 0;
      r->slots[it.to] = *it.said;
      set_bit(r->others, it.to);
      continue;
    }
    memcpy(r->numbers + it.to, numbers + it.from, it.rows * sizeof *numbers);
    if (v->ints) copy_bits(r->ints, it.to, v->ints, it.from, it.rows);
    if (!v->others) continue;
    copy_bits(r->others, it.to, v->others, it.from, it.rows);
    for (uint32_t i = 0; i < it.rows; i++) if (has_bit(v->others, it.from + i)) r->slots[it.to + i] = v->slots[it.from + i];
  }
  c->now = (vector){ .form = v->form, .type = v->type, .slots = r->slots, .ints = v->ints ? r->ints : NULL, .others = r->others };
  if (v->form == DOUBLES) c->now.doubles = (const double *)r->numbers; else c->now.longs = (const int64_t *)r->numbers;
}

int read_columns(const blocks *b, part p, column *const *columns, uint32_t n) {
  if (p.notes > 0 && !read_notes(b, p.note, p.notes, columns, n)) return MDB_CORRUPTED;
  for (uint32_t i = 0; i < n; i++) {
    column *c = columns[i];
    const int rc = read_column(b, c);
    if (rc) return rc;
    if (b->whole) c->now = c->lying; else mix_in(c, b, p);
  }
  return MDB_SUCCESS;
}
