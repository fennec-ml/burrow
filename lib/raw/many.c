#include "many.h"

#include <errno.h>
#include <pthread.h>
#include <time.h>

#include "disk.h"
#include "helpers.h"

/* PARTS of groups, and [A_WHILE] of the caller, in nanoseconds: no more, since other domains wait for it when they collect. So many pieces are cut before
   anybody begins them, for their leaves can be on their way from the disk meanwhile. */
enum { PART_BITS = 4, PARTS = 1 << PART_BITS, A_WHILE = 250 * 1000, AHEAD = 8 };

/* Those rows of a batch that are grouped, with all that the groups need of them: the rows of the first part, those of the next one and so on, each in their
   order. */
typedef struct sheaf sheaf;
struct sheaf {
  sheaf *next;
  uint64_t first;             /* where the first one was, among all, */
  uint16_t *places;           /* and how far behind it each is */
  uint16_t begins[PARTS + 1]; /* those of each part */
  uint32_t rows;
  int is_one;                 /* all have the same key, which only the first one has here */
  uint64_t *hashes;
  slot *keys, *values;        /* of one field after the other, */
  slot *decimals;             /* and of the fields that are keys, if a key can be a decimal, or NULL */
  uint8_t *passing;           /* whether what the values point to goes with the piece */
};

/* What one piece after the other is read with. */
typedef struct reader reader;
struct reader { reader *next; scan *scan; portion portion; arena *all; };

/* VACANT: there is room for one. NEW: it is cut. LEFT: somebody has begun it, and anyone can go on. ASKING: only OCaml can. READY: all its rows are bound. */
enum state { VACANT, NEW, LEFT, READING, ASKING, READY };

typedef struct {
  uint64_t number;
  slice slice;
  enum state state;
  enum next todo; /* what bring_on has said */
  int rc;
  reader *reader; /* until it is READY */
  arena *bound;   /* the sheaves, and what was made for them */
  sheaf *sheaves, **end;
  uint64_t rows;
  uint32_t wanted; /* so many parts have not taken what is theirs */
} piece;

typedef struct {
  arena *kept;     /* what its groups keep */
  vector *fields;  /* what is in its hands now, */
  sheaf *sheaf;    /* of this one */
  uint64_t next;   /* the piece from which it takes next */
  int is_begun, is_busy, asks;
} part;

/* what OCaml is asked or told, and about which of the two */
typedef struct { enum next todo; int rc; piece *piece; part *part; } question;

struct many {
  work work;
  const inquiry *asked;
  scan *of;
  MDB_txn *txn;
  fold *folds;     /* those of the groups, whose fields are numbered as the values in a sheaf */
  int *by;
  int *values;     /* and the fields that these are of, or WHOLE */
  uint32_t n_values, n_folds, n_threads, n_pieces;
  arena *all;
  size_t *through; /* so many rows have got through each gate, and before these so many have come: for one level after the other, from the last one on */
  size_t opened;   /* and so many buckets of a time series were opened */
  groups *groups[PARTS];
  _Atomic int is_over;
  pthread_mutex_t mutex;   /* over all that follows */
  pthread_cond_t is_more, is_for_caller; /* who has nothing to do waits for one of them */
  uint32_t asleep, woken;  /* so many of those that help wait, and so many are woken and not there yet */
  int is_caller_asleep;
  cuts cuts;
  reader *readers;         /* that are free */
  piece *pieces;           /* a piece is at its number, and again at that place when the one before it there is done with */
  uint64_t cut, begun, ready, last; /* so many are cut, begun, and ready without a gap; and there are so many, once that is known */
  uint64_t expected;       /* the leaves of so many are on their way, if they are far */
  uint32_t left, asking;   /* so many are LEFT, and ASKING */
  part parts[PARTS];
  int rc, is_too_large;    /* what went wrong, and whether one group has gathered too much */
  int64_t held;            /* bytes that others have taken, see held.h */
  question question;
};

static piece *piece_at(const many *m, uint64_t number) { return &m->pieces[number % m->n_pieces]; }

/* ---- reading a piece ------------------------------------------------------------------------------------------ */

static inline uint32_t part_of(uint64_t hash) { return (uint32_t)(hash >> (64 - PART_BITS)); }

/* Where each row of the batch goes: to the others of its part. */
static void sort_rows(sheaf *s, const uint64_t *hashes, const uint64_t *rows, uint32_t n, uint16_t *to) {
  uint16_t next[PARTS] = { 0 }, at = 0;
  for_each_row(row, rows, n) next[part_of(hashes[row])]++;
  for (int i = 0; i < PARTS; i++) {
    s->begins[i] = at;
    at += next[i];
    next[i] = s->begins[i];
  }
  s->begins[PARTS] = at;
  for_each_row(row, rows, n) to[row] = next[part_of(hashes[row])]++;
}

static void bind_field(slot *column, const batch *b, const vector *v, const uint64_t *rows, const uint16_t *to) {
  if (!v) for_each_row(row, rows, b->rows) column[to[row]] = as_slot(document(&b->documents[row]));
  else if (v->form == SLOTS) for_each_row(row, rows, b->rows) column[to[row]] = v->slots[row];
  else for_each_row(row, rows, b->rows) column[to[row]] = slot_at(v, row);
}

/* Written keys lie where the next ones will be written, and so they are copied. 1 if one was a decimal, and is so short that it does not say so; -1 without
   memory. */
static int bind_keys(piece *p, sheaf *s, const uint64_t *rows, const uint16_t *to) {
  const keys *k = &p->reader->portion.keys;
  const uint8_t *written = k->written.size > 0 ? keep(&p->bound, k->written.at, k->written.size) : NULL;
  int were_decimals = 0;
  if (k->written.size > 0 && !written) return -1;
  for (uint32_t f = 0; f < k->n_by; f++)
    for_each_row(row, rows, p->reader->portion.ready->rows) {
      slot *key = &s->keys[(size_t)f * s->rows + to[row]];
      *key = *key_of(k, f, row);
      if (key->type == WRITTEN) key->at = written + (key->at - k->written.at);
      were_decimals |= is_short(key->type) && key->names == DECIMAL;
    }
  return were_decimals;
}

/* The rows of the portion that are to be grouped now. False without memory. */
static int bind_rows(const many *m, piece *p) {
  const portion *from = &p->reader->portion;
  const batch *b = from->ready;
  const uint32_t n = count_bits(from->rows, b->rows), n_by = m->asked->n_by;
  const size_t columns = n_by + m->n_values;
  uint16_t to[ROWS];
  uint64_t first[WORDS] = { 0 };
  sheaf *s = allot(&p->bound, sizeof(sheaf));
  uint8_t *at = allot(&p->bound, n * (sizeof(uint64_t) + columns * sizeof(slot) + sizeof(uint16_t)) + columns);
  if (!s || !at) return 0;
  *s = (sheaf){ .first = p->number << 32 | p->rows, .rows = n, .is_one = from->keys.is_one, .hashes = (uint64_t *)at };
  s->keys = (slot *)(s->hashes + n);
  s->values = s->keys + (size_t)n_by * n;
  s->places = (uint16_t *)(s->values + (size_t)m->n_values * n);
  s->passing = (uint8_t *)(s->places + n);
  p->rows += n;
  const uint64_t *with_keys = from->rows;
  if (s->is_one) {
    const uint32_t one = first_of(from->rows, b->rows), its = part_of(from->keys.hashes[one]);
    uint16_t next = 0;
    for (uint32_t i = 0; i <= PARTS; i++) s->begins[i] = i > its ? (uint16_t)n : 0;
    for_each_row(row, from->rows, b->rows) to[row] = next++;
    set_bit(first, one);
    with_keys = first;
  } else sort_rows(s, from->keys.hashes, from->rows, b->rows, to);
  for_each_row(row, with_keys, b->rows) s->hashes[to[row]] = from->keys.hashes[row];
  uint16_t place = 0;
  for_each_row(row, from->rows, b->rows) s->places[to[row]] = place++;
  for (uint32_t i = 0; i < m->n_values; i++) {
    const vector *v = m->values[i] == WHOLE ? NULL : &b->fields[m->values[i]];
    bind_field(s->values + (size_t)i * n, b, v, from->rows, to);
    s->passing[i] = v ? (uint8_t)goes_by(b, v) : (uint8_t)b->passing;
  }
  for (uint32_t f = 0; f < n_by; f++) s->passing[m->n_values + f] = (uint8_t)goes_by(b, &b->fields[m->asked->by[f]]);
  const int were_decimals = bind_keys(p, s, with_keys, to);
  if (were_decimals < 0 || (were_decimals && !(s->decimals = allot(&p->bound, (size_t)n_by * n * sizeof(slot))))) return 0;
  for (uint32_t f = 0; were_decimals && f < n_by; f++) bind_field(s->decimals + (size_t)f * n, b, &b->fields[m->asked->by[f]], with_keys, to);
  *p->end = s;
  p->end = &s->next;
  return 1;
}

static int begin_piece(const many *m, piece *p) {
  reader *r = p->reader;
  forget(p->bound);
  p->bound = NULL;
  p->sheaves = NULL;
  p->end = &p->sheaves;
  p->rows = 0;
  if (!r->all && !begin_portion(&r->portion, m->asked, &r->all)) return ENOMEM;
  documents *of = documents_of(&r->portion);
  of->scan = r->scan;
  read_from(&r->portion, &of->source, &p->bound);
  return MDB_SUCCESS;
}

static inline int is_time(const many *m, uint64_t until) {
  return !atomic_load_explicit(&m->is_over, memory_order_relaxed) && (until == UINT64_MAX || burrow_disk_clock() < until);
}

/* Until all of it is bound, or only OCaml can go on, or the time is over. */
static void read_piece(const many *m, piece *p, int is_new, uint64_t until) {
  p->todo = MORE;
  p->rc = is_new ? begin_piece(m, p) : MDB_SUCCESS;
  while (p->rc == MDB_SUCCESS && p->todo == MORE && is_time(m, until))
    for (size_t steps = 0; p->rc == MDB_SUCCESS && (p->todo = bring_on(&p->reader->portion, 0, &steps, &p->rc)) == TO_GROUP;) {
      if (!bind_rows(m, p)) p->rc = ENOMEM;
      rows_are_grouped(&p->reader->portion);
    }
}

/* ---- taking the rows of a part ---------------------------------------------------------------------------------- */

static enum outcome take_sheaf(const many *m, uint32_t number, part *q, const sheaf *s) {
  const uint32_t from = s->begins[number], n = s->begins[number + 1] - from, n_by = m->asked->n_by;
  uint64_t rows[WORDS];
  if (n == 0) return DONE;
  for (uint32_t i = 0; i < m->n_values; i++)
    q->fields[i] = (vector){ .form = SLOTS, .passing = s->passing[i], .slots = s->values + (size_t)i * s->rows + from };
  for (uint32_t i = m->n_values, f = 0; f < n_by; i++, f++)
    q->fields[i] = (vector){ .form = SLOTS, .passing = s->passing[i], .slots = s->decimals ? s->decimals + (size_t)f * s->rows + from : NULL };
  const batch b = { .rows = n, .first = s->first, .places = s->places + from, .fields = q->fields };
  const keys made = { .by = m->by, .n_by = n_by, .is_one = s->is_one, .room = s->rows, .hashes = s->hashes + from, .slots = s->keys + from };
  set_all(rows, n);
  return group_rows(m->groups[number], &b, &made, rows, 1, 0);
}

/* All that a piece has for the part. If it is not DONE, the same call goes on. */
static enum outcome take_piece(const many *m, uint32_t number, part *q, const piece *p) {
  if (!q->is_begun) q->sheaf = p->sheaves;
  q->is_begun = 1;
  for (; q->sheaf; q->sheaf = q->sheaf->next) {
    const enum outcome o = take_sheaf(m, number, q, q->sheaf);
    if (o != DONE) return o;
  }
  q->is_begun = 0;
  return DONE;
}

/* ---- what is to be done next ------------------------------------------------------------------------------------------

   All of this is called by who has the mutex, and gives it back while there is work. */

/* The part that has the most to take, and that nobody is at. */
static uint32_t fullest(const many *m, uint64_t *most) {
  uint32_t found = 0;
  *most = 0;
  for (uint32_t i = 0; i < PARTS; i++) {
    const part *q = &m->parts[i];
    if (q->is_busy || q->asks || m->ready - q->next <= *most) continue;
    *most = m->ready - q->next;
    found = i;
  }
  return found;
}

static void set_state(many *m, piece *p, enum state to) {
  m->left += (uint32_t)(to == LEFT) - (uint32_t)(p->state == LEFT);
  m->asking += (uint32_t)(to == ASKING) - (uint32_t)(p->state == ASKING);
  p->state = to;
}

static int is_done(const many *m) {
  if (m->cut < m->last || m->ready != m->last) return 0;
  for (int i = 0; i < PARTS; i++) if (m->parts[i].next != m->last) return 0;
  return 1;
}

/* What is told and not asked. */
static int is_mistake(const piece *p) { return p->rc != MDB_SUCCESS || p->todo == TOO_MUCH_FOR_ONE || p->todo == WRONG; }

/* The first one that asks. A mistake is told only when all before it is read, for one thread alone would have come to that first. */
static piece *asking_piece(const many *m) {
  if (m->asking == 0) return NULL;
  for (uint64_t n = m->ready; n < m->cut; n++) {
    piece *p = piece_at(m, n);
    if (p->state == ASKING && (n == m->ready || !is_mistake(p))) return p;
  }
  return NULL;
}

static part *asking_part(many *m) {
  for (int i = 0; i < PARTS; i++) if (m->parts[i].asks) return &m->parts[i];
  return NULL;
}

/* MORE if there is none */
static question question_for_ocaml(many *m) {
  if (m->rc) return (question){ .todo = MORE, .rc = m->rc };
  if (m->is_too_large) return (question){ .todo = TOO_MUCH_IN_ONE };
  if (is_done(m)) return (question){ .todo = AT_END };
  piece *p = asking_piece(m);
  if (p) return (question){ .todo = p->todo, .rc = p->rc, .piece = p };
  part *q = asking_part(m);
  return (question){ .todo = q ? UNWRITTEN : MORE, .part = q };
}

/* As long as many wait for OCaml, one more would only wait as well. */
static int is_one_to_begin(const many *m) {
  return m->asking < m->n_threads && m->begun < m->last && piece_at(m, m->begun)->state == (m->begun < m->cut ? NEW : VACANT);
}

/* A batch or two are not worth it. So while OCaml has others to answer for, those that it has answered for wait until they are some, and the few rows that
   there are for a part until who has read them takes them, unless there is nothing else to come. */
static int is_worth_waking_one(const many *m) {
  const uint32_t some = m->n_threads / 2;
  uint64_t most;
  if (m->left > (m->asking > 0 ? some : 0) || is_one_to_begin(m)) return 1;
  fullest(m, &most);
  return most > (m->ready == m->last ? 0 : some);
}

static int is_caller_wanted(many *m) {
  if (!m->is_caller_asleep) return 0;
  const question q = question_for_ocaml(m);
  return q.todo != MORE || q.rc || (m->asleep == 0 && is_worth_waking_one(m));
}

/* Whoever begins something, or leaves, gives the mutex back, and wakes one more if there is more to do, who does the same then. To wake all of them would be
   much work for nothing where there is little to do, as while OCaml is asked about most rows. They are woken last, since they want the mutex at once. */
static void leave_the_table(many *m) {
  const int calls = is_caller_wanted(m), wakes = m->asleep > 0 && m->woken == 0 && is_worth_waking_one(m);
  if (calls) m->is_caller_asleep = 0;
  if (wakes) { m->asleep--; m->woken++; }
  pthread_mutex_unlock(&m->mutex);
  if (calls) pthread_cond_signal(&m->is_for_caller);
  if (wakes) pthread_cond_signal(&m->is_more);
}

static void take_rows(many *m, uint32_t number, uint64_t until) {
  part *q = &m->parts[number];
  const uint64_t end = m->ready;
  uint64_t next = q->next;
  enum outcome o = DONE;
  q->is_busy = 1;
  leave_the_table(m);
  while (next < end && (o == DONE || o == PAUSE) && is_time(m, until)) if ((o = take_piece(m, number, q, piece_at(m, next))) == DONE) next++;
  pthread_mutex_lock(&m->mutex);
  for (; q->next < next; q->next++) {
    piece *p = piece_at(m, q->next);
    if (--p->wanted == 0) set_state(m, p, VACANT);
  }
  q->is_busy = 0;
  q->asks = o == ASKS;
  if (o == NO_MEMORY) m->rc = ENOMEM;
  if (o == TOO_LARGE) m->is_too_large = 1;
}

static reader *reader_for(many *m) {
  reader *r = m->readers;
  if (r) { m->readers = r->next; return r; }
  if (!(r = calloc(1, sizeof(reader)))) return NULL;
  if ((r->scan = scan_of_pieces(m->of, GATHERED))) return r;
  free(r);
  return NULL;
}

static void put_back(many *m, piece *p) {
  p->reader->next = m->readers;
  m->readers = p->reader;
  p->reader = NULL;
}

/* The pages of this piece and of those that come after it, as far as nobody has asked for them. */
static uint32_t pages_to_expect(many *m, const piece *p, twig *of) {
  uint32_t n = 0;
  if (!leaves_are_far(m->txn)) return 0;
  if (m->expected < p->number) m->expected = p->number;
  for (; m->expected < m->cut; m->expected++) {
    const twig *lies = piece_at(m, m->expected)->slice.lies;
    of[n++] = lies[0];
    of[n++] = lies[1];
  }
  return n;
}

static void go_on_reading(many *m, piece *p, uint64_t until) {
  const int is_new = p->state == NEW;
  twig soon[2 * (AHEAD + 1)];
  const uint32_t n = is_new ? pages_to_expect(m, p, soon) : 0;
  set_state(m, p, READING);
  leave_the_table(m);
  if (n > 0) expect_twigs(m->txn, soon, n);
  read_piece(m, p, is_new, until);
  pthread_mutex_lock(&m->mutex);
  if (p->number >= m->last) set_state(m, p, VACANT);
  else if (p->rc != MDB_SUCCESS) set_state(m, p, ASKING);
  else set_state(m, p, p->todo == AT_END ? READY : p->todo == MORE ? LEFT : ASKING);
  if (p->state == READY) put_back(m, p);
  while (m->ready < m->cut && piece_at(m, m->ready)->state == READY) m->ready++;
}

/* Some more, if there is room. What goes wrong comes in its place, like all that one thread alone would have come to. */
static void cut_some(many *m) {
  for (piece *p; m->cut <= m->begun + AHEAD && m->cut < m->last && (p = piece_at(m, m->cut))->state == VACANT;) {
    p->rc = next_slice(&m->cuts, &p->slice);
    if (p->rc != MDB_SUCCESS) m->last = m->cut + (p->rc != MDB_NOTFOUND);
    if (p->rc == MDB_NOTFOUND) return;
    p->number = m->cut++;
    p->wanted = PARTS;
    set_state(m, p, p->rc == MDB_SUCCESS ? NEW : ASKING);
  }
}

/* One that somebody has left, or the next one. NULL if there is none now. */
static piece *piece_to_read(many *m) {
  if (m->left > 0) for (uint64_t n = m->ready; n < m->begun; n++) if (piece_at(m, n)->state == LEFT) return piece_at(m, n);
  if (!is_one_to_begin(m)) return NULL;
  cut_some(m);
  piece *p = piece_at(m, m->begun);
  if (m->begun == m->cut || p->state != NEW) return NULL;
  if (!(p->reader = reader_for(m))) { m->rc = ENOMEM; return NULL; }
  begin_slice(p->reader->scan, &p->slice);
  m->begun++;
  return p;
}

/* So many pieces are worth the way to a part, as long as there is something to read. False if there is nothing to do for now. */
static int do_something(many *m, uint64_t until) {
  uint64_t most;
  const uint32_t number = fullest(m, &most);
  piece *p = most >= m->n_threads ? NULL : piece_to_read(m);
  if (p) go_on_reading(m, p, until);
  else if (most > 0) take_rows(m, number, until);
  else return 0;
  return 1;
}

/* ---- the threads ----------------------------------------------------------------------------------------------------- */

static int help(work *w) {
  many *m = (many *)w;
  pthread_mutex_lock(&m->mutex);
  while (!m->is_over && !is_done(m) && !are_too_many(w)) {
    const int did = do_something(m, UINT64_MAX);
    m->held += burrow_held;
    burrow_held = 0;
    if (did) continue;
    if (is_caller_wanted(m)) {
      m->is_caller_asleep = 0;
      pthread_cond_signal(&m->is_for_caller);
    }
    m->asleep++;
    pthread_cond_wait(&m->is_more, &m->mutex);
    if (m->woken > 0) m->woken--; else m->asleep--;
  }
  const int is_over = m->is_over || is_done(m);
  if (is_over) pthread_cond_broadcast(&m->is_more);
  leave_the_table(m);
  return !is_over;
}

static void wait_until(many *m, uint64_t until) {
  const uint64_t now = burrow_disk_clock();
  struct timespec t;
  if (now >= until) return;
  clock_gettime(CLOCK_REALTIME, &t);
  const uint64_t at = (uint64_t)t.tv_nsec + (until - now);
  t.tv_sec += (time_t)(at / 1000000000);
  t.tv_nsec = (long)(at % 1000000000);
  m->is_caller_asleep = 1;
  pthread_cond_timedwait(&m->is_for_caller, &m->mutex, &t);
  m->is_caller_asleep = 0;
}

/* Nobody looks any more at what comes after a mistake. So there is one at most, and that is the first of all that OCaml has come to. */
static void is_answered(many *m) {
  piece *p = m->question.piece;
  if (p) set_state(m, p, LEFT);
  if (p && is_wrong_somewhere(&p->reader->portion)) {
    m->last = p->number + 1;
    for (uint64_t n = m->last; n < m->begun; n++) if (piece_at(m, n)->state != READING) set_state(m, piece_at(m, n), VACANT);
  }
  if (m->question.part) m->question.part->asks = 0;
}

enum next go_on_with_many(many *m, int *rc) {
  const uint64_t until = burrow_disk_clock() + A_WHILE;
  if (are_lost(&m->work)) { *rc = MDB_BAD_TXN; return MORE; }
  pthread_mutex_lock(&m->mutex);
  is_answered(m);
  for (;;) {
    m->question = question_for_ocaml(m);
    if (m->question.todo != MORE || m->question.rc || burrow_disk_clock() >= until) break;
    if (!do_something(m, until)) wait_until(m, until);
  }
  *rc = m->question.rc;
  burrow_held += m->held;
  m->held = 0;
  leave_the_table(m);
  if (m->question.todo == AT_END) end_reading(m);
  return m->question.todo;
}

portion *portion_in_question(many *m) { return who_asks(&m->question.piece->reader->portion); }
unwritten *unwritten_in_question(many *m) {
  return m->question.part ? unwritten_in(m->groups[m->question.part - m->parts]) : &portion_in_question(m)->keys.unwritten;
}

/* ---- the whole ----------------------------------------------------------------------------------------------------------- */

/* The number that the values of this field have in a sheaf. */
static int number_of(many *m, int field) {
  for (uint32_t i = 0; i < m->n_values; i++) if (m->values[i] == field) return (int)i;
  m->values[m->n_values] = field;
  return (int)m->n_values++;
}

static int prepare(many *m, const fold *folds, uint32_t n_folds) {
  const uint32_t n_by = m->asked->n_by;
  size_t values = n_folds, gates = 0;
  for (uint32_t i = 0; i < n_folds; i++) values += folds[i].rank.n_parts;
  m->folds = allot(&m->all, n_folds * sizeof(fold) + 1);
  m->values = allot(&m->all, values * sizeof(int) + 1);
  m->by = allot(&m->all, n_by * sizeof(int) + 1);
  for (const inquiry *q = m->asked; q; q = q->above) gates += q->n_gates + 1;
  m->through = allot(&m->all, gates * sizeof(size_t));
  m->pieces = calloc(m->n_pieces, sizeof(piece));
  if (!m->folds || !m->values || !m->by || !m->through || !m->pieces) return 0;
  memset(m->through, 0, gates * sizeof(size_t));
  for (uint32_t i = 0; i < n_folds; i++) {
    const rank *r = &folds[i].rank;
    rank_part *parts = allot(&m->all, r->n_parts * sizeof(rank_part) + 1);
    if (!parts) return 0;
    for (uint32_t k = 0; k < r->n_parts; k++) parts[k] = (rank_part){ number_of(m, r->parts[k].field), r->parts[k].is_down };
    m->folds[i] = (fold){ folds[i].kind, number_of(m, folds[i].field), { r->most, parts, r->n_parts } };
  }
  for (uint32_t i = 0; i < n_by; i++) m->by[i] = (int)(m->n_values + i);
  for (int i = 0; i < PARTS; i++) {
    m->parts[i].fields = allot(&m->all, (m->n_values + n_by) * sizeof(vector) + 1);
    if (!m->parts[i].fields || !(m->groups[i] = groups_of(m->by, n_by, m->folds, n_folds, 1, &m->parts[i].kept))) return 0;
  }
  return 1;
}

many *many_of(const inquiry *asked, const fold *folds, uint32_t n_folds, scan *of, uint32_t helpers) {
  cuts cuts;
  size_t pieces;
  if (helpers == 0 || begin_cuts(&cuts, of, &pieces) != MDB_SUCCESS) return NULL;
  if (helpers > pieces / 2) helpers = (uint32_t)(pieces / 2);
  many *m = calloc(1, sizeof(many));
  if (!m) return NULL;
  m->work = (work){ .help = help, .most = helpers };
  m->asked = asked;
  m->of = of;
  records_of(of, &m->txn, &(MDB_dbi){ 0 });
  m->cuts = cuts;
  m->last = UINT64_MAX;
  m->n_threads = helpers + 1;
  m->n_pieces = 4 * m->n_threads + AHEAD;
  pthread_mutex_init(&m->mutex, NULL);
  pthread_cond_init(&m->is_more, NULL);
  pthread_cond_init(&m->is_for_caller, NULL);
  if (!prepare(m, folds, n_folds)) { forget_many(m); return NULL; }
  return m;
}

void call_others(many *m) { call_helpers(&m->work); }

static void forget_reader(many *m, reader *r) {
  size_t *through = m->through;
  for (const inquiry *q = m->asked; q; q = q->above) for (uint32_t i = 0; i <= q->n_gates; i++) *through++ += so_many_through(&r->portion, q, i);
  m->opened += so_many_buckets(&r->portion);
  forget_portion(&r->portion);
  forget_scan_of_pieces(r->scan, m->of);
  forget(r->all);
  free(r);
}

void end_reading(many *m) {
  if (!m->pieces || are_lost(&m->work)) return;
  pthread_mutex_lock(&m->mutex);
  m->is_over = 1;
  pthread_cond_broadcast(&m->is_more);
  pthread_mutex_unlock(&m->mutex);
  send_home(&m->work);
  burrow_held += m->held;
  for (uint32_t i = 0; i < m->n_pieces; i++) {
    if (m->pieces[i].reader) forget_reader(m, m->pieces[i].reader);
    forget(m->pieces[i].bound);
  }
  for (reader *r = m->readers, *next; r; r = next) { next = r->next; forget_reader(m, r); }
  free(m->pieces);
  m->pieces = NULL;
}

/* In a process that was forked meanwhile somebody can have been at anything of it, and so it stays there. */
void forget_many(many *m) {
  if (!m || are_lost(&m->work)) return;
  end_reading(m);
  for (int i = 0; i < PARTS; i++) {
    forget_groups(m->groups[i]);
    forget(m->parts[i].kept);
  }
  forget(m->all);
  pthread_cond_destroy(&m->is_more);
  pthread_cond_destroy(&m->is_for_caller);
  pthread_mutex_destroy(&m->mutex);
  free(m);
}

size_t so_many_through_all(const many *m, const inquiry *level, uint32_t gates) {
  const size_t *through = m->through;
  for (const inquiry *q = m->asked; q != level; q = q->above) through += q->n_gates + 1;
  return through[gates];
}
size_t so_many_buckets_of_all(const many *m) { return m->opened; }
groups *const *groups_in(const many *m, uint32_t *n) { *n = PARTS; return m->groups; }
