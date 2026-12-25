#include "keys.h"

#include "key.h"

/* The keys of some rows have at most so many bytes, for they are made in one call, and those of one row alone as many as MongoDB has room for: [by] can name the
   same large value many times. */
enum { LARGE = 1 << 22, LARGEST = 125 << 20 };

static int make_room(keys *k, uint32_t rows) {
  const uint32_t room = room_for(rows);
  if (rows <= k->room) return 1;
  uint64_t *hashes = allot(k->all, room * (sizeof(uint64_t) + k->n_by * sizeof(slot)));
  if (!hashes) return 0;
  k->hashes = hashes;
  k->slots = (slot *)(hashes + room);
  k->room = room;
  return 1;
}

void forget_made_keys(keys *k) {
  free(k->written.at);
  forget_unwritten(&k->unwritten);
}

/* A written key has the value before it that it was made of. Until all of a batch are written they can move: so it says where it begins in there. */
static int write_key(keys *k, slot *s, slot was, value letters) {
  uint8_t room[8];
  const size_t at = k->written.size;
  if (!put(&k->written, &was, sizeof(slot))) return 0;
  if (!encode(&k->written, as_raw(&was, room), letters)) {
    const wanted_key *w = answer_to(&k->unwritten, &was, 0);
    k->written.size = at + sizeof(slot);
    if (!w || !put(&k->written, k->unwritten.answers.at + w->at, w->size)) return 0;
  }
  s->type = WRITTEN;
  s->size = (uint32_t)(k->written.size - at - sizeof(slot));
  s->whole = (int64_t)(at + sizeof(slot));
  return 1;
}

static inline bytes written_at(const keys *k, const slot *s) { return k->written.at + s->whole; }

/* of one field alone, null and nothing are the same */
static inline int make_key(keys *k, slot *s, uint64_t *h, value letters) {
  const slot was = *s;
  if (!as_key(s, letters)) {
    if (!write_key(k, s, was, letters)) return 0;
    *h = hash(written_at(k, s), s->size);
    return 1;
  }
  if (s->type == ABSENT && k->n_by == 1) s->type = NOTHING;
  *h = hash_of(s);
  return 1;
}

static enum outcome make_them(keys *k, const batch *b, const uint64_t *rows, value letters) {
  const size_t most = count_bits(rows, b->rows) > 1 ? LARGE : LARGEST;
  size_t all = 0;
  int known = 1;
  k->written.size = 0;
  k->unwritten.turn = 0;
  for (uint32_t f = 0; f < k->n_by; f++) {
    const vector *v = &b->fields[k->by[f]];
    const int again = v->form == SAME || v->form == CODES; /* the same slots, of which each is made a key once */
    slot *to = key_of(k, f, 0), made[256];
    uint64_t made_hash[256], is_made[4] = { 0 };
    for_each_row(row, rows, b->rows) {
      uint64_t h;
      if (again) {
        const uint8_t code = v->form == CODES ? v->codes[row] : 0;
        if (!has_bit(is_made, code)) {
          made[code] = v->slots[code];
          known &= make_key(k, &made[code], &made_hash[code], letters);
          set_bit(is_made, code);
        }
        to[row] = made[code];
        h = made_hash[code];
      } else {
        to[row] = slot_at(v, row);
        known &= make_key(k, &to[row], &h, letters);
      }
      k->hashes[row] = f == 0 ? h : mix(k->hashes[row] ^ h, 0x9e3779b97f4a7c15ull);
      if (!is_short(to[row].type) && (all += to[row].size) > most) return TOO_LARGE;
    }
  }
  /* where something was not known, or there was no memory to ask for it */
  if (!known) return n_asked(&k->unwritten) > k->unwritten.answered ? ASKS : NO_MEMORY;
  if (k->written.size > 0)
    for (uint32_t f = 0; f < k->n_by; f++)
      for_each_row(row, rows, b->rows) {
        slot *s = key_of(k, f, row);
        if (s->type == WRITTEN) s->at = written_at(k, s);
      }
  forget_answers(&k->unwritten);
  return DONE;
}

enum outcome make_keys(keys *k, const batch *b, const uint64_t *rows, value letters) {
  if (!make_room(k, b->rows)) return NO_MEMORY;
  k->is_one = 1;
  for (uint32_t f = 0; f < k->n_by; f++) k->is_one &= b->fields[k->by[f]].form == SAME;
  if (!k->is_one) return make_them(k, b, rows, letters);
  uint64_t this_one[WORDS] = { 0 };
  const uint32_t first = first_of(rows, b->rows);
  set_bit(this_one, first);
  k->hashes[first] = 1;
  return make_them(k, b, this_one, letters);
}
