/* Documents as OCaml's values, the same ones that Codec.decode makes. The list of the fields grows at its end: each cell is put behind the
   last one.

   Names repeat from document to document and are made once: [names] has the latest, by their hash. Other domains write to it at any time, so
   what was read from it is checked and not read again. */

#include <caml/fail.h>

#include "hash.h"
#include "heap.h"

/* [most]: the words of all fields that are wanted, about. [end]: of what is read. Nothing behind it is touched. If [many] names are wanted of
   a large document, each has one of the [bits], which most of the others have not. */
enum { LARGE = 1 << 16, BITS = 1024 };
typedef struct { heap h; const value *names; size_t most; bytes end; int many; uint64_t bits[BITS / 64]; } task;

/* the words of a field without its name and its value, the most of a value that is not a text, and the most of a name */
enum { FIELD = 6, VALUE = 7, NAME = 48 };
_Static_assert(FIELD + VALUE + NAME <= PIECE, "a field is one piece, but for its text");

/* the words of what follows, about: half of its bytes */
static inline size_t about(const task *t, bytes p) {
  size_t words = (t->end - p) / 2 + VALUE;
  return words < t->most ? words : t->most;
}

/* eight hexadecimal digits, the first of them in the lowest byte */
static inline uint64_t hex(uint32_t n) {
  uint64_t x = n;
  x = (x | x << 16) & 0x0000ffff0000ffffull;
  x = (x | x << 8) & 0x00ff00ff00ff00ffull;
  x = (x | x << 4) & 0x0f0f0f0f0f0f0f0full;
  uint64_t letters = (x + 0x0606060606060606ull) >> 4 & 0x0101010101010101ull;
  return __builtin_bswap64(x + 0x3030303030303030ull + letters * 39);
}

static inline value object_id(heap *h, bytes p) {
  uint64_t *s = (uint64_t *)block(h, 4, String_tag);
  for (int i = 0; i < 3; i++) s[i] = little64(hex(__builtin_bswap32(load32(p + 4 * i))));
  s[3] = little64(7ull << 56);
  return (value)s;
}

static inline value name(task *t, const field *f, uint64_t last) {
  mlsize_t slot = hash_until(f->name, f->name_size, last) & (Wosize_val(*t->names) - 1);
  value s = Field(*t->names, slot);
  if (is_string(s, f->name, f->name_size, last)) return s;
  s = string(&t->h, f->name, f->name_size, last);
  Store_field(*t->names, slot, s);
  return s;
}

/* a bit for the place that this name has among those that are wanted, or 0 */
static inline uint64_t is_wanted(const task *t, value names, const field *f, uint64_t last) {
  if (t->many) {
    const uint64_t bit = hash_until(f->name, f->name_size, last) % BITS;
    if (!(t->bits[bit / 64] >> bit % 64 & 1)) return 0;
  }
  for (uint64_t place = 1; names != Val_emptylist; names = Field(names, 1), place <<= 1)
    if (is_string(Field(names, 0), f->name, f->name_size, last)) return place;
  return 0;
}

static void mark(task *t, value names) {
  t->many = 1;
  memset(t->bits, 0, sizeof t->bits);
  for (; names != Val_emptylist; names = Field(names, 1)) {
    const value name = Field(names, 0);
    const uint64_t bit = hash_until((bytes)String_val(name), string_size(name), ((const uint64_t *)name)[Wosize_val(name) - 1]) % BITS;
    t->bits[bit / 64] |= 1ull << bit % 64;
  }
}

/* ---- values, with room for [more] words behind them; 0 if Codec has to make one, or to say what is wrong with it ---- */

static value long_text(task *t, bytes p, size_t n, size_t more) {
  CAMLparam0();
  CAMLlocal1(s);
  s = caml_alloc_initialized_string(n, (const char *)p);
  begin(&t->h, more + about(t, p + n));
  CAMLreturn(s);
}

static inline value text_of(task *t, bytes p, size_t n, size_t more) {
  size_t words = string_words(n) + 1 + more;
  if (words > PIECE) return long_text(t, p, n, more);
  room(&t->h, words, words + about(t, p + n));
  return string(&t->h, p, n, last_word(p, n, t->end));
}

/* one without others inside */
static inline value plain(task *t, const raw *v, size_t more) {
  heap *h = &t->h;
  room(h, VALUE + more, more + about(t, v->at));
  switch (v->type) {
    case INT32: return block1(h, Int, Val_long((int32_t)load32(v->at)));
    case DOUBLE: return block1(h, Float, number(h, load_double(v->at)));
    case INT64: return block1(h, Int64, int64(h, load64(v->at)));
    case DATE: return block1(h, Date, int64(h, load64(v->at)));
    case BOOL: return *v->at > 1 ? 0 : block1(h, Bool, Val_bool(*v->at));
    case OBJECT_ID: return block1(h, Object_id, object_id(h, v->at));
    case TIMESTAMP: return block2(h, Timestamp, Val_long(load32(v->at + 4)), Val_long(load32(v->at)));
    case NOTHING: case UNDEFINED: return Null;
    case MIN_KEY: return Min_key;
    case MAX_KEY: return Max_key;
    case STRING: case SYMBOL: case CODE:
      if (v->size < 5 || v->at[v->size - 1] != 0) return 0;
      return block1(h, v->type == STRING ? String : v->type == SYMBOL ? Symbol : Code, text_of(t, text(*v), text_size(*v), more + 2));
    case BINARY:
      if (v->size < 5 || v->at[4] == 2) return 0;
      return block2(h, Binary, Val_long(v->at[4]), text_of(t, v->at + 5, v->size - 5, more + 3));
    default: return 0;
  }
}

/* A document or an array, or what it has of the fields that are [wanted], until none is [left] that has not come yet: some names come twice. */
static value fields(task *t, raw v, int levels, const value *wanted, uint64_t left, size_t more) {
  CAMLparam0();
  CAMLlocal2(list, tail);
  rest r = inside(v);
  int found = levels > 0 ? FOUND : BROKEN, named = v.type == DOCUMENT;
  field f;
  list = tail = Val_emptylist;
  while (found == FOUND && left && (found = next(&r, &f)) == FOUND) {
    uint64_t last = last_word(f.name, f.name_size, t->end);
    if (wanted) {
      const uint64_t place = is_wanted(t, *wanted, &f, last);
      if (!place) continue;
      left &= ~place;
    }
    size_t words = FIELD + (named ? string_words(f.name_size) + 1 : 0);
    if (words > FIELD + NAME) CAMLreturn(0);
    value x = f.value.type == DOCUMENT || f.value.type == ARRAY ? fields(t, f.value, levels - 1, NULL, 1, words) : plain(t, &f.value, words);
    if (!x) CAMLreturn(0);
    if (named) x = block2(&t->h, 0, name(t, &f, last), x);
    x = block2(&t->h, 0, x, Val_emptylist);
    if (tail == Val_emptylist) list = x;
    else if (is_in(&t->h, tail)) Field(tail, 1) = x;
    else Store_field(tail, 1, x);
    tail = x;
  }
  if (found == BROKEN) CAMLreturn(0);
  room(&t->h, 2 + more, more + about(t, r.at));
  CAMLreturn(block1(&t->h, named ? Document : Array, list));
}

/* Null, which it can be, also if Codec has to make it. No more than 64 fields are [wanted], for each has a bit. */
value burrow_raw_decode(value names, value at, value size, value type, value wanted) {
  CAMLparam2(names, wanted);
  raw v = { (bytes)Long_val(at), (uint32_t)Long_val(size), (uint8_t)Long_val(type) };
  task t;
  t.h = (heap){ NULL, NULL, NULL }, t.names = &names, t.most = PIECE, t.end = v.at + v.size, t.many = 0;
  int all = Is_none(wanted);
  uint64_t left = 1;
  if (!all) {
    wanted = Some_val(wanted);
    const uint32_t n = length(wanted);
    if (n > 64) caml_invalid_argument("Raw.decode: too many names");
    left = n ? ~0ull >> (64 - n) : 0;
    t.most = n * (FIELD + VALUE) + VALUE;
    if (n * (size_t)v.size > LARGE) mark(&t, wanted);
  }
  value made = v.type == DOCUMENT || v.type == ARRAY ? fields(&t, v, LEVELS, all ? NULL : &wanted, left, 0) : plain(&t, &v, 0);
  CAMLreturn(made ? made : Null);
}
