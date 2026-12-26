/* Documents as OCaml's values, the same ones that Codec.decode makes, or of each only what some paths ask for: see Path.tree. The list of the
   fields grows at its end: each cell is put behind the last one.

   Names repeat from document to document and are made once: [names] has the latest, by their hash. Other domains write to it at any time, so
   what was read from it is checked and not read again. */

#include "decimal.h"
#include "decode.h"
#include "hash.h"
#include "heap.h"

#define Name(tree) Field(tree, 0)
#define Inside(tree) Field(tree, 1)
#define Others(tree) Field(tree, 2)

/* [most]: the words of what is wanted around here, about. [end]: of what is read. Nothing behind it is touched. If [many] names are wanted of a large
   document, each has one of the [bits], which most of the others have not. */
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

/* Another domain may put another text there at the same moment. Each is whole before [caml_modify] says where it is. ThreadSanitizer does not know that, and
   warns of this place without a reason. */
static inline value name(task *t, const field *f, uint64_t last) {
  mlsize_t slot = hash_until(f->name, f->name_size, last) & (Wosize_val(*t->names) - 1);
  value s = Field(*t->names, slot);
  if (is_string(s, f->name, f->name_size, last)) return s;
  s = string(&t->h, f->name, f->name_size, last);
  Store_field(*t->names, slot, s);
  return s;
}

/* a bit for each of the names side by side, which are no more than 64 */
static inline uint64_t names_of(value tree) {
  uint64_t all = 0;
  for (; Is_block(tree); tree = Others(tree)) all = all << 1 | 1;
  return all;
}

/* What is wanted of this field, whose name has come then, or 0. */
static inline value wanted_of(const task *t, value tree, const field *f, uint64_t last, int is_first, uint64_t *left) {
  if (is_first && t->many) {
    const uint64_t bit = hash_until(f->name, f->name_size, last) % BITS;
    if (!(t->bits[bit / 64] >> bit % 64 & 1)) return 0;
  }
  for (uint64_t bit = 1; Is_block(tree); tree = Others(tree), bit <<= 1)
    if (is_string(Name(tree), f->name, f->name_size, last)) {
      *left &= ~bit;
      return Inside(tree);
    }
  return 0;
}

static void mark(task *t, value tree) {
  t->many = 1;
  memset(t->bits, 0, sizeof t->bits);
  for (; Is_block(tree); tree = Others(tree)) {
    const value name = Name(tree);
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

static value decimal_text(task *t, bytes p, size_t more) {
  char s[LONGEST_SPELLED];
  const decimal d = decimal_at(p);
  const size_t n = (size_t)spell_decimal(&d, s), words = string_words(n) + 3;
  if (n > sizeof s) __builtin_unreachable(); /* or gcc warns of what cannot be */
  room(&t->h, words + more, more + about(t, p));
  return block1(&t->h, Decimal128, string(&t->h, (bytes)s, n, last_word((bytes)s, n, (bytes)s + sizeof s)));
}

static value regex(task *t, const raw *v, size_t more) {
  const bytes options = zero(v->at, v->at + v->size) + 1;
  const size_t n = (size_t)(options - 1 - v->at), m = v->size - n - 2, words = string_words(n) + string_words(m) + 5 + more;
  if (words > PIECE) return 0;
  room(&t->h, words, words + about(t, v->at));
  const value pattern = string(&t->h, v->at, n, last_word(v->at, n, t->end));
  return block2(&t->h, Regex, pattern, string(&t->h, options, m, last_word(options, m, t->end)));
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
    case DECIMAL: return decimal_text(t, v->at, more);
    case REGEX: return regex(t, v, more);
    default: return 0;
  }
}

/* A document or an array, or what is [wanted] of it, until no name is [left] that has not come yet: some come twice. Of what an array has the documents
   and arrays count, each with what is wanted of the array, and of all else only that it is there. */
static value fields(task *t, raw v, int levels, const value *wanted, size_t more) {
  CAMLparam0();
  CAMLlocal3(list, tail, below);
  const int named = v.type == DOCUMENT;
  uint64_t left = wanted && named ? names_of(*wanted) : 1;
  const size_t most = t->most, here = wanted && named ? (size_t)__builtin_popcountll(left) * (FIELD + VALUE) + VALUE : v.size / 2 + VALUE;
  rest r = inside(v);
  int found = levels > 0 ? FOUND : BROKEN;
  field f;
  list = tail = Val_emptylist;
  if (here > most) t->most = here < PIECE ? here : PIECE;
  while (found == FOUND && left && (found = next(&r, &f)) == FOUND) {
    const uint64_t last = named ? last_word(f.name, f.name_size, t->end) : 0;
    const int type = f.value.type, is_open = type == DOCUMENT || type == ARRAY;
    const value *of = wanted;
    if (wanted && named) {
      const value its = wanted_of(t, *wanted, &f, last, levels == LEVELS, &left);
      if (!its) continue;
      if (its == All) of = NULL;
      else { below = its; of = &below; }
    }
    const size_t words = FIELD + (named ? string_words(f.name_size) + 1 : 0);
    if (words > FIELD + NAME) CAMLreturn(0);
    value x;
    /* a DBPointer has fields as well, but only Codec makes one */
    if (of && !named && (*of == Nothing || !(is_open || type == POINTER))) { x = Null; room(&t->h, words, words + about(t, r.at)); }
    else x = is_open ? fields(t, f.value, levels - 1, of, words) : plain(t, &f.value, words);
    if (!x) CAMLreturn(0);
    if (named) x = block2(&t->h, 0, name(t, &f, last), x);
    x = block2(&t->h, 0, x, Val_emptylist);
    if (tail == Val_emptylist) list = x;
    else if (is_in(&t->h, tail)) Field(tail, 1) = x;
    else Store_field(tail, 1, x);
    tail = x;
  }
  if (found == BROKEN) CAMLreturn(0);
  t->most = most;
  room(&t->h, 2 + more, more + about(t, r.at));
  CAMLreturn(block1(&t->h, named ? Document : Array, list));
}

value burrow_raw_decode(value names, value at, value size, value type, value wanted) {
  CAMLparam2(names, wanted);
  raw v = { (bytes)Long_val(at), (uint32_t)Long_val(size), (uint8_t)Long_val(type) };
  task t;
  t.h = (heap){ NULL, NULL, NULL }, t.names = &names, t.most = 0, t.end = v.at + v.size, t.many = 0;
  if (wanted != All && (size_t)__builtin_popcountll(names_of(wanted)) * v.size > LARGE) mark(&t, wanted);
  const value made = v.type == DOCUMENT || v.type == ARRAY ? fields(&t, v, LEVELS, wanted == All ? NULL : &wanted, 0) : plain(&t, &v, 0);
  CAMLreturn(made ? made : Null);
}
