/* Documents as OCaml's values, the same ones that Codec.decode makes. A first look at a document notes its fields and how much
   room they need. Then they are made from the last to the first, so that each is put in front of a list that is there.

   Names repeat from document to document and are made once: [names] has the latest, by their hash. Other domains write to it
   at any time, so what was read from it is checked and not read again. */

#include <caml/fail.h>
#include <stdlib.h>

#include "hash.h"
#include "heap.h"

/* ---- the first look ------------------------------------------------------------------------ */

enum { FEW = 64, DEEPEST = 200, LONGEST = 200 /* words of a string that is made with the rest */, SPARE = 8 };

typedef struct {
  uint32_t name, name_size, at, size; /* from the beginning of the document, which the collector can move */
  uint32_t words;
  uint16_t depth;
  uint8_t type, named;
} entry;

typedef struct {
  bytes base;
  size_t count, room, words;
  int deepest;
  entry *all, few[FEW];
} notes;

static void start(notes *n, bytes base) {
  n->base = base;
  n->count = 0;
  n->room = FEW;
  n->words = 0;
  n->deepest = 0;
  n->all = n->few;
}

static void finish(notes *n) {
  if (n->all != n->few) free(n->all);
}

static void grow(notes *n) {
  entry *more = malloc(2 * n->room * sizeof(entry));
  if (!more) caml_raise_out_of_memory();
  memcpy(more, n->all, n->count * sizeof(entry));
  finish(n);
  n->all = more;
  n->room *= 2;
}

static inline void note(notes *n, const field *f, int named, int depth, size_t words) {
  if (n->count == n->room) grow(n);
  n->all[n->count++] = (entry){ (uint32_t)(f->name - n->base), f->name_size, (uint32_t)(f->value.at - n->base), f->value.size, (uint32_t)words, (uint16_t)depth, f->value.type, (uint8_t)named };
  n->words += words;
}

/* The words for a value of each type, without those of its text. Codec makes the rare ones, which are not here. */
enum { TEXT = 0x80 };
static const uint8_t rooms[256] = {
  [DOUBLE] = 4, [STRING] = TEXT | 2, [DOCUMENT] = 2, [ARRAY] = 2, [BINARY] = TEXT | 3, [UNDEFINED] = 2, [OBJECT_ID] = 7, [BOOL] = 2, [DATE] = 5,
  [NOTHING] = 2, [CODE] = TEXT | 2, [SYMBOL] = TEXT | 2, [INT32] = 2, [TIMESTAMP] = 3, [INT64] = 5, [MAX_KEY] = 2, [MIN_KEY] = 2
};

/* 0 if Codec has to make it, or to say what is wrong with it */
static inline size_t needs(const raw *v) {
  size_t words = rooms[v->type];
  if (!(words & TEXT)) return v->type == BOOL && *v->at > 1 ? 0 : words;
  if (v->size < 5 || (v->type == BINARY ? v->at[4] == 2 : v->at[v->size - 1] != 0)) return 0;
  size_t text = string_words(v->size - 5);
  return (words & ~TEXT) + (text > LONGEST ? 0 : text + 1);
}

static int is_one_of(value names, const field *f, bytes end) {
  for (; names != Val_emptylist; names = Field(names, 1))
    if (is_string(Field(names, 0), f->name, f->name_size, end)) return 1;
  return 0;
}

/* Whether all of it can be made here. [wanted] are the names of the only fields that count, if it is some. */
static int look(notes *n, raw doc, int depth, value wanted) {
  rest r = inside(doc);
  bytes end = doc.at + doc.size;
  int found = FOUND, named = doc.type == DOCUMENT, left = -1;
  field f;
  if (depth > DEEPEST) return 0;
  if (depth > n->deepest) n->deepest = depth;
  if (Is_some(wanted)) {
    left = 0;
    for (value l = Some_val(wanted); l != Val_emptylist; l = Field(l, 1)) left++;
  }
  while (left != 0 && (found = next(&r, &f)) == FOUND) {
    if (left > 0) {
      if (!is_one_of(Some_val(wanted), &f, end)) continue;
      left--;
    }
    size_t words = needs(&f.value);
    if (words == 0 || (named && string_words(f.name_size) > LONGEST / 4)) return 0;
    note(n, &f, named, depth, words + (named ? 6 : 3));
    if ((f.value.type == DOCUMENT || f.value.type == ARRAY) && !look(n, f.value, depth + 1, Val_none)) return 0;
  }
  return found != BROKEN;
}

/* ---- making them ------------------------------------------------------------------------------ */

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

static inline value name(heap *h, value names, bytes p, size_t n, bytes end) {
  mlsize_t slot = hash(p, n) & (Wosize_val(names) - 1);
  value s = Field(names, slot);
  if (is_string(s, p, n, end)) return s;
  s = string(h, p, n, end);
  Store_field(names, slot, s);
  return s;
}

static inline value made(heap *h, const raw *v, value long_text, bytes end) {
  value s;
  switch (v->type) {
    case STRING: case SYMBOL: case CODE:
      s = long_text != Val_unit ? long_text : string(h, text(*v), text_size(*v), end);
      return block1(h, v->type == STRING ? String : v->type == SYMBOL ? Symbol : Code, s);
    case BINARY:
      s = long_text != Val_unit ? long_text : string(h, v->at + 5, v->size - 5, end);
      return block2(h, Binary, Val_long(v->at[4]), s);
    case INT32: return block1(h, Int, Val_long((int32_t)load32(v->at)));
    case DOUBLE: return block1(h, Float, number(h, load_double(v->at)));
    case INT64: return block1(h, Int64, int64(h, load64(v->at)));
    case DATE: return block1(h, Date, int64(h, load64(v->at)));
    case BOOL: return block1(h, Bool, Val_bool(*v->at));
    case OBJECT_ID: return block1(h, Object_id, object_id(h, v->at));
    case TIMESTAMP: return block2(h, Timestamp, Val_long(load32(v->at + 4)), Val_long(load32(v->at)));
    case MIN_KEY: return Min_key;
    case MAX_KEY: return Max_key;
    default: return Null;
  }
}

/* [source] is the string that the document lies in, or a unit if it lies in the file */
static value make(notes *n, value names, value source, size_t size) {
  CAMLparam2(names, source);
  CAMLlocal1(long_text);
  CAMLlocalN(lists, n->deepest + 2); /* what there is so far of the documents that this field is in */
  size_t left = n->words + 2 + SPARE;
  heap h;
  for (int i = 0; i < n->deepest + 2; i++) lists[i] = Val_emptylist;
  begin(&h, left);
  for (size_t i = n->count; i-- > 0;) {
    entry *e = &n->all[i];
    if (rooms[e->type] & TEXT && string_words(e->size - 5) > LONGEST) {
      if (source != Val_unit) n->base = (bytes)String_val(source);
      long_text = caml_alloc_initialized_string(e->size - 5, (const char *)n->base + e->at + (e->type == BINARY ? 5 : 4));
      h.at = h.end; /* the collector may have been here, so the piece is not ours any more */
    } else long_text = Val_unit;
    room(&h, e->words + (e->named ? string_words(e->name_size) + 1 : 0), left);
    left -= e->words;
    if (source != Val_unit) n->base = (bytes)String_val(source);
    raw v = { n->base + e->at, e->size, e->type };
    value x;
    if (e->type == DOCUMENT || e->type == ARRAY) {
      x = block1(&h, e->type == DOCUMENT ? Document : Array, lists[e->depth + 1]);
      lists[e->depth + 1] = Val_emptylist;
    } else x = made(&h, &v, long_text, n->base + size);
    if (e->named) x = block2(&h, 0, name(&h, names, n->base + e->name, e->name_size, n->base + size), x);
    lists[e->depth] = block2(&h, 0, x, lists[e->depth]);
  }
  CAMLreturn(lists[0]);
}

/* Null if Codec has to do it */
static value decode(value names, value source, bytes at, size_t size, value wanted) {
  notes n;
  start(&n, at);
  raw doc = { at, (uint32_t)size, DOCUMENT };
  value fields = look(&n, doc, 0, wanted) ? make(&n, names, source, size) : Val_unit;
  finish(&n);
  if (fields == Val_unit) return Null;
  CAMLparam1(fields);
  value v = caml_alloc_small(1, Document);
  Argument(v) = fields;
  CAMLreturn(v);
}

value burrow_raw_decode(value names, value at, value size, value wanted) {
  return decode(names, Val_unit, (bytes)Long_val(at), Long_val(size), wanted);
}

value burrow_raw_decode_string(value names, value s, value wanted) {
  return decode(names, s, (bytes)String_val(s), string_size(s), wanted);
}

/* one value; Null, which it can be, also if Codec has to do it */
value burrow_raw_decode_value(value names, value at, value size, value type) {
  raw v = { (bytes)Long_val(at), (uint32_t)Long_val(size), (uint8_t)Long_val(type) };
  notes n;
  start(&n, v.at);
  field f = { v.at, 0, v };
  size_t words = needs(&v);
  value one = Val_emptylist;
  if (words > 0) {
    note(&n, &f, 0, 0, words + 3);
    if ((v.type != DOCUMENT && v.type != ARRAY) || look(&n, v, 1, Val_none)) one = make(&n, names, Val_unit, v.size);
  }
  finish(&n);
  return one == Val_emptylist ? Null : Field(one, 0);
}
