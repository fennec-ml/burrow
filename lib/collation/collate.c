#include "collate.h"

/* What Letters writes: the rules, the longer texts, and then the characters by 256 to a page. */
enum { RULES, LONGER, PAGES };
enum { LEVELS, BACKWARDS, NUMBERS, CASES, LOW, HIGH, MOST };
/* what [CASES] can be: small and capital have a level of their own then */
enum { CAPITAL_LAST = 1, CAPITAL_FIRST };

/* A character takes eight bytes there: the first weight and the second one with the highest byte first, the third one as it is written, and
   what else there is to know. That is how many bytes of the first weight count, and these marks. */
enum { SIZE = 7, SHARES = 8, SEVERAL = 16, LEADS = 32, FOLLOWS = 64, MARK = 128, UNSURE = 255 };

/* With [SEVERAL] it has any number of elements, which are written alike: where in the page, how many, and the combining classes of its first and of
   its last part if marks have to be in order. In the place of a size is then whether it is composed of others, which are what goes on in a longer
   text, and whether a mark behind it can change it. */
enum { AT = 0, COUNT = 4, FIRST_CLASS, LAST_CLASS, KNOWN };
enum { COMPOSED = 1, TOUCHY = 2 };
static inline int is(uint8_t known, uint8_t what) { return (known & (SEVERAL | what)) == (SEVERAL | what); }

/* ---- characters ------------------------------------------------------------------------------------- */

static inline int goes_on(uint8_t byte) { return (byte & 0xc0) == 0x80; }

/* How many bytes the character at p has that is not of ASCII, or 0 if it is none, or one of those behind U+2FFFF that are for OCaml. Half of a
   surrogate pair is none either, but nobody has written a page with it. */
static inline uint32_t character(bytes p, bytes end, uint32_t *c) {
  const uint8_t first = *p;
  const ptrdiff_t left = end - p;
  if (first < 0xc2 || left < 2 || !goes_on(p[1])) return 0;
  if (first < 0xe0) {
    *c = (first & 0x1f) << 6 | (p[1] & 0x3f);
    return 2;
  }
  if (left < 3 || !goes_on(p[2])) return 0;
  if (first < 0xf0) {
    *c = (first & 0x0f) << 12 | (p[1] & 0x3f) << 6 | (p[2] & 0x3f);
    return *c >= 0x800 ? 3 : 0;
  }
  if (first > 0xf0 || left < 4 || !goes_on(p[3])) return 0;
  *c = (p[1] & 0x3f) << 12 | (p[2] & 0x3f) << 6 | (p[3] & 0x3f);
  return *c >= 0x10000 && *c < 0x30000 ? 4 : 0;
}

typedef struct { bytes page, at; uint32_t c, size; uint8_t known; } letter;

/* the one at p; [UNSURE] is also what is no character, and all that is on a page that nobody has needed yet */
static inline letter letter_at(value letters, bytes p, bytes end) {
  letter l = { .c = *p, .size = 1, .known = UNSURE };
  if (l.c >= 0x80 && (l.size = character(p, end, &l.c)) == 0) return l;
  l.page = (bytes)String_val(Field(letters, PAGES + (l.c >> 8)));
  l.at = l.page + 8 * (l.c & 255);
  l.known = l.at[KNOWN];
  return l;
}

/* whether these are two marks that do when all are brought in order */
static inline int change_places(letter a, letter b) {
  return is(a.known, 0) && is(b.known, 0) && b.at[FIRST_CLASS] && a.at[LAST_CLASS] > b.at[FIRST_CLASS];
}

/* ---- what is sorted as one --------------------------------------------------------------------------- */

/* elements, and how many bytes of the text they are for: 0 if only OCaml knows */
typedef struct { bytes at; uint32_t count, size; } part;

static const part nothing = { 0 };

/* the longer texts: a table by a node, where a text that has begun has got to, and the character it goes on with */
static bytes step(bytes longer, uint32_t node, uint32_t c) {
  const uint64_t wanted = (uint64_t)node << 21 | c;
  const uint32_t last = load32(longer);
  for (uint32_t i = node * 31 + c;; i++) {
    const bytes slot = longer + 16 + 16 * (size_t)(i & last);
    const uint64_t there = load64(slot);
    if (there == wanted) return slot;
    if (!there) return NULL;
  }
}

/* The same with each part of a letter that is composed. These are in front of its elements, the first one next to them, and the last one has a
   sign. NULL too if it is not the first one that nothing goes on with, but then [is_torn]. */
static bytes step_through(bytes longer, uint32_t node, letter l, int *is_torn) {
  if (!is(l.known, COMPOSED)) return step(longer, node, l.c);
  if (!(l.known & FOLLOWS)) return NULL;
  for (bytes part = l.page + load32(l.at + AT) - 4;; part -= 4) {
    const uint32_t c = load32(part);
    const bytes slot = step(longer, node, c & INT32_MAX);
    if (!slot || c >> 31) return slot;
    *is_torn = 1;
    node = load32(slot + 8);
  }
}

/* The longest text from p on that has elements of its own; [best] is what its first character [l] has. */
static part longest(value letters, bytes p, bytes end, letter l, part best) {
  const value table = Field(letters, LONGER);
  if (caml_string_length(table) == 0) return nothing;
  const bytes longer = (bytes)String_val(table);
  uint32_t node = l.c;
  for (bytes at = p + best.size; at < end; at += l.size) {
    const letter next = letter_at(letters, at, end);
    int is_torn = 0;
    if (next.known == UNSURE || change_places(l, next) || (is(next.known, COMPOSED) && next.known & MARK)) return nothing;
    const bytes slot = step_through(longer, node, l = next, &is_torn);
    if (!slot && is_torn) return nothing;
    if (!slot) break;
    node = load32(slot + 8);
    const uint32_t elements = load32(slot + 12);
    if (elements == UINT32_MAX) return nothing;
    if (elements) best = (part){ longer + 8 * (size_t)(elements >> 6), elements & 63, (uint32_t)(at + l.size - p) };
  }
  /* of two marks behind it the second one can belong to it, over the first one */
  const bytes behind = p + best.size;
  if (behind < end) {
    l = letter_at(letters, behind, end);
    if (l.known & MARK && behind + l.size < end && letter_at(letters, behind + l.size, end).known & MARK) return nothing;
  }
  return best;
}

/* whether a letter of which this is known is what it is by itself, with the one that is next to it */
static inline int is_alone(value letters, uint8_t known, bytes next, bytes end) {
  return !(known & LEADS) || next == end || !(letter_at(letters, next, end).known & (FOLLOWS | MARK));
}

static __attribute__((noinline)) part part_at(value letters, bytes p, bytes end) {
  const letter l = letter_at(letters, p, end);
  if (l.known == UNSURE) return nothing;
  const part own = l.known & SEVERAL ? (part){ l.page + load32(l.at + AT), l.at[COUNT], l.size } : (part){ l.at, 1, l.size };
  if (is_alone(letters, l.known, p + l.size, end)) return own;
  const letter next = letter_at(letters, p + l.size, end);
  if (next.known == UNSURE || (is(l.known, TOUCHY) && next.known & MARK)) return nothing;
  return longest(letters, p, end, l, own);
}

/* ---- the levels ---------------------------------------------------------------------------------------- */

static inline uint8_t *store(uint8_t *to, uint32_t n) { n = little32(n); memcpy(to, &n, 4); return to; }

/* The key grows from the beginning of its room, and what the elements say beside their first weight from the end of it, four bytes for each. */
typedef struct { uint8_t *to, *others, shared; int accents; } making;

/* A first byte that many letters share is written once for those in a row, and what ends the row says whether it goes up or down. */
static inline void add(making *m, uint64_t element) {
  const uint8_t known = element >> 56, first = (uint8_t)element, size = known & SIZE;
  if (known & SHARES && first == m->shared) {
    store(m->to, (uint32_t)element >> 8);
    m->to += size - 1;
  } else if (size) {
    if (m->shared && first > 2) *m->to++ = first > m->shared ? 0xff : 3;
    store(m->to, (uint32_t)element);
    m->to += size;
    m->shared = known & SHARES ? first : 0;
  }
  m->others = store(m->others - 4, element >> 32);
  m->accents |= (element >> 32 & 0xffff) != 0x0005;
}

/* The same for nearly all of English at once, from p on, if no row of a first byte has begun: as far as each has one element that is as usual. */
static inline bytes add_ascii(making *m, bytes ascii, bytes p, bytes end) {
  for (; p < end && *p < 0x80; p++) {
    const uint64_t element = load64(ascii + 8 * *p);
    if (element >> 56 & (SHARES | SEVERAL | LEADS)) break;
    store(m->to, (uint32_t)element);
    m->to += element >> 56 & SIZE;
    m->others = store(m->others - 4, element >> 32);
  }
  return p;
}

static inline int is_digit(uint8_t byte) { return byte >= '0' && byte <= '9'; }

/* A number by its value, as Numbers.small has it, and what is behind it; NULL if it is so large that only OCaml knows. Digits that are not of
   ASCII are for OCaml too. */
static bytes add_number(making *m, bytes p, bytes end, uint8_t third) {
  enum { TWO = 74, THREE = 40 * 254, FOUR = 16 * 254 * 254 };
  uint32_t n = 0;
  for (; p < end && is_digit(*p); p++) if ((n = 10 * n + *p - '0') >= TWO + THREE + FOUR) return NULL;
  uint64_t weight, size;
  if (n < TWO) {
    weight = 2 + n;
    size = 2;
  } else if (n < TWO + THREE) {
    n -= TWO;
    weight = (76 + n / 254) | (2 + n % 254) << 8;
    size = 3;
  } else {
    n -= TWO + THREE;
    weight = (116 + n / (254 * 254)) | (2 + n / 254 % 254) << 8 | (2 + n % 254) << 16;
    size = 4;
  }
  add(m, size << 56 | (uint64_t)third << 48 | (uint64_t)0x0005 << 32 | weight << 8 | 0x0f);
  return p;
}

/* [full]: as many as one byte can say */
typedef struct { uint8_t low, high, most, full; } row;

/* So many weights that are the usual one take a byte for each [most] of them. The last one says too whether what comes next is greater. */
static inline uint8_t *put_row(uint8_t *to, size_t n, row r, int is_before_greater) {
  for (n--; n >= r.most; n -= r.most) *to++ = r.full;
  *to = is_before_greater ? r.high - n : r.low + n;
  return to + 1;
}

/* a level of the elements from this one on: a weight has the byte that is so far in, and one more if [is_long] */
static inline uint8_t *put_level(uint8_t *to, bytes element, ptrdiff_t next, size_t n, int in, int is_long, row r) {
  size_t usual = 0;
  for (; n > 0; n--, element += next) {
    const uint8_t first = element[in], second = is_long ? element[in + 1] : 0;
    if (first == r.low && !second) usual++;
    else if (first | second) {
      if (usual) to = put_row(to, usual, r, first >= r.low);
      usual = 0;
      *to++ = first;
      if (second) *to++ = second;
    }
  }
  return usual ? put_row(to, usual, r, 0) : to;
}

/* Small and capital alone, two to a byte, as Sort_key.cases has it. These are the two highest bits of a third weight until then, and what is left
   of that is as it is written. */
static uint8_t *put_cases(uint8_t *to, uint8_t *element, size_t n, int capital_first) {
  const row small = capital_first ? (row){ 3, 0, 13, 3 } : (row){ 1, 13, 7, 7 };
  uint8_t *const from = to;
  size_t usual = 0;
  for (; n > 0; n--, element -= 4) {
    const uint8_t which = element[2] >> 6, rest = element[2] & 0x3f;
    element[2] = rest > 5 ? rest | 0xc0 : rest;
    if (!(element[0] | element[1])) continue;
    if (which == 0) { usual++; continue; }
    if (usual) to = put_row(to, usual, small, !capital_first);
    usual = 0;
    *to++ = capital_first ? 3 - which : 13 + which;
  }
  if (usual && (capital_first || to > from)) to = put_row(to, usual, small, 0);
  *to = 0;
  const size_t halves = to - from;
  for (size_t i = 0; i < halves; i += 2) from[i / 2] = from[i] << 4 | from[i + 1];
  return from + (halves + 1) / 2;
}

/* ---- the whole ------------------------------------------------------------------------------------------- */

ptrdiff_t collate(value letters, bytes p, size_t n, uint8_t *key) {
  if (Wosize_val(letters) == 0) return -1;
  const bytes rules = (bytes)String_val(Field(letters, RULES)), ascii = (bytes)String_val(Field(letters, PAGES)), end = p + n;
  uint8_t *const top = key + key_room(n);
  making m = { key, top, 0, 0 };
  for (;;) {
    if (!m.shared) p = add_ascii(&m, ascii, p, end);
    if (p == end) break;
    const letter l = letter_at(letters, p, end);
    if (!(l.known & SEVERAL) && is_alone(letters, l.known, p + l.size, end)) {
      add(&m, load64(l.at));
      p += l.size;
    } else if (rules[NUMBERS] && is_digit(*p)) {
      if (!(p = add_number(&m, p, end, rules[LOW]))) return -1;
    } else {
      const part it = part_at(letters, p, end);
      if (it.size == 0) return -1;
      for (uint32_t i = 0; i < it.count; i++) add(&m, load64(it.at + 8 * i));
      p += it.size;
    }
  }
  uint8_t *to = m.to;
  const size_t elements = (top - m.others) / 4;
  if (rules[LEVELS] >= 2) {
    const row usual = { 0x05, 0x45, 33, 0x25 };
    *to++ = 1;
    if (m.accents) to = rules[BACKWARDS] ? put_level(to, m.others, 4, elements, 0, 1, usual) : put_level(to, top - 4, -4, elements, 0, 1, usual);
    else if (elements) to = put_row(to, elements, usual, 0);
  }
  if (rules[CASES]) {
    *to++ = 1;
    to = put_cases(to, top - 4, elements, rules[CASES] == CAPITAL_FIRST);
  }
  if (rules[LEVELS] == 3) {
    *to++ = 1;
    to = put_level(to, top - 4, -4, elements, 2, 0, (row){ rules[LOW], rules[HIGH], rules[MOST], rules[LOW] + rules[MOST] - 1 });
  }
  return to - key;
}

size_t first_letter(value letters, bytes p, size_t n, bytes other, size_t other_size, uint8_t *key) {
  if (Wosize_val(letters) == 0 || n == 0) return 0;
  const letter l = letter_at(letters, p, p + n);
  const part first = l.known & SEVERAL || !is_alone(letters, l.known, p + l.size, p + n) ? part_at(letters, p, p + n) : (part){ l.at, 1, l.size };
  if (first.size == 0 || first.count == 0) return 0;
  const size_t size = first.at[KNOWN] & SIZE;
  memcpy(key, first.at, 4);
  return size > 0 && memcmp(key, other, size < other_size ? size : other_size) != 0 ? size : 0;
}

/* the size of the key that it has written, or -1 */
value burrow_sort_key(value letters, value text, value key) {
  const size_t n = caml_string_length(text);
  return Val_long(caml_string_length(key) < key_room(n) ? -1 : collate(letters, (bytes)String_val(text), n, Bytes_val(key)));
}
