/* Making many small blocks. The young generation gives a piece of memory at once, and it is filled with blocks one after
   the other, as compiled OCaml does for all the blocks that an expression makes. Whatever is not a root is lost by [room]. */

#ifndef BURROW_HEAP_H
#define BURROW_HEAP_H

#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/memory.h>

#include "bson.h"
#include "raw.h"

typedef struct { value *from, *at, *end; } heap;

/* the words of the largest piece: nobody can have more at once */
enum { PIECE = Max_young_wosize + 1 };

/* so many words, with the headers, or as many as one piece has */
static inline void begin(heap *h, size_t words) {
  if (words > Max_young_wosize) words = Max_young_wosize;
  h->from = h->at = (value *)caml_alloc_small(words, Abstract_tag) - 1;
  h->end = h->at + words + 1;
}

/* [words] are what is needed now, [all] what is known to follow */
static inline void room(heap *h, size_t words, size_t all) {
  if (h->end - h->at >= (ptrdiff_t)words) return;
  if (words > PIECE) caml_fatal_error("burrow: a piece of %zu words", words);
  begin(h, all < words ? words : all);
}

/* whether it is a block in this piece, which can be changed without telling the collector */
static inline int is_in(const heap *h, value v) { return (value *)v >= h->from && (value *)v < h->at; }

static inline value block(heap *h, size_t words, int tag) {
  value *b = h->at;
  b[0] = (value)(((uintnat)words << 10) | (uintnat)tag);
  h->at = b + words + 1;
  return (value)(b + 1);
}

/* a tuple of two, or one more in front of a list; both are roots, for room may have to be made first */
#define cell(h, a, b, left) (room(h, 3, 3 * ((size_t)(left) + 1)), block2(h, 0, a, b))

static inline value block1(heap *h, int tag, value a) { value v = block(h, 1, tag); Field(v, 0) = a; return v; }
static inline value block2(heap *h, int tag, value a, value b) { value v = block(h, 2, tag); Field(v, 0) = a; Field(v, 1) = b; return v; }
static inline value number(heap *h, double f) { value v = block(h, 1, Double_tag); memcpy((void *)v, &f, 8); return v; }

extern const struct custom_operations caml_int64_ops; /* the runtime's */

static inline value int64(heap *h, int64_t n) {
  value v = block(h, 2, Custom_tag);
  Custom_ops_val(v) = &caml_int64_ops;
  Int64_val(v) = n;
  return v;
}

/* ---- strings: their last word has zeros behind the text, and how many of them in its last byte ------------- */

static inline size_t string_words(size_t n) { return n / 8 + 1; }

/* the last word of a string of n bytes; nothing is read behind [end] */
static inline uint64_t last_word(bytes p, size_t n, bytes end) {
  uint64_t w = 0;
  size_t left = n % 8;
  p += n - left;
  if (end - p >= 8) w = load64(p);
  else { memcpy(&w, p, left); w = little64(w); }
  return little64((w & ((1ull << (8 * left)) - 1)) | (uint64_t)(7 - left) << 56);
}

static inline value string(heap *h, bytes p, size_t n, uint64_t last) {
  size_t w = n / 8;
  uint64_t *s = (uint64_t *)block(h, w + 1, String_tag);
  if (w > 8) memcpy(s, p, 8 * w);
  else for (size_t i = 0; i < w; i++) memcpy(&s[i], p + 8 * i, 8);
  s[w] = last;
  return (value)s;
}

static inline int is_string(value v, bytes p, size_t n, uint64_t last) {
  const uint64_t *s = (const uint64_t *)v;
  size_t w = n / 8;
  if (Wosize_val(v) != w + 1 || s[w] != last) return 0;
  for (size_t i = 0; i < w; i++)
    if (memcmp(&s[i], p + 8 * i, 8)) return 0;
  return 1;
}

#endif
