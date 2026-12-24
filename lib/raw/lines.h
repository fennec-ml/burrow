/* Many texts one behind the other in a piece of memory, to be sorted. Of each there is a line that says where it is, and has eight of its
   bytes: they decide nearly all comparisons. */

#ifndef BURROW_LINES_H
#define BURROW_LINES_H

#include "bytes.h"
#include "names.h"

typedef struct { uint64_t start; uint32_t at, size; } line;

static inline line line_of(bytes texts, size_t at, size_t size) { return (line){ first_eight(texts + at, size), (uint32_t)at, (uint32_t)size }; }

/* each with the texts that it is in */
static inline int is_before(bytes texts, const line *a, bytes others, const line *b) {
  return a->start != b->start ? a->start < b->start : compare_text(texts + a->at, a->size, others + b->at, b->size) < 0;
}

void sort_lines(bytes texts, line *lines, size_t n);

/* Brings only those to the beginning that are the first so many, one at least, with the last of them behind the others. */
void first_lines(bytes texts, line *lines, size_t n, size_t wanted);

#endif
