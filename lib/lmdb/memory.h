/* All memory that the C here and in lib/raw takes comes from these. In a test another file has the place of memory.c, and lets it run out. */

#ifndef BURROW_MEMORY_H
#define BURROW_MEMORY_H

#include <stdlib.h>
#include <string.h>

void *burrow_malloc(size_t size);
void *burrow_calloc(size_t n, size_t size);
void *burrow_realloc(void *at, size_t size);
char *burrow_strdup(const char *text);

#undef strdup
#define malloc(size) burrow_malloc(size)
#define calloc(n, size) burrow_calloc(n, size)
#define realloc(at, size) burrow_realloc(at, size)
#define strdup(text) burrow_strdup(text)

#endif
