#include "memory.h"

#undef malloc
#undef calloc
#undef realloc
#undef strdup

void *burrow_malloc(size_t size) { return malloc(size); }
void *burrow_calloc(size_t n, size_t size) { return calloc(n, size); }
void *burrow_realloc(void *at, size_t size) { return realloc(at, size); }
char *burrow_strdup(const char *text) { return strdup(text); }
