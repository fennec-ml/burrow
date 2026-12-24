/* OCaml's collector knows nothing of the memory that queries hold here, so it is counted: how much more of it a thread has taken than
   given back. */

#ifndef BURROW_HELD_H
#define BURROW_HELD_H

#include <stdint.h>
#include <stdlib.h>

/* for GCC these say of their functions that they are like malloc, by its name, which is another one below */
#include <caml/memory.h>
#include <caml/misc.h>

#if defined(__APPLE__)
#include <malloc/malloc.h>
#define malloc_usable_size malloc_size
#elif defined(__FreeBSD__)
#include <malloc_np.h>
#else
#include <malloc.h>
#endif

#include "memory.h"

extern _Thread_local int64_t burrow_held;

static inline int64_t bytes_of(void *at) { return at ? (int64_t)malloc_usable_size(at) : 0; }

static inline void *held(void *at, int64_t before) {
  if (at) burrow_held += bytes_of(at) - before;
  return at;
}

static inline void give_back(void *at) {
  if (!at) return;
  burrow_held -= bytes_of(at);
  free(at);
}

static inline void *held_more(void *at, size_t size) {
  const int64_t before = bytes_of(at);
  return held(burrow_realloc(at, size), before);
}

#undef malloc
#undef calloc
#undef realloc
#define malloc(size) held(burrow_malloc(size), 0)
#define calloc(n, size) held(burrow_calloc(n, size), 0)
#define realloc(at, size) held_more(at, size)
#define free(at) give_back(at)

#endif
