/* What lib/lmdb/memory.c does, until it is told that there is no more. */

#include <errno.h>
#include <limits.h>
#include <stdatomic.h>

#define CAML_NAME_SPACE
#include <caml/mlvalues.h>

#include "memory.h"

#undef malloc
#undef calloc
#undef realloc
#undef strdup

static _Atomic long left = LONG_MAX; /* so many times there still is some */
static _Atomic long missing;         /* so often there was none */
static _Atomic int for_good;

static int none(void) {
  const long n = atomic_fetch_sub(&left, 1);
  if (n > 0 || (n < 0 && !for_good)) return 0;
  missing++;
  errno = ENOMEM;
  return 1;
}

void *burrow_malloc(size_t size) { return none() ? NULL : malloc(size); }
void *burrow_calloc(size_t n, size_t size) { return none() ? NULL : calloc(n, size); }
void *burrow_realloc(void *at, size_t size) { return none() ? NULL : realloc(at, size); }
char *burrow_strdup(const char *text) { return none() ? NULL : strdup(text); }

value scarce_after(value times, value and_later) {
  missing = 0;
  for_good = Bool_val(and_later);
  left = Long_val(times);
  return Val_unit;
}

value scarce_enough(value unit) {
  for_good = 0;
  left = LONG_MAX;
  return Val_long(missing);
}
