#include "room.h"

#include <pthread.h>

#include "held.h"

/* Who needs less gets as much as this, so what one of them has left is enough for any other. */
enum { USUAL = 1 << 16 };

static pthread_key_t kept;
static int is_there;

/* what a thread keeps goes with it */
static void begin(void) { is_there = pthread_key_create(&kept, free) == 0; }

void *take_room(size_t size) {
  static pthread_once_t once = PTHREAD_ONCE_INIT;
  if (size > USUAL) return malloc(size);
  pthread_once(&once, begin);
  void *at = is_there ? pthread_getspecific(kept) : NULL;
  if (!at) return malloc(USUAL);
  pthread_setspecific(kept, NULL);
  return at;
}

void leave_room(void *at, size_t size) {
  if (size > USUAL || !is_there || pthread_getspecific(kept) || pthread_setspecific(kept, at)) free(at);
}
