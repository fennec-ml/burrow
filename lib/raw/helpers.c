#include "helpers.h"

#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <time.h>

enum { STACK = 1 << 19, SOME_SECONDS = 5 };

static pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t called = PTHREAD_COND_INITIALIZER, gone = PTHREAD_COND_INITIALIZER;
static work *works; /* all for which somebody was called and not sent home */
static _Atomic uint32_t n_works;
static uint32_t threads, idle;

/* Each work has a thread of its own that has called. What is left of the processors is for all of them alike. */
static uint32_t share_of(const work *w) {
  const uint32_t all = atomic_load_explicit(&n_works, memory_order_relaxed), processors = w->most + 1;
  return all < 2 ? w->most : all < processors ? (processors - all) / all : 0;
}

static uint32_t there(const work *w) { return atomic_load_explicit(&w->there, memory_order_relaxed); }
int are_too_many(const work *w) { return there(w) > share_of(w); }

static work *in_need(void) {
  work *found = NULL;
  for (work *w = works; w; w = w->next) if (w->is_wanting && there(w) < share_of(w) && (!found || there(w) < there(found))) found = w;
  return found;
}

static void *live(void *none);

/* One more, if nobody is idle: it starts the next one itself. No signal is for them. */
static void start(const work *w) {
  pthread_attr_t with;
  pthread_t thread;
  sigset_t all, before;
  if (idle > 0 || threads >= w->most) return;
  threads++;
  sigfillset(&all);
  pthread_sigmask(SIG_SETMASK, &all, &before);
  pthread_attr_init(&with);
  pthread_attr_setdetachstate(&with, PTHREAD_CREATE_DETACHED);
  pthread_attr_setstacksize(&with, STACK);
  if (pthread_create(&thread, &with, live, NULL)) threads--;
  pthread_attr_destroy(&with);
  pthread_sigmask(SIG_SETMASK, &before, NULL);
}

static void *live(void *none) {
  pthread_mutex_lock(&mutex);
  for (;;) {
    work *w = in_need();
    if (w) {
      atomic_fetch_add_explicit(&w->there, 1, memory_order_relaxed);
      if (in_need()) start(w);
      pthread_mutex_unlock(&mutex);
      const int more = w->help(w);
      pthread_mutex_lock(&mutex);
      if (!more) w->is_wanting = 0;
      if (atomic_fetch_sub_explicit(&w->there, 1, memory_order_relaxed) == 1) pthread_cond_broadcast(&gone);
      continue;
    }
    struct timespec until;
    clock_gettime(CLOCK_REALTIME, &until);
    until.tv_sec += SOME_SECONDS;
    idle++;
    const int rc = pthread_cond_timedwait(&called, &mutex, &until);
    idle--;
    if (rc == ETIMEDOUT && !in_need()) break;
  }
  threads--;
  pthread_mutex_unlock(&mutex);
  return none;
}

/* ---- a fork takes none of them along --------------------------------------------------------------------------------- */

static void before_fork(void) { pthread_mutex_lock(&mutex); }
static void after_fork(void) { pthread_mutex_unlock(&mutex); }
static void in_child(void) {
  for (work *w = works; w; w = w->next) w->is_lost = 1;
  works = NULL;
  threads = idle = 0;
  atomic_store(&n_works, 0);
  pthread_cond_init(&called, NULL);
  pthread_cond_init(&gone, NULL);
  pthread_mutex_init(&mutex, NULL);
}

static void look_after_forks(void) { pthread_atfork(before_fork, after_fork, in_child); }

/* ---- for others ------------------------------------------------------------------------------------------------------------ */

void call_helpers(work *w) {
  static pthread_once_t once = PTHREAD_ONCE_INIT;
  pthread_once(&once, look_after_forks);
  if (w->is_lost) return;
  pthread_mutex_lock(&mutex);
  if (!w->is_known) {
    w->is_known = 1;
    w->next = works;
    works = w;
    atomic_fetch_add_explicit(&n_works, 1, memory_order_relaxed);
  }
  w->is_wanting = 1;
  if (there(w) < share_of(w)) {
    pthread_cond_broadcast(&called);
    start(w);
  }
  pthread_mutex_unlock(&mutex);
}

void send_home(work *w) {
  if (!w->is_known || w->is_lost) return;
  pthread_mutex_lock(&mutex);
  work **at = &works;
  while (*at != w) at = &(*at)->next;
  *at = w->next;
  atomic_fetch_sub_explicit(&n_works, 1, memory_order_relaxed);
  while (there(w) > 0) pthread_cond_wait(&gone, &mutex);
  w->is_known = 0;
  if (works) pthread_cond_broadcast(&called); /* there are more for the others now */
  pthread_mutex_unlock(&mutex);
}
