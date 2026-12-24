#define _GNU_SOURCE
#include "machine.h"

#include <stdatomic.h>
#include <stdlib.h>
#include <time.h>

#include "quickjs/quickjs.h"

static inline uint64_t now(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (uint64_t)t.tv_sec * 1000000000 + (uint64_t)t.tv_nsec;
}

/* ---- to and fro -------------------------------------------------------------------------- */

static void leave(machine *m, enum state state) {
  m->state = state;
  burrow_go_over(&m->within, m->without);
}

static void run(void) {
  machine *m = this_machine();
  for (;;) {
    m->work(m);
    leave(m, READY);
  }
}

enum state burrow_go_on(machine *m) {
  m->since = 0;
  burrow_go_over(&m->without, m->within);
  return m->state;
}

enum state burrow_work(machine *m, void (*work)(machine *)) {
  m->work = work;
  return burrow_go_on(m);
}

static _Noreturn void leave_for_ever(machine *m, enum state state) { for (;;) leave(m, state); }
_Noreturn void burrow_broken(void) { leave_for_ever(this_machine(), FAULTY); }

/* ---- time ---------------------------------------------------------------------------------- */

/* It is asked in each turn of its loops, and looks at the clock every tenth of a millisecond or so. A turn can also go once through a long list or text: the
   longer it has one, the fewer turns there are to the next look. */
enum { OFTEN = 50000, SELDOM = 200000 /* nanoseconds */, MOST = 1 << 14 /* turns */, THROUGH = 1 << 25, LONG = 1 << 16 /* bytes */ };

static void has_so_long(machine *m, size_t size) {
  if (size <= m->longest) return;
  m->longest = size;
  if (m->left && *m->left > (int)(THROUGH / size)) *m->left = (int)(THROUGH / size);
}

int burrow_look(void) {
  machine *m = this_machine();
  uint64_t at = now(), took = at - m->looked;
  if (m->since == 0) m->since = at;
  else if (took < OFTEN) m->turns = m->turns < MOST ? 2 * m->turns : MOST;
  else if (took > SELDOM) m->turns = (int)(m->turns * (uint64_t)SELDOM / took);
  if (m->longest && m->turns > (int)(THROUGH / m->longest)) m->turns = (int)(THROUGH / m->longest);
  if (m->turns < 1) m->turns = 1;
  if (at - m->since > SELDOM / 2) {
    leave(m, STOPPED);
    m->since = at = now();
  }
  m->looked = at;
  if (m->left) *m->left = m->turns;
  return m->turns;
}

/* ---- memory -------------------------------------------------------------------------------- */

/* it has room for [size] more, or that was its last wish */
static inline void need(machine *m, size_t size) { if (size > m->most - m->size) leave_for_ever(m, TOO_LARGE); }

static inline void *join(machine *m, block *b, size_t size) {
  if (!b) leave_for_ever(m, TOO_LARGE);
  b->size = size;
  b->next = m->memory.next;
  b->before = &m->memory;
  b->next->before = b->before->next = b;
  m->size += size;
  if (size > LONG) has_so_long(m, size);
  return b + 1;
}

static inline void part(machine *m, block *b) {
  b->next->before = b->before;
  b->before->next = b->next;
  m->size -= b->size;
}

static void *get(void *of, size_t size) { need(of, size); return join(of, malloc(sizeof(block) + size), size); }

/* QuickJS has seen to it that this is no more than a number can be */
static void *get_zeros(void *of, size_t n, size_t size) { need(of, n * size); return join(of, calloc(1, sizeof(block) + n * size), n * size); }

static void give(void *of, void *at) {
  if (!at) return;
  block *b = (block *)at - 1;
  part(of, b);
  free(b);
}

static void *get_more(void *of, void *at, size_t size) {
  if (!at) return get(of, size);
  block *b = (block *)at - 1;
  if (size > b->size) need(of, size - b->size);
  part(of, b);
  block *moved = realloc(b, sizeof(block) + size);
  if (!moved) join(of, b, b->size);
  return join(of, moved, size);
}

static size_t usable(const void *at) { return at ? ((const block *)at - 1)->size : 0; }

const JSMallocFunctions burrow_memory = { get_zeros, get, give, get_more, usable };

static atomic_long living;
long burrow_machines(void) { return atomic_load(&living); }

machine *burrow_machine(size_t most) {
  void *end = burrow_stack(sizeof(machine));
  if (!end) return NULL;
  machine *m = end;
  *m = (machine){ .most = most, .turns = 1, .memory = { .next = &m->memory, .before = &m->memory } };
  m->within = burrow_begin_on(end, run);
  atomic_fetch_add(&living, 1);
  return m;
}

void burrow_end(machine *m) {
  if (!m) return;
  for (block *b = m->memory.next, *next; b != &m->memory; b = next) next = b->next, free(b);
  burrow_give_stack_back(m);
  atomic_fetch_sub(&living, 1);
}
