/* A machine that runs JavaScript: a runtime of QuickJS, with a stack and a memory of its own.

   Whatever runs in it stops now and then, wherever it is, so that others can go on, and goes on when it is told to. Nobody has to tell it that it is to end:
   who does not let it go on gives its memory back, all at once. So it is with what it could not go on with itself. When there is no memory for it, it sees
   nothing of that, and no mistake in it ends the process. */

#ifndef BURROW_MACHINE_H
#define BURROW_MACHINE_H

#include <stdint.h>

#include "stack.h"

struct JSContext;
struct JSRuntime;

typedef struct machine machine;

/* a piece of its memory */
typedef struct block { struct block *next, *before; size_t size, unused; } block;

enum state {
  READY,     /* it did what it was to do */
  STOPPED,   /* in the middle of it, for others */
  TOO_LARGE, /* it may not have more memory, or there is none */
  FAULTY     /* there was a mistake in it that ends other programs */
};

struct machine {
  struct JSRuntime *runtime;
  struct JSContext *context;
  enum state state;
  void (*work)(machine *); /* what it does when it goes on from READY */
  void *within, *without;  /* where both stacks were left */
  block memory;            /* a ring */
  size_t size, most;       /* of that */
  uint64_t since, looked;  /* in nanoseconds: when it went on, or 0 before anybody looked, and when somebody did last */
  int turns, *left;        /* until the next time: at first, and where they are counted */
  size_t longest;          /* of the pieces of its memory, for which a turn can take long */
  size_t worked;           /* what it went through since then without counting turns, in bytes */
  void *more;              /* what others keep with it */
  const void *begun;                  /* while it reads: where the last statement begins, */
  const char *statement, *expression; /* the last one that stands in a function by itself, and the last one that is only an expression */
} __attribute__((aligned(16)));

/* One with nothing in it yet, or NULL without memory. Who is neither READY nor STOPPED can only be ended. */
machine *burrow_machine(size_t most);
long burrow_machines(void); /* how many there are */
enum state burrow_work(machine *m, void (*work)(machine *));
enum state burrow_go_on(machine *m);
void burrow_end(machine *m);

/* ---- for what runs in it ----------------------------------------------------------------- */

extern const struct JSMallocFunctions burrow_memory;

/* the one that this runs in */
static inline machine *this_machine(void) { return (machine *)end_of_stack() - 1; }

/* Lets others go on if it is time for that, and says after how many turns of a loop to ask again. */
int burrow_look(void);

/* The same after so many bytes, for loops that have no other way to count. */
static inline void burrow_worked(size_t bytes) {
  machine *m = this_machine();
  if ((m->worked += bytes) > 1 << 19) m->worked = 0, burrow_look();
}

/* The same for a loop over the parts of something, however long that is, before it comes to the one with this number. It can take two of them at once. */
static inline void burrow_passed(size_t i) { if ((i & 0x3ffe) == 0 && i > 1) burrow_worked(1 << 16); }

_Noreturn void burrow_broken(void);

#endif
