/* A second stack, and going over to it and back: so C can stop in the middle of its work and go on later, even in another thread. */

#ifndef BURROW_STACK_H
#define BURROW_STACK_H

#include <stddef.h>
#include <stdint.h>

/* Addresses, and not memory: that is there where it was written to. It begins at a multiple of its size, so whoever runs on it finds its end. */
enum { STACK_SIZE = 1 << 26 };

/* The end of one, from where it grows down, with so many bytes above it for something else; NULL without memory. */
void *burrow_stack(size_t above);
void burrow_give_stack_back(void *end);

/* The first time over there begins with [run], which never returns. */
void *burrow_begin_on(void *end, void (*run)(void));

/* From here to there. It returns when somebody comes back to [from]. */
void burrow_go_over(void **from, void *to);

/* the end of the one that this runs on */
static inline void *end_of_stack(void) { return (void *)(((uintptr_t)__builtin_frame_address(0) | (STACK_SIZE - 1)) + 1); }

#endif
