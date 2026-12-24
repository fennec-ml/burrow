/* Expressions that are computed for many rows at once: a Query.Formula.t. Nobody changes that. What changes while one computes is in a frame: everybody has one of
   their own, and several can compute the same formula. */

#ifndef BURROW_FORMULA_H
#define BURROW_FORMULA_H

#include "keys.h"

typedef struct formula formula;
typedef struct frame frame;

/* One that nobody moves, see outside.h, with the paths of the fields of documents that it needs. NULL without memory. */
const formula *formula_of(value made, value fields, arena **all);

/* whether it needs the documents themselves, and not only fields of them */
int needs_documents(const formula *p);

/* All of it is in this arena, but for what forget_frame gives back. NULL without memory. */
frame *frame_of(const formula *p, arena **all);
void forget_frame(frame *f);

/* From now on it computes for the rows of this batch that are [chosen]. Both stay where they are for as long. False without memory. */
int compute_for(frame *f, const batch *b, const uint64_t *chosen);

/* Goes on with that. DONE: all rows before [*until] have their values, and these are there until the next call. Those are all rows, unless so many have too much
   memory, and then the same call goes on with the others. PAUSE: it has taken long enough, and the same call goes on as well. */
enum outcome compute(frame *f, value letters, uint32_t *until);

/* The values of the expression with this number, in slots. Where only OCaml knows one it is ODD. None is INSIDE. */
vector *computed(frame *f, uint32_t expression);

#endif
