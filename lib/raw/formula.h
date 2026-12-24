/* Expressions that are computed for many rows at once: a Query.Formula.t. Nobody changes that. What changes while one computes lies on a desk: everybody has one of
   their own, and several can compute the same formula. */

#ifndef BURROW_FORMULA_H
#define BURROW_FORMULA_H

#include "keys.h"

typedef struct formula formula;
typedef struct desk desk;

/* One that nobody moves, see outside.h, with the paths of the fields of documents that it needs. NULL without memory. */
const formula *formula_of(value made, value fields, arena **all);

uint32_t count_results(const formula *p);

/* So many of them, the first ones, are gates: a row for which one is not true is left out, and has no values behind that one. */
uint32_t count_gates(const formula *p);

/* whether it needs the documents themselves, and not only fields of them */
int needs_documents(const formula *p);

/* All of it is in this arena, but for what forget_desk gives back. NULL without memory. */
desk *desk_of(const formula *p, arena **all);
void forget_desk(desk *f);

/* From now on it computes for the rows of this batch that are [chosen]. In its [fields], as their source has given them, conditions go into arrays by
   themselves; in those of the batch there can be by now what an expression makes of that. All of it stays where it is for as long. What is made for the rows
   goes to [kept] in the end, and is given back only if that is NULL. False without memory. */
int compute_for(desk *f, const batch *b, const vector *fields, const uint64_t *chosen, arena **kept);

/* Goes on with that. DONE: all rows before [*until] have their values, and these are there until the next call. Those are all rows, unless so many have too much
   memory, and then the same call goes on with the others. PAUSE: it has taken long enough, and the same call goes on as well. [*steps] get more by what it took,
   see found.h. */
enum outcome compute(desk *f, value letters, uint32_t *until, size_t *steps);

/* Nobody looks at any value any more. */
void end_computing(desk *f);

/* The values of the expression with this number, in slots. Where only OCaml knows one it is ODD. None is INSIDE. */
vector *computed(desk *f, uint32_t expression);

#endif
