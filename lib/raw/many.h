/* A calculation by several threads, where one would take long. What comes of it is the same to the last digit, and in the same order.

   The documents are cut into pieces, and each thread reads one piece after the other: which rows count, and what their keys are. The groups are in parts, and
   the hash of its key says to which part a row belongs. So a piece leaves its rows bound together by parts, and each part takes what is bound for it from one
   piece after the other, in the order of the pieces. That is done by one thread at a time, but the parts are there side by side. So each group gets its rows
   in the order in which one thread alone would have given them to it. */

#ifndef BURROW_MANY_H
#define BURROW_MANY_H

#include "group.h"
#include "portion.h"

typedef struct many many;

/* All that the scan leads to is calculated, from the beginning on. So many threads at most help whoever goes on with it, once they are called. [asked] and the
   [folds] stay where they are, and the scan until [end_reading]. There is no collation: its letters are in the heap. NULL if it is better done by one, or without
   memory. */
many *many_of(const inquiry *asked, const fold *folds, uint32_t n_folds, scan *of, uint32_t helpers);
void call_others(many *m);
void forget_many(many *m);

/* The caller helps for a while, and then OCaml can let others go on; the threads do so meanwhile. The answer is that of bring_on, but for TO_GROUP, and who is
   to be asked is in these. When it goes on, the answer has to be there.
   OCaml is not asked in the order of the documents. So if a mistake is the answer it says so and keeps it, unless that is 0, and goes on: it may come to one in
   an earlier document, which counts instead. WRONG: all before the last one that it has kept is read, and so that is the first. */
enum next go_on_with_many(many *m, int *rc);
portion *portion_in_question(many *m);
unwritten *unwritten_in_question(many *m);
int answer_is_mistake(many *m);

/* Nobody reads any more: after AT_END it is so, and if OCaml has given up it has to be before the scan is closed. */
void end_reading(many *m);

size_t arrived_in(const many *m);
groups *const *groups_in(const many *m, uint32_t *n);

#endif
