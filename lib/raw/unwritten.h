/* Values whose keys only OCaml can write: code with a scope, a very long text under a collation, or a letter there that C has not seen yet. Hardly any value is
   one of these. So all goes on as if there were none, and then once more with the keys that OCaml has written. */

#ifndef BURROW_UNWRITTEN_H
#define BURROW_UNWRITTEN_H

#include <caml/mlvalues.h>

#include "batch.h"
#include "buffer.h"

/* a value, and where its key is among the answers. [is_sorted]: by Collation.sorted, for which a symbol is no text. */
typedef struct { slot value; int is_sorted; size_t at, size; } wanted_key;

typedef struct {
  buffer asked, answers;   /* the values, and what OCaml has written of them */
  uint32_t answered, turn; /* so many have one, and here is the next one that is wanted */
} unwritten;

static inline uint32_t n_asked(const unwritten *u) { return (uint32_t)(u->asked.size / sizeof(wanted_key)); }
static inline const wanted_key *wanted_keys(const unwritten *u) { return (const wanted_key *)u->asked.at; }
static inline int ask_for(unwritten *u, const slot *v, int is_sorted) {
  return put(&u->asked, &(wanted_key){ .value = *v, .is_sorted = is_sorted }, sizeof(wanted_key));
}
static inline int ask(unwritten *u, const slot *v) { return ask_for(u, v, 0); }
static inline void forget_answers(unwritten *u) { u->asked.size = u->answers.size = u->answered = u->turn = 0; }
static inline void forget_unwritten(unwritten *u) { free(u->asked.at); free(u->answers.at); }

/* The answer for this value; or NULL, and it is asked for. They come in the order in which they were asked for, but for some that C knows by now. */
const wanted_key *answer_to(unwritten *u, const slot *v, int is_sorted);

/* For OCaml, those that have no answer yet: a list of Calculate.place. */
value list_unwritten(const unwritten *u);

/* The answers: a list of texts, see Key_codec.encode. False without memory. */
int write_them(unwritten *u, value keys);

#endif
