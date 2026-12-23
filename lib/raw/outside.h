/* Values of OCaml outside of its heap: copies that nobody moves or collects. What a calculation asks is copied once, when it begins, and can then be
   read for as long as it takes, by any thread. */

#ifndef BURROW_OUTSIDE_H
#define BURROW_OUTSIDE_H

#include "arena.h"
#include "bson.h"

/* The value with all that is in it, or 0 without memory. Functions in it and what is still to be computed are () there, and [other] is wherever [known]
   was. */
value outside(value v, value known, value other, arena **all);

#endif
