/* How OCaml gets a value that lies elsewhere: a Calculate.state. */

#ifndef BURROW_STATE_H
#define BURROW_STATE_H

#include "heap.h"

/* the words of a Place, and with those of a link in a list and the headers */
enum { PLACE = 3, LINK = 3, OF_VALUE = LINK + PLACE + 1 };

static inline value place_of(heap *h, raw v) {
  value p = block(h, PLACE, 0);
  Field(p, 0) = Val_long((intnat)v.at);
  Field(p, 1) = Val_long(v.size);
  Field(p, 2) = Val_long(v.type);
  return p;
}

#endif
