/* What a projection shows of a document, copied from where that lies: Projection.apply for one that computes nothing. Whatever is odd is left to
   OCaml. */

#ifndef BURROW_SHOWN_H
#define BURROW_SHOWN_H

#include "bson.h"
#include "raw.h"

/* What becomes of a field: it stays, or goes, or some of what is INSIDE of it does; or of an array so many elements, or the first one that meets something. */
enum { STAYS, GOES, INSIDE, SOME, FIRST };

typedef struct {
  uint64_t start, mask; /* the first bytes of the name, and which of them count */
  value name;
  uint32_t size;
  uint8_t becomes, cut; /* cut: the first array from here on has only the element that made the document match */
  union {
    struct { uint32_t from, count; } parts; /* INSIDE */
    struct { int32_t skip, most; } some;
    value inner; /* FIRST, a Selector.inner */
  };
} part;

/* The parts of a projection in one piece: first those of the document, and those of what is inside of something behind them. It is good as long as OCaml's
   collector has not run. */
enum { PARTS = 128 };
typedef struct { value places; int others, firsts, cuts; uint32_t count, used; part parts[PARTS]; } shown;

/* [v] is a Shown.t. False if it is more than that. */
int read_shown(shown *s, value v);

/* Puts there what is shown of the document, and says how many bytes that are. If there is no room for them, or OCaml has to do it, it is one of these. To [work]
   is added how much there was to do. */
enum { NO_ROOM = -1, NOT_HERE = -2 };
intnat show(const shown *s, raw document, uint8_t *at, const uint8_t *end, size_t *work);

/* The number n, which ends at this place, and where it begins. */
static inline uint8_t *digits(uint8_t *end, uintnat n) {
  do *--end = (uint8_t)('0' + n % 10); while (n /= 10);
  return end;
}

#endif
