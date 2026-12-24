/* Documents as OCaml's values, see Raw.decode. */

#ifndef BURROW_DECODE_H
#define BURROW_DECODE_H

#include <caml/mlvalues.h>

/* Path.tree, but for a block of it */
#define Nothing Val_int(0)
#define All Val_int(1)

/* The value of this type that lies there, or what is [wanted] of it. Null, which it can be, also if Codec has to make it. */
value burrow_raw_decode(value names, value at, value size, value type, value wanted);

#endif
