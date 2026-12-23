/* Values as bytes that sort as the values do: Key_codec.encode, byte for byte. */

#ifndef BURROW_KEY_H
#define BURROW_KEY_H

#include "bson.h"
#include "raw.h"

typedef struct { uint8_t *at; size_t size, room; } buffer;

/* What these answer is whether they could: not for decimals, in broken documents or too deep in one, and without memory. */

int encode(buffer *b, raw v);

/* What comes behind the value at p, whose bytes are all turned around if [turn] is 255 and not 0. NULL if it does not end, or is
   nested too deeply. */
bytes behind(bytes p, bytes end, uint8_t turn);

/* What a sort goes by: of each field the least value at its path, or the greatest and all bytes turned around. Which elements
   belong together, if there are arrays in two fields, and what a number in a path means in one, is for Path.tuples to say. */
int encode_for_sort(buffer *b, value fields, raw doc);

int has_number(value path);

/* All values at a path, as Path.keys has them: ABSENT is among them, and EMPTY for what is in an empty array. */
enum { ABSENT = 0x00, EMPTY = 0x80 };
int values_at(value path, raw v, int (*visit)(void *, raw), void *context);

#endif
