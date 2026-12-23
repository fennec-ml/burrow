/* Values as bytes that sort as the values do: Key_codec.encode, byte for byte. */

#ifndef BURROW_KEY_H
#define BURROW_KEY_H

#include "buffer.h"
#include "path.h"

/* What these answer is whether they could: not for decimals, in broken documents or too deep in one, for texts that [collate] does not
   know, and without memory. Texts go by the collation that has this [letters], if it is not 0. */

int encode(buffer *b, raw v, value letters);

/* what goes down has all its bytes turned around */
void turn_around(buffer *b, size_t from);

/* What comes behind the value at p, whose bytes are all turned around if [turn] is 255 and not 0. NULL if it does not end, or is
   nested too deeply. */
bytes behind(bytes p, bytes end, uint8_t turn);

/* Whether a value that begins with this byte is null, or stands for nothing: a key does not tell them apart. */
static inline int is_null(uint8_t first, uint8_t turn) { return (first ^ turn) == 2 || (first ^ turn) == 3; }

/* What a sort goes by: of each field the least value at its path, or the greatest and all bytes turned around. Which elements
   belong together, if there are arrays in two fields, and what a number in a path means in one, is for Path.tuples to say. */
int encode_for_sort(buffer *b, value fields, raw doc, value letters);

#endif
