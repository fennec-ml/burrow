/* Values as bytes that sort as the values do: Key_codec.encode, byte for byte. */

#ifndef BURROW_KEY_H
#define BURROW_KEY_H

#include "path.h"

/* [plain]: of the collation that texts go by, or 0. It is a value of OCaml's, and good for the call that has set it. */
typedef struct { uint8_t *at; size_t size, room; value plain; } buffer;

/* What these answer is whether they could: not for decimals, in broken documents or too deep in one, for texts that [collate] does not
   know, and without memory. */

int put(buffer *b, const void *p, size_t n);
int encode(buffer *b, raw v);

/* what goes down has all its bytes turned around */
void turn_around(buffer *b, size_t from);

/* What comes behind the value at p, whose bytes are all turned around if [turn] is 255 and not 0. NULL if it does not end, or is
   nested too deeply. */
bytes behind(bytes p, bytes end, uint8_t turn);

/* What a sort goes by: of each field the least value at its path, or the greatest and all bytes turned around. Which elements
   belong together, if there are arrays in two fields, and what a number in a path means in one, is for Path.tuples to say. */
int encode_for_sort(buffer *b, value fields, raw doc);

#endif
