/* Values as bytes that sort as the values do: Key_codec.encode, byte for byte. */

#ifndef BURROW_KEY_H
#define BURROW_KEY_H

#include "bson.h"
#include "raw.h"

typedef struct { uint8_t *at; size_t size, room; } buffer;

/* What these answer is whether they could: not for decimals, in broken documents, and without memory. */

int encode(buffer *b, raw v);

/* What a sort goes by: the least value at the path, or the greatest and all bytes turned around */
int encode_for_sort(buffer *b, value path, int down, raw doc);

/* All values at a path, as Path.keys has them: ABSENT is among them, and EMPTY for what is in an empty array. */
enum { ABSENT = 0x00, EMPTY = 0x80 };
int values_at(value path, raw v, int (*visit)(void *, raw), void *context);

#endif
