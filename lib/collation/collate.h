/* The sort keys of texts, byte for byte as Sort_key.make has them, from what Letters says of the characters. */

#ifndef BURROW_COLLATE_H
#define BURROW_COLLATE_H

#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <stddef.h>

#include "bytes.h"

/* in the program the names say whose they are, for it can have functions in C of its own */
#define collate burrow_collate
#define first_letter burrow_first_letter

/* the letters of an option of a Collation.t, or 0 if there is none */
static inline value letters_of(value collation) { return Is_some(collation) ? Field(Some_val(collation), 2) : 0; }

/* a longer text is for OCaml, which lets others go on meanwhile */
enum { LONGEST_COLLATED = 1 << 18 };

/* the most that is needed for the key of a text with so many bytes, and to make it */
static inline size_t key_room(size_t n) { return 13 * n + 8; }

/* Its size, or -1 if only OCaml knows it. Here may also be that a page of the letters is not there yet: when OCaml has made this key, it is. */
ptrdiff_t collate(value letters, bytes p, size_t n, uint8_t *key);

/* Most texts differ from another one in their first letter. How much of the key that makes if it begins otherwise than [other], a key too:
   the two are in the same order then as the whole ones. If not, 0. There is room for eight bytes. */
size_t first_letter(value letters, bytes p, size_t n, bytes other, size_t other_size, uint8_t *key);

#endif
