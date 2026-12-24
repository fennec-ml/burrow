/* What groups become: documents, which are written only if somebody needs them. Whoever goes on with the groups has a source like any other, and reads
   nothing but the fields that are asked for, where the group has them. */

#ifndef BURROW_GROUPED_H
#define BURROW_GROUPED_H

#include "found.h"
#include "group.h"

typedef struct grouped grouped;

/* These groups by so many keys, each a document with the [outputs] of a Calculation.t. Of that the fields at these [paths] are asked for, an array of
   Path.t or 0, and the first ones decide. All of this stays where it is, as does [to], an arena of the one who asks. NULL without memory. */
grouped *grouped_of(sequence *groups, uint32_t n_by, value outputs, value paths, uint32_t deciding, arena **to);
void forget_grouped(grouped *g);
source *source_of(grouped *g);
const record *const *records_in(const grouped *g); /* the groups that are the rows of its last batch */

/* Or nothing but the documents, as many as can be read at once and GIVEN at most, which are gone when the next ones come. There are none at the end. It
   answers 0, or what went wrong. */
int next_written(grouped *g, item *found, uint32_t *n);
/* whether there are arrays in them, of which one can have more bytes than others should wait for */
int have_arrays(const grouped *g);

#endif
