/* Room for what a question opens and closes again. The heap takes nearly as long to find it and to take it back as is taken for all else that is done there.
   So a thread keeps the piece that it has left last for what it opens next. */

#ifndef BURROW_ROOM_H
#define BURROW_ROOM_H

#include <stddef.h>

#include "names.h"

void *take_room(size_t size);           /* NULL without memory */
void leave_room(void *at, size_t size); /* as much as was taken */

#endif
