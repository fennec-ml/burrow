/* What a scan has found, for those who take it from there. */

#ifndef BURROW_SCAN_H
#define BURROW_SCAN_H

#include "found.h"

typedef struct scan scan;
scan *scan_of(value scan);
items *items_of(value scan);

/* The next documents to which it leads, [wanted] at most, and only those that are known to fit are [sure]: the others are to be asked. There can be none
   before the end. 0, MDB_NOTFOUND at the end, or what went wrong. */
int next_documents(scan *s, uint32_t wanted, const items **found);

#endif
