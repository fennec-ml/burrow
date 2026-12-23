/* MongoDB's order between a value in a file and one of OCaml's, as Bson.compare has it. */

#ifndef BURROW_COMPARE_H
#define BURROW_COMPARE_H

#include "bson.h"
#include "raw.h"

/* instead of -1, 0 or 1, where only OCaml knows: for decimals, and in broken documents */
enum { UNKNOWN = 2 };

int compare(raw a, value b);
int raw_rank(int type);
int value_rank(value v);

/* the parts of it that others need */
int compare_long_double(int64_t n, double f);
static inline int compare_long(int64_t a, int64_t b) { return (a > b) - (a < b); }
static inline int compare_double(double a, double b) { return a == b ? 0 : a < b ? -1 : a > b ? 1 : (a == a) - (b == b); }

#endif
