/* Selectors on documents in a file: Matcher.passes, without decoding anything. */

#ifndef BURROW_FILTER_H
#define BURROW_FILTER_H

#include "bson.h"
#include "raw.h"

/* MAYBE is for what only OCaml knows: shapes on the earth, expressions, patterns that are more than a text, decimals, and what nobody
   asks often. */
enum answer { NO, YES, MAYBE };

/* [test] is a Selector.test */
enum answer passes(value test, raw doc);

#endif
