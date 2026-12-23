/* Selectors on documents in a file: Matcher.passes, without decoding anything. */

#ifndef BURROW_FILTER_H
#define BURROW_FILTER_H

#include "bson.h"
#include "raw.h"

/* MAYBE is for what only OCaml knows: places on the earth, expressions, most patterns, decimals. */
enum answer { NO, YES, MAYBE };

/* [test] is a Matcher.test */
enum answer passes(value test, raw doc);

#endif
