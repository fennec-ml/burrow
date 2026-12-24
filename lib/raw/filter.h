/* Selectors on documents in a file: Matcher.passes, without decoding anything. */

#ifndef BURROW_FILTER_H
#define BURROW_FILTER_H

#include "bson.h"
#include "raw.h"

/* MAYBE is for what only OCaml knows: shapes on the earth, expressions, patterns that are more than a text, decimals, and what nobody
   asks often. */
enum answer { NO, YES, MAYBE };

/* [test] is a Selector.test. To [work] is added how much there was to do: fields, elements and conditions that were looked at, a hundred of
   which take about a microsecond. A document with very many values can meet very many conditions, and nothing here lets other domains go on.
   So everything is MAYBE once that is TOO_MUCH, and OCaml, which does, begins anew with these documents. */
enum { TOO_MUCH = 1 << 18 };
enum answer passes(value test, raw doc, size_t *work);

/* The same for a test of one field, an At or a Value, if what the document has there was found before. */
struct slot;
enum answer passes_with(value test, const struct slot *found, size_t *work);

#endif
