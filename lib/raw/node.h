/* What a formula is made of, as C reads it out of a Query.Formula.t. */

#ifndef BURROW_NODE_H
#define BURROW_NODE_H

#include "among.h"
#include "condition.h"
#include "formula.h"

/* those of Formula.operator, in their order */
enum operator {
  ADD, SUBTRACT, MULTIPLY, DIVIDE, MOD, ABS, CEIL, FLOOR, ROUND, TRUNC, SQRT, EXP, LN, LOG10, LOG, POW, SIGMOID, SIN, COS, TAN, ASIN, ACOS, ATAN, ATAN2, SINH,
  COSH, TANH, ASINH, ACOSH, ATANH, TO_RADIANS, TO_DEGREES, EQUAL, DIFFERENT, LESS, AT_MOST, MORE, AT_LEAST, COMPARE, BOTH, EITHER, NOT, CHOOSE, FIRST_THERE,
  AFTER, TYPE_OF, IS_NUMBER, IS_ARRAY, SIZE_IN_BYTES, FIELD_OF, ARRAY_OF, SIZE, ELEMENT_AT, FIRST_ONE, LAST_ONE, IS_AMONG, ANY, EVERY, SUM, AVERAGE,
  LEAST_ONE, GREATEST_ONE, DEVIATION_OF_ALL, DEVIATION_OF_SOME, CLOCK_TIME, YEAR_OF, MONTH_OF, DAY_OF, HOUR_OF, MINUTE_OF, SECOND_OF, MILLISECOND_OF,
  WEEKDAY_OF, DAY_OF_YEAR, WEEK_OF, ISO_WEEKDAY_OF, ISO_WEEK_OF, ISO_YEAR_OF, START_OF, TEXT_OF_DATE, UNITS_BETWEEN
};

/* and those of Formula.node, the first one apart */
enum kind_of_node { A_CONSTANT, A_FIELD, A_PLACE, SO_FAR, OUTER, ALONG, OBJECT, CALL, A_WALK, REDUCE, MEETS, NOT_KNOWN };

/* What is done with each element: it PASSES, or it BECOMES something else. */
typedef struct { enum { PASSES_IF, BECOMES } how; uint32_t node; } step;

typedef struct { bytes at; uint32_t size; } name;

typedef struct {
  enum kind_of_node kind;
  enum operator operator;
  int level;             /* whose rows have a value of it; -1 for all, if it is constant */
  const uint32_t *parts; /* nodes that come before it */
  uint32_t n_parts;
  int field;             /* A_FIELD: -1 for the row itself */
  slot constant;
  value path;            /* ALONG, MEETS */
  const name *names;     /* OBJECT: of each part */
  const among *among;    /* IS_AMONG: the constants among which it is, unless one of them has no short key, and how many there are */
  uint32_t n_among;
  uint32_t over, walk;   /* A_WALK, REDUCE: a level, and which of the walks over it */
  const step *steps;
  uint32_t n_steps, of_each; /* what it does with each element, and the node with what comes of that */
  uint32_t turns, first, next; /* REDUCE: a level, and two nodes */
  const condition *condition;  /* MEETS, */
  enum { THE_FIELD, THE_VALUE, IN_THE_VALUE } asked; /* and where its path is with the value, as in Formula.asked */
} node;

typedef struct {
  int above;
  enum { DOCUMENTS, ELEMENTS, TURNS } rows;
  uint32_t input;     /* ELEMENTS: a node of the level above, with the arrays. TURNS: the level of the elements. */
  int loose;          /* ELEMENTS: what is no array is one element */
  value paths;        /* of the fields that the rows have */
} level;

struct formula {
  const node *nodes;
  const level *levels;
  const int *results;
  uint32_t n_nodes, n_levels, n_results, n_gates;
};

#endif
