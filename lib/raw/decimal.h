/* Decimal128 as Decimal computes with it: 34 digits, half to even, and exponents that remember the zeros. */

#ifndef BURROW_DECIMAL_H
#define BURROW_DECIMAL_H

#include "bytes.h"
#include "names.h"

typedef __uint128_t wide __attribute__((aligned(8)));

/* so many times ten to the [power] */
typedef struct { wide digits; int32_t power; uint8_t is_negative, kind; } decimal;
enum { FINITE, INFINITE, NOT_A_NUMBER };

/* the one that lies there, in 16 bytes */
decimal decimal_at(bytes p);
void put_decimal(uint8_t *to, const decimal *d);

/* From the text that Decimal.to_string makes. 0 for others. */
int decimal_of_text(bytes p, size_t size, decimal *d);
decimal decimal_of_long(int64_t n);

decimal add_decimals(decimal a, decimal b);

/* These answer whether they could. They could not by zero, and where the result has a power that no decimal has: there digits get lost, or zeros come to them,
   which hardly anybody ever sees. */
int multiply_decimals(decimal a, decimal b, decimal *product);
int divide_decimals(decimal a, decimal b, decimal *quotient);
int rest_of_decimals(decimal a, decimal b, decimal *rest);

/* What a double is among decimals: its first 15 digits, also if they are zeros. */
decimal decimal_of_double(double f);

/* less than 0 if a comes first; what is not a number does before all others */
int compare_decimals(decimal a, decimal b);

int compare_with_double(const decimal *d, double f);

/* Of a finite one without its sign: the greatest double that is no greater, and whether that is the number ITSELF. */
enum { BETWEEN, ITSELF, BEYOND };
int double_below(const decimal *d, double *f);

/* The same with whole numbers. It is BEYOND them if an int64 cannot have it. */
int whole_below(const decimal *d, int64_t *n);

/* The same number for all that are as much: 12.5 for 12.50. Of a finite one. */
decimal without_zeros(decimal d);

/* With so many digits behind the point, or so many zeros before it if [places] is less than 0: it loses others, and gets zeros as long as there is room for them. */
enum rounding { TO_ZERO, HALF_TO_EVEN, UPWARDS, DOWNWARDS };
decimal decimal_to_places(decimal d, int places, enum rounding how);

/* the double that is nearest to it */
double double_of_decimal(const decimal *d);

/* The digits as text, without zeros in front, and how many there are. */
enum { MOST_DIGITS = 39 };
int spell_digits(wide n, char to[MOST_DIGITS]);

/* The text that Decimal.to_string makes, and how long it is. */
enum { LONGEST_SPELLED = 48 };
int spell_decimal(const decimal *d, char to[LONGEST_SPELLED]);

#endif
