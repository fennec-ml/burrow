/* Sums that add many numbers at once, for test_total.ml. */

#include <caml/alloc.h>
#include <caml/memory.h>

#include "total.h"

/* What a total is after those [before], one after the other, and then these at once, or else one after the other as well; the number that it is; and whether
   they could be. */
value burrow_test_add_at_once(value before, value numbers) {
  CAMLparam2(before, numbers);
  CAMLlocal3(floats, number, all);
  const uint32_t n = (uint32_t)(Wosize_val(numbers) / Double_wosize);
  double x[AT_ONCE];
  total t = { 0 };
  for (uint32_t i = 0; i < Wosize_val(before) / Double_wosize; i++) add_double(&t, Double_flat_field(before, i));
  for (uint32_t i = 0; i < n; i++) x[i] = Double_flat_field(numbers, i);
  const int could = add_at_once(&t, x, n);
  if (!could) for (uint32_t i = 0; i < n; i++) add_double(&t, x[i]);
  floats = caml_alloc(3 * Double_wosize, Double_array_tag);
  Store_double_flat_field(floats, 0, t.sum);
  Store_double_flat_field(floats, 1, t.lost);
  Store_double_flat_field(floats, 2, t.plain);
  number = caml_copy_double(double_slot(double_in(&t)).real);
  all = caml_alloc_tuple(3);
  Store_field(all, 0, floats);
  Store_field(all, 1, number);
  Store_field(all, 2, Val_bool(could));
  CAMLreturn(all);
}

/* What these numbers, some of which are doubles or none, come to with this decimal, in 16 bytes. */
value burrow_test_decimal_sum(value numbers, value are_doubles, value exact) {
  decimals d = { 0 };
  decimal sum;
  total t = { .doubles = Bool_val(are_doubles) };
  const slot first = { .type = DECIMAL, .size = 16, .at = (bytes)String_val(exact) };
  add_any(&t, &first, &d);
  for (uint32_t i = 0; i < Wosize_val(numbers) / Double_wosize; i++) add_double(&t, Double_flat_field(numbers, i));
  total_in(&t, 0, &sum);
  uint8_t to[16];
  put_decimal(to, &sum);
  return caml_alloc_initialized_string(16, (const char *)to);
}
