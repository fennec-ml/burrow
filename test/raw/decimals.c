/* Decimals in C, for test_decimal.ml. They come and go as the 16 bytes that BSON has for them. */

#include <locale.h>

#include <caml/alloc.h>
#include <caml/memory.h>

#include "decimal.h"

static inline decimal decimal_in(value v) { return decimal_at((bytes)String_val(v)); }

static value bytes_of(const decimal *d) {
  uint8_t to[16];
  put_decimal(to, d);
  return caml_alloc_initialized_string(16, (const char *)to);
}

value burrow_test_read_decimal(value v) { const decimal d = decimal_in(v); return bytes_of(&d); }
value burrow_test_add_decimals(value a, value b) { const decimal d = add_decimals(decimal_in(a), decimal_in(b)); return bytes_of(&d); }

/* or none, if C leaves it to OCaml */
static value bytes_if(int is_known, const decimal *d) { return is_known ? bytes_of(d) : caml_alloc_string(0); }
value burrow_test_multiply_decimals(value a, value b) { decimal d; const int is_known = multiply_decimals(decimal_in(a), decimal_in(b), &d); return bytes_if(is_known, &d); }
value burrow_test_divide_decimals(value a, value b) { decimal d; const int is_known = divide_decimals(decimal_in(a), decimal_in(b), &d); return bytes_if(is_known, &d); }
value burrow_test_rest_of_decimals(value a, value b) { decimal d; const int is_known = rest_of_decimals(decimal_in(a), decimal_in(b), &d); return bytes_if(is_known, &d); }
value burrow_test_decimal_of_double(value f) { const decimal d = decimal_of_double(Double_val(f)); return bytes_of(&d); }

value burrow_test_decimal_to_places(value v, value places, value how) {
  const decimal d = decimal_to_places(decimal_in(v), Int_val(places), (enum rounding)Int_val(how));
  return bytes_of(&d);
}
value burrow_test_double_of_decimal(value v) { const decimal d = decimal_in(v); return caml_copy_double(double_of_decimal(&d)); }

/* Whether there is a locale of this name, which then says how C's library writes numbers. */
value burrow_test_write_numbers_as_in(value name) { return Val_bool(setlocale(LC_NUMERIC, String_val(name)) != NULL); }

value burrow_test_compare_decimals(value a, value b) { return Val_int(compare_decimals(decimal_in(a), decimal_in(b))); }
value burrow_test_compare_with_double(value a, value f) { const decimal d = decimal_in(a); return Val_int(compare_with_double(&d, Double_val(f))); }

/* The bytes of the one that has this text, or none. */
value burrow_test_decimal_of_text(value text) {
  decimal d;
  return decimal_of_text((bytes)String_val(text), caml_string_length(text), &d) ? bytes_of(&d) : caml_alloc_string(0);
}

/* The double and the int64 below a finite one, each with what double_below and whole_below answer. */
value burrow_test_below(value v) {
  CAMLparam0();
  CAMLlocal3(all, real, whole);
  const decimal d = decimal_in(v);
  double f = 0;
  int64_t n = 0;
  const int of_real = double_below(&d, &f), of_whole = whole_below(&d, &n);
  real = caml_copy_double(f);
  whole = caml_copy_int64(n);
  all = caml_alloc_tuple(4);
  Store_field(all, 0, real);
  Store_field(all, 1, Val_int(of_real));
  Store_field(all, 2, whole);
  Store_field(all, 3, Val_int(of_whole));
  CAMLreturn(all);
}
