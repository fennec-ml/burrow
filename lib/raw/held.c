#define CAML_NAME_SPACE
#include <caml/mlvalues.h>

#include "held.h"

_Thread_local int64_t burrow_held;

value burrow_raw_held(value unit) { return Val_long((intnat)burrow_held); }
