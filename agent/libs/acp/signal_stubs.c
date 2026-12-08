/* A signal's number on this system, from OCaml's own (Sys.sigkill is -7): the
   runtime's conversion, which it declares for internal use only. To go once the
   compiler is 5.4 or later, whose Sys.signal_to_int does the same. */

#define CAML_INTERNALS
#include <caml/mlvalues.h>
#include <caml/signals.h>

value abscind_signal_number(value n) { return Val_int(caml_convert_signal_number(Int_val(n))); }
