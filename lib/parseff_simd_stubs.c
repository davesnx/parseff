#include <caml/mlvalues.h>
#include <stdlib.h>

CAMLprim value caml_int64_ctz_unboxed_to_untagged(value x) {
  (void)x;
  abort();
}

CAMLprim value caml_int8x32_const1(value x) {
  (void)x;
  abort();
}

CAMLprim value caml_avx2_int8x32_cmpeq(value a, value b) {
  (void)a;
  (void)b;
  abort();
}

CAMLprim value caml_avx2_vec256_movemask_8(value a) {
  (void)a;
  abort();
}
