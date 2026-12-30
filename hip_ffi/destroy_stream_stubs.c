/* Destroys a stream. It is a stub so that no OCaml code runs on this thread between the decision to
   destroy the handle and the counting of the captures that end with it: a finalizer that raises
   there would leave the handle to nobody, or the captures counted for good. The libffi call
   allocates its arguments and its result. So nothing here raises or allocates on the OCaml heap:
   that is why it enters the blocking section without running the pending signal handlers. It
   releases the runtime lock because the destruction can wait for the stream's work. */

#include <hip/hip_runtime_api.h>

#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/signals.h>

typedef hipError_t (*stream_destroy_fn)(hipStream_t);

/* The arguments are a tuple of addresses: the function, a hipStream_t to read and a hipError_t to
   fill. Returns whether HIP destroyed the stream. */
value hipjit_hip_destroy_stream(value v_args) {
  stream_destroy_fn stream_destroy = (stream_destroy_fn)Nativeint_val(Field(v_args, 0));
  hipStream_t stream = *(hipStream_t *)Nativeint_val(Field(v_args, 1));
  hipError_t *status = (hipError_t *)Nativeint_val(Field(v_args, 2));
  hipError_t result;

  caml_enter_blocking_section_no_pending();
  result = stream_destroy(stream);
  caml_leave_blocking_section();
  *status = result;
  return Val_bool(result == hipSuccess);
}
