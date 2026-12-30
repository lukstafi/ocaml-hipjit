/* Begins a capture. It is a stub so that no OCaml code of the domain runs between HIP's answer and
   its counting: a finalizer that raises or ends the capture there would leave the count wrong. The
   libffi call allocates its result. Hence this keeps the runtime lock and allocates nothing on the
   OCaml heap; it cannot deadlock, for the reason that end_capture_stubs.c gives. */

#include <hip/hip_runtime_api.h>

#define CAML_NAME_SPACE
#include <caml/mlvalues.h>

typedef hipError_t (*begin_capture_fn)(hipStream_t, hipStreamCaptureMode);

/* The arguments are a tuple of addresses: the function, the stream, a hipStreamCaptureMode to read
   and a hipError_t to fill. Returns whether HIP began the capture. */
value hipjit_hip_begin_capture(value v_args) {
  begin_capture_fn begin_capture = (begin_capture_fn)Nativeint_val(Field(v_args, 0));
  hipStream_t stream = (hipStream_t)Nativeint_val(Field(v_args, 1));
  hipStreamCaptureMode *mode = (hipStreamCaptureMode *)Nativeint_val(Field(v_args, 2));
  hipError_t *status = (hipError_t *)Nativeint_val(Field(v_args, 3));

  *status = begin_capture(stream, *mode);
  return Val_bool(*status == hipSuccess);
}
