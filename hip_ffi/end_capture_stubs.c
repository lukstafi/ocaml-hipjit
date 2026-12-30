/* Ends a capture and, if HIP says that it was invalidated, makes the stream usable again: ROCm 7.1
   leaves the stream marked as invalidated, and the streams that joined the capture as capturing, and
   refuses work on them until a capture on the stream ends well. So this makes an empty one, in the
   mode that disturbs other threads least.

   It is one stub so that no other OCaml code of the domain runs between the calls: a finalizer or
   another thread could end the empty capture, or have work captured into it. Hence it keeps the
   runtime lock and allocates nothing on the OCaml heap. It cannot deadlock, because nothing that
   these calls can wait for is OCaml code: they do not wait for the stream's work, and hipjit binds
   no function that registers a host callback. */

#include <hip/hip_runtime_api.h>

#define CAML_NAME_SPACE
#include <caml/mlvalues.h>

typedef hipError_t (*end_capture_fn)(hipStream_t, hipGraph_t *);
typedef hipError_t (*begin_capture_fn)(hipStream_t, hipStreamCaptureMode);
typedef hipError_t (*graph_destroy_fn)(hipGraph_t);

/* The functions are a tuple of addresses, in the order of the typedefs. Fills [v_graph], the address
   of a hipGraph_t, and [v_statuses], that of four hipError_t. Returns the number of calls made: end,
   begin, end, destroy. */
value hipjit_hip_end_capture(value v_functions, value v_stream, value v_graph, value v_statuses) {
  end_capture_fn end_capture = (end_capture_fn)Nativeint_val(Field(v_functions, 0));
  begin_capture_fn begin_capture = (begin_capture_fn)Nativeint_val(Field(v_functions, 1));
  graph_destroy_fn graph_destroy = (graph_destroy_fn)Nativeint_val(Field(v_functions, 2));
  hipStream_t stream = (hipStream_t)Nativeint_val(v_stream);
  hipError_t *statuses = (hipError_t *)Nativeint_val(v_statuses);
  hipGraph_t empty = NULL;

  statuses[0] = end_capture(stream, (hipGraph_t *)Nativeint_val(v_graph));
  if (statuses[0] != hipErrorStreamCaptureInvalidated) return Val_int(1);
  statuses[1] = begin_capture(stream, hipStreamCaptureModeRelaxed);
  if (statuses[1] != hipSuccess) return Val_int(2);
  statuses[2] = end_capture(stream, &empty);
  if (statuses[2] != hipSuccess) return Val_int(3);
  statuses[3] = graph_destroy(empty);
  return Val_int(4);
}
