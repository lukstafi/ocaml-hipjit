/* Ends a capture and, if HIP says that it was invalidated or unjoined, makes the stream usable
   again: ROCm 7.1 leaves the stream marked as invalidated or capturing, and the other streams of the
   capture as capturing, and refuses work on them, or crashes in it, until a capture on the stream
   ends well. So this makes an empty one, in the mode that disturbs other threads least. HIP refuses
   to begin it on a stream marked as capturing. A query of such a stream is refused too, but marks it
   as invalidated.

   It is one stub so that no other OCaml code of the domain runs between the calls: a finalizer or
   another thread could end the empty capture, or have work captured into it. Hence it keeps the
   runtime lock and allocates nothing on the OCaml heap. It cannot deadlock, because nothing that
   these calls can wait for is OCaml code: they do not wait for the stream's work, and hipjit binds
   no function that registers a host callback. Synchronizing the stream would mark it as well as the
   query does, but it waits if HIP does not refuse it. */

#include <hip/hip_runtime_api.h>

#define CAML_NAME_SPACE
#include <caml/mlvalues.h>

typedef hipError_t (*end_capture_fn)(hipStream_t, hipGraph_t *);
typedef hipError_t (*begin_capture_fn)(hipStream_t, hipStreamCaptureMode);
typedef hipError_t (*graph_destroy_fn)(hipGraph_t);
typedef hipError_t (*stream_query_fn)(hipStream_t);

/* The functions are a tuple of addresses, in the order of the typedefs. Fills [v_graph], the address
   of a hipGraph_t, and [v_statuses], that of five hipError_t. Returns the number of calls made: end,
   query (only after an unjoined capture), begin, end, destroy. The number is negated if no capture
   ended: the stream has none, joined another stream's, or began it on another thread. */
value hipjit_hip_end_capture(value v_functions, value v_stream, value v_graph, value v_statuses) {
  end_capture_fn end_capture = (end_capture_fn)Nativeint_val(Field(v_functions, 0));
  begin_capture_fn begin_capture = (begin_capture_fn)Nativeint_val(Field(v_functions, 1));
  graph_destroy_fn graph_destroy = (graph_destroy_fn)Nativeint_val(Field(v_functions, 2));
  stream_query_fn stream_query = (stream_query_fn)Nativeint_val(Field(v_functions, 3));
  hipStream_t stream = (hipStream_t)Nativeint_val(v_stream);
  hipError_t *statuses = (hipError_t *)Nativeint_val(v_statuses);
  hipGraph_t empty = NULL;
  int made = 0;

  statuses[made++] = end_capture(stream, (hipGraph_t *)Nativeint_val(v_graph));
  if (statuses[0] == hipErrorStreamCaptureUnjoined)
    statuses[made++] = stream_query(stream);
  else if (statuses[0] != hipErrorStreamCaptureInvalidated)
    return Val_int(statuses[0] == hipSuccess ? made : -made);
  statuses[made++] = begin_capture(stream, hipStreamCaptureModeRelaxed);
  if (statuses[made - 1] != hipSuccess) return Val_int(made);
  statuses[made++] = end_capture(stream, &empty);
  if (statuses[made - 1] != hipSuccess) return Val_int(made);
  statuses[made++] = graph_destroy(empty);
  return Val_int(made);
}
