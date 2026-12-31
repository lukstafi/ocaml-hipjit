module Types = Types_generated

external symbol : string -> string = "hipjit_hip_symbol"

(* Every function bound in bindings.ml, with its exported symbol: see gen_symbols.ml. *)
external symbol_table : unit -> (string * string) list = "hipjit_hip_symbol_table"

let major = Types_generated.hip_version_major
let minor = Types_generated.hip_version_minor

(* The HIP runtime: [libamdhip64.so.<major>] on Linux; on Windows [amdhip64_<major>.dll] (from ROCm
   6; earlier versions shipped an unversioned [amdhip64.dll]), which the AMD display driver installs
   in System32 -- the copy matching the driver, hence searched first, as the loader would do for a
   linked DLL. *)
let library =
  let file =
    if not Sys.win32 then Printf.sprintf "libamdhip64.so.%d" major
    else if major >= 6 then Printf.sprintf "amdhip64_%d.dll" major
    else "amdhip64.dll"
  in
  Hipjit_loader.make
    {
      library = "the HIP runtime (amdhip64)";
      version = (major, minor);
      file;
      compatible = (fun _ -> None);
      symbol;
      system_first = Sys.win32;
      preload =
        (fun n ->
          Sys.win32
          && String.length n > 9
          && String.sub n 0 9 = "amd_comgr"
          && Filename.check_suffix n ".dll");
    }

module Functions = Bindings.Functions (Hipjit_loader.Foreign (struct
  let library = library
end))

external begin_capture_stub : nativeint * nativeint * nativeint * nativeint -> bool
  = "hipjit_hip_begin_capture"

(* [hipStreamBeginCapture]: see begin_capture_stubs.c. Runs [attempt] right before the call, and
   [refused] right after it if HIP did not begin the capture. All that allocates comes before
   [attempt] or after HIP's answer is settled, so no finalizer can come in between and raise. *)
let begin_capture stream mode ~attempt ~refused =
  let open Ctypes in
  let mode = allocate Types.hip_stream_capture_mode mode in
  let status = allocate Types.hip_result Bindings_types.HIP_SUCCESS in
  let address p = raw_address_of_ptr (to_voidp p) in
  (* Opaque, so that the compiler allocates it here and not at the call. *)
  let args =
    Sys.opaque_identity
      ( Hipjit_loader.symbol_address library "hipStreamBeginCapture",
        address stream,
        address mode,
        address status )
  in
  attempt ();
  if not (begin_capture_stub args) then refused ();
  ignore (Sys.opaque_identity mode);
  !@status

external end_capture_stub :
  nativeint * nativeint * nativeint * nativeint -> nativeint -> nativeint -> nativeint -> int
  = "hipjit_hip_end_capture"

(* [hipStreamEndCapture], followed by an empty capture if the capture was invalidated or unjoined:
   see end_capture_stubs.c. If a capture ended, runs [ended] before anything that allocates, so that
   no finalizer can come first. Returns the calls made with their statuses, in order. *)
let end_capture stream graph ~ended =
  let open Ctypes in
  let address p = raw_address_of_ptr (to_voidp p) in
  let symbol = Hipjit_loader.symbol_address library in
  let functions =
    ( symbol "hipStreamEndCapture",
      symbol "hipStreamBeginCapture",
      symbol "hipGraphDestroy",
      symbol "hipStreamQuery" )
  in
  let statuses = CArray.make Types.hip_result 5 in
  let made =
    end_capture_stub functions (address stream) (address graph) (address (CArray.start statuses))
  in
  if made > 0 then ended ();
  let unjoined = CArray.get statuses 0 = Bindings_types.HIP_ERROR_STREAM_CAPTURE_UNJOINED in
  let messages =
    ("hip_stream_end_capture" :: (if unjoined then [ "hip_stream_query" ] else []))
    @ [ "hip_stream_begin_capture"; "hip_stream_end_capture"; "hip_graph_destroy" ]
  in
  List.filteri (fun i _ -> i < abs made) messages
  |> List.mapi (fun i message -> (message, CArray.get statuses i))

external destroy_stream_stub : nativeint * nativeint * nativeint -> bool
  = "hipjit_hip_destroy_stream"

type stream_destruction = {
  stream : Bindings_types.hip_stream Ctypes.ptr; (* [args] has only the addresses of these two. *)
  status : Bindings_types.hip_result Ctypes.ptr;
  args : nativeint * nativeint * nativeint;
}

(* Makes all that [destroy_stream] needs, for the stream that the pointer will hold by then. *)
let prepare_stream_destruction stream =
  let open Ctypes in
  let status = allocate Types.hip_result Bindings_types.HIP_SUCCESS in
  let address p = raw_address_of_ptr (to_voidp p) in
  let args =
    (Hipjit_loader.symbol_address library "hipStreamDestroy", address stream, address status)
  in
  { stream; status; args }

(* [hipStreamDestroy]: see destroy_stream_stubs.c. Allocates nothing, so no finalizer can raise
   before the call or right after it. Returns whether HIP destroyed the stream; its answer is in
   [status], and reading that allocates. *)
let destroy_stream destruction =
  let destroyed = destroy_stream_stub destruction.args in
  ignore (Sys.opaque_identity destruction);
  destroyed

external free_on_own_device_stub :
  nativeint * nativeint * nativeint * nativeint * nativeint * nativeint -> int
  = "hipjit_hip_free_on_own_device"

(* [hipFreeAsync] on the default stream of the memory's own device: see free_on_own_device_stubs.c.
   Returns the calls made with their statuses, in order.

   Sets [freed] for the free, and clears it if HIP refuses; does nothing if it is set already. An
   exception (a finalizer's, at an allocation) leaves it telling whether HIP freed the memory: all
   that can raise comes before it is set or after HIP's decision is in it. *)
let free_on_own_device memory ~freed =
  let open Ctypes in
  let symbol = Hipjit_loader.symbol_address library in
  let statuses = CArray.make Types.hip_result 5 in
  (* Opaque, so that the compiler allocates it here and not at the call. *)
  let args =
    Sys.opaque_identity
      ( symbol "hipPointerGetAttribute",
        symbol "hipGetDevice",
        symbol "hipSetDevice",
        symbol "hipFreeAsync",
        raw_address_of_ptr memory,
        raw_address_of_ptr (to_voidp (CArray.start statuses)) )
  in
  if not (Atomic.compare_and_set freed false true) then []
  else
    let made = free_on_own_device_stub args in
    if made < 0 then ignore (Atomic.exchange freed false : bool);
    (if is_null memory then [ "hip_free_async" ]
     else
       [
         "hip_pointer_get_attribute"; "hip_get_device"; "hip_set_device"; "hip_free_async";
         "hip_set_device";
       ])
    |> List.filteri (fun i _ -> i < abs made)
    |> List.mapi (fun i message -> (message, CArray.get statuses i))

(* Whether a delimited event is released, and the lock that makes one step of testing this and the
   HIP call: see event_stubs.c. *)
type event_state

external new_event_state : unit -> event_state = "hipjit_hip_new_event_state"
external event_is_released : event_state -> bool = "hipjit_hip_event_is_released" [@@noalloc]

external use_event_stub : nativeint -> event_state -> nativeint -> nativeint -> int
  = "hipjit_hip_use_event"

external wait_event_stub : nativeint -> event_state -> nativeint -> nativeint -> nativeint -> int
  = "hipjit_hip_wait_event"

external release_event_stub : nativeint -> event_state -> nativeint -> nativeint -> int
  = "hipjit_hip_release_event"

(* Runs [stub] and returns HIP's answer, or [None] if the event was released before, so that HIP was
   not called. Allocates nothing after a success, so that no finalizer can keep the caller from
   hearing of it. *)
let on_event name stub state (event : Bindings_types.hip_event) =
  let open Ctypes in
  let status = allocate Types.hip_result Bindings_types.HIP_SUCCESS in
  let address p = raw_address_of_ptr (to_voidp p) in
  let made =
    stub (Hipjit_loader.symbol_address library name) state (address event) (address status)
  in
  ignore (Sys.opaque_identity status);
  if made = 0 then None
  else if made = 1 then Some Bindings_types.HIP_SUCCESS
  else Some !@status

let query_event = on_event "hipEventQuery" use_event_stub
let synchronize_event = on_event "hipEventSynchronize" use_event_stub

let wait_event (stream : Bindings_types.hip_stream) =
  let stream = Ctypes.(raw_address_of_ptr (to_voidp stream)) in
  on_event "hipStreamWaitEvent" (fun f state event status ->
      wait_event_stub f state event status stream)

(* Destroys the event and marks it as released, unless HIP refuses. *)
let release_event = on_event "hipEventDestroy" release_event_stub
