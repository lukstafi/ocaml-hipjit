open Hip

let with_hook hook f =
  let previous = !hip_call_hook in
  hip_call_hook := Some hook;
  Fun.protect ~finally:(fun () -> hip_call_hook := previous) f

let during_capture stream f =
  Graph.begin_capture stream;
  let result = f () in
  (* hipFree invalidates capture, whereas hipFreeAsync on another stream can leave it valid. *)
  (match Graph.end_capture stream with
  | graph -> Graph.destroy graph
  | exception Hip_error { status; _ }
    when error_name status = "hipErrorStreamCaptureInvalidated" -> ());
  result

let refuse capture message free ptr =
  let refusal =
    during_capture capture (fun () ->
        match free ptr with
        | () -> failwith (message ^ " succeeded during capture")
        | exception (Hip_error { message = call; _ } as exn) when call = message -> exn)
  in
  (* Keep the finalizer from retrying before capture ends. *)
  ignore (Sys.opaque_identity ptr);
  refusal

let test_retry capture message free ptr =
  let fail reason = failwith (message ^ ": " ^ reason) in
  let write () = Deviceptr.memset_d8 ptr Unsigned.UChar.zero ~length:1 in
  let calls = ref [] in
  let hook ~message:call ~status =
    if call = message then calls := (is_success status, Deviceptr.is_freed ptr) :: !calls
  in
  let refusal = with_hook hook (fun () -> refuse capture message free ptr) in
  if !calls <> [ (false, false) ] then fail "refusal must clear the flag before the hook";
  write ();
  Context.synchronize ();
  (* The same exception can also escape after a successful free. *)
  let rethrow ~message:call ~status =
    hook ~message:call ~status;
    if call = message then raise refusal
  in
  with_hook rethrow (fun () ->
      (match free ptr with
      | () -> fail "retry skipped the driver or swallowed the hook exception"
      | exception exn when exn == refusal -> ());
      if !calls <> [ (true, true); (false, false) ] || not (Deviceptr.is_freed ptr) then
        fail "successful retry must keep the flag set";
      free ptr;
      match write () with
      | () -> fail "use after successful retry"
      | exception Use_after_free _ -> ())

let test_finalizer capture message alloc free =
  (* Keep the handle reachable until the hook and capture are in place. A second
     finalizer saves it for cleanup if HIP refuses the allocator's finalizer too. *)
  let pending = Atomic.make None and saved = ref None in
  let prepare () =
    let ptr = alloc () in
    ignore (refuse capture message free ptr);
    Gc.finalise (fun ptr -> saved := Some ptr) ptr;
    Atomic.set pending (Some ptr)
  in
  let calls = ref [] in
  let hook ~message:call ~status =
    if call = message then (
      calls := is_success status :: !calls;
      if is_success status then failwith (message ^ " finalizer hook raised"))
  in
  let collect () =
    with_hook hook (fun () ->
        Atomic.set pending None;
        Gc.full_major ())
  in
  prepare ();
  collect ();
  if !calls <> [ true ] then failwith (message ^ " expected one successful finalizer retry");
  saved := None;
  calls := [];
  prepare ();
  during_capture capture collect;
  if !calls <> [ false ] then failwith (message ^ " expected one refused finalizer retry");
  let ptr = Option.get !saved in
  if Deviceptr.is_freed ptr then failwith (message ^ " finalizer refusal kept the flag set");
  free ptr

let () =
  init ();
  let device = Device.get ~ordinal:0 in
  Context.set_current (Context.get_primary device);
  let capture = Stream.create () in
  let test message alloc free =
    test_retry capture message free (alloc ());
    test_finalizer capture message alloc free;
    Context.synchronize ()
  in
  test "hip_free" (fun () -> Deviceptr.mem_alloc ~size_in_bytes:1) Deviceptr.mem_free;
  if (Device.get_attributes device).memory_pools_supported then (
    (* Use a distinct non-default stream. ROCm 7.1 can crash freeing on the NULL stream
       during global capture. Synchronize the allocation before starting capture. *)
    let stream = Stream.create () in
    let alloc () =
      let ptr = Stream.mem_alloc stream ~size_in_bytes:1 in
      Stream.synchronize stream;
      ptr
    in
    test "hip_free_async" alloc (Stream.mem_free stream);
    Stream.destroy stream);
  Stream.destroy capture;
  print_endline "Refused frees allow retry and finalizer exceptions stay contained"
