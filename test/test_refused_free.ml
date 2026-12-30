open Hip

let with_hook hook f =
  let previous = !hip_call_hook in
  hip_call_hook := Some hook;
  Fun.protect ~finally:(fun () -> hip_call_hook := previous) f

let end_capture stream =
  (* hipFree invalidates capture, whereas hipFreeAsync on another stream can leave it valid. *)
  match Graph.end_capture stream with
  | graph -> Graph.destroy graph
  | exception Hip_error { status; _ }
    when error_name status = "hipErrorStreamCaptureInvalidated" -> ()

let expect_refusal message f =
  match f () with
  | () -> failwith (message ^ " succeeded during capture")
  | exception (Hip_error { message = call; _ } as exn) when call = message -> exn

let refuse capture message free ptr =
  Graph.begin_capture capture;
  let refusal = expect_refusal message (fun () -> free ptr) in
  end_capture capture;
  (* Keep the finalizer from running during the capture: it would wait for a later collection. *)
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
  let calls = ref [] in
  let hook ~message:call ~status =
    if call = message then (
      calls := is_success status :: !calls;
      if is_success status then failwith (message ^ " finalizer hook raised"))
  in
  with_hook hook (fun () ->
      ignore (refuse capture message free (alloc ()));
      Gc.full_major ());
  if !calls <> [ true; false ] then failwith (message ^ " expected one successful finalizer retry");
  (* Make the explicit free the last use. Its hook must still see a live wrapper, which a second
     finalizer reports. The binding's finalizer then waits for the end of the capture. *)
  let saved = ref None in
  let drop () =
    let ptr = alloc () in
    Gc.finalise (fun ptr -> saved := Some ptr) ptr;
    Graph.begin_capture capture;
    free ptr
  in
  let collect_in_hook ~message:call ~status =
    hook ~message:call ~status;
    if call = message && !calls = [ false ] then (
      Gc.full_major ();
      if Option.is_some !saved then failwith (message ^ " finalized during the hook"))
  in
  calls := [];
  with_hook collect_in_hook (fun () ->
      ignore (expect_refusal message drop);
      Gc.full_major ();
      if !calls <> [ false ] || Deviceptr.is_freed (Option.get !saved) then
        failwith (message ^ " finalizer did not wait for the capture");
      end_capture capture;
      Gc.full_major ();
      if !calls <> [ false ] then failwith (message ^ " freed while the program holds the pointer");
      saved := None;
      Gc.full_major ();
      if !calls <> [ true; false ] then
        failwith (message ^ " expected the finalizer to free after the capture"))

(* Memory that was freed behind the binding's back: its finalizer must never run, since HIP can use
   the address again. *)
let kept = ref []

(* On the default stream a capture crashes HIP, so the refusal is for memory that HIP does not know:
   it comes from the query of the memory's device, before the free itself. *)
let test_default_stream () =
  let ptr = Deviceptr.mem_alloc ~size_in_bytes:1 in
  kept := [ ptr ];
  let address =
    Ctypes.ptr_of_raw_address (Nativeint.of_string ("0x" ^ Deviceptr.string_of ptr))
  in
  (match Hip_ffi.C.Functions.hip_free address with
  | HIP_SUCCESS -> ()
  | _ -> failwith "the memory could not be freed directly");
  let device = Device.get_current () in
  let query = "hip_pointer_get_attribute" in
  let calls = ref [] in
  let hook ~message ~status =
    calls := (message, is_success status, Deviceptr.is_freed ptr) :: !calls
  in
  (* Twice: the retry must reach HIP. *)
  with_hook hook (fun () ->
      for _ = 1 to 2 do
        match Stream.mem_free Stream.no_stream ptr with
        | () -> failwith "a free of unknown memory succeeded"
        | exception Hip_error { message; _ } when message = query -> ()
      done);
  if !calls <> [ (query, false, false); (query, false, false) ] then
    failwith "default stream: a refusal must clear the flag before the hook and stop the free";
  (* An exception at any allocation of the free leaves the flag clear too. *)
  let raised = ref 0 in
  let rec from offset =
    let more =
      match
        Test_support.with_nested_at offset
          ~nested:(fun () -> raise Exit)
          (fun () -> try Stream.mem_free Stream.no_stream ptr with Hip_error _ -> ())
      with
      | more -> more
      | exception Exit ->
          incr raised;
          true
    in
    if Deviceptr.is_freed ptr then
      failwith "default stream: an exception during the free set the flag";
    if more then from (offset + 5)
  in
  from 0;
  if !raised = 0 then failwith "default stream: no finalizer raised during the free";
  if Device.get_ordinal (Device.get_current ()) <> Device.get_ordinal device then
    failwith "default stream: a refusal changed the current device"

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
    test_default_stream ();
    Stream.destroy stream);
  Stream.destroy capture;
  print_endline "Refused frees allow retry and finalizer exceptions stay contained"
