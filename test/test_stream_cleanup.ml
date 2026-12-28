open Hip

exception Hook of string

let with_hook hook f =
  let previous = !hip_call_hook in
  hip_call_hook := Some hook;
  Fun.protect ~finally:(fun () -> hip_call_hook := previous) f

let test name f =
  let before = Stream.get_total_live_streams () in
  let passed = f () in
  let counted = Stream.get_total_live_streams () <> before in
  Printf.printf "%s: %s%s\n%!" name (if passed then "PASS" else "FAIL")
    (if counted then " (wrong live count)" else "")

let create () =
  let calls = ref [] in
  let hook ~message ~status =
    calls := (message, is_success status) :: !calls;
    raise (Hook message)
  in
  match with_hook hook (fun () -> Stream.create ()) with
  | _ -> false
  | exception Hook "hip_stream_create_with_priority" ->
      List.rev !calls
      = [
          ("hip_stream_create_with_priority", true);
          ("hip_stream_synchronize", true);
          ("hip_stream_destroy", true);
        ]

let[@inline never] launch stream =
  Graph.begin_capture stream;
  let graph = Graph.end_capture stream in
  let exec = Graph.instantiate graph in
  Graph.destroy graph;
  let weak = Weak.create 1 in
  Weak.set weak 0 (Some exec);
  Graph.launch exec stream;
  weak

let destroy first =
  let stream = Stream.create () in
  let weak = launch stream in
  let a = Delimited_event.record stream in
  let b = Delimited_event.record stream in
  let released = ref [] and destroyed = ref false in
  let hook ~message ~status =
    match message with
    | "hip_stream_synchronize" ->
        Stream.destroy stream;
        if first = `Sync then raise (Hook message);
        if first = `Hip then raise (Hip_error { message; status })
    | "hip_event_destroy" ->
        let event = if !released = [] then b else a in
        let published = Delimited_event.is_released event in
        released := (published && is_success status) :: !released;
        (* Never pass an already destroyed driver handle back to HIP on a broken build. *)
        if published then Delimited_event.synchronize event;
        raise (Hook (if event == b then "b" else "a"))
    | "hip_stream_destroy" ->
        destroyed := is_success status;
        raise (Hook message)
    | _ -> ()
  in
  with_hook hook (fun () ->
      let caught =
        match Stream.destroy stream with
        | () -> false
        | exception Hook "hip_stream_synchronize" -> first = `Sync
        | exception Hip_error { message = "hip_stream_synchronize"; _ } -> first = `Hip
        | exception Hook "b" -> first = `Event
      in
      Stream.destroy stream;
      Gc.full_major ();
      Gc.full_major ();
      let retained = Weak.check weak 0 in
      ignore (Sys.opaque_identity stream);
      caught && !released = [ true; true ] && !destroyed && not retained)

let[@inline never] refused_sync ~retry =
  let stream = Stream.create () in
  let weak = launch stream in
  let event = Delimited_event.record stream in
  let destroyed = ref false and waited = ref None in
  let hook ~message ~status =
    match message with
    | "hip_stream_synchronize" -> (
        match Graph.end_capture stream with
        | graph -> Graph.destroy graph
        | exception Hip_error { status; _ }
          when error_name status = "hipErrorStreamCaptureInvalidated" -> ())
    | "hip_event_synchronize" ->
        waited := Some (is_success status);
        raise (Hook message)
    | "hip_stream_destroy" -> destroyed := is_success status
    | _ -> ()
  in
  (* Synchronization during capture fails. End capture in the hook so the driver can
     destroy the stream, leaving no handle on which to wait for the earlier launch. *)
  Graph.begin_capture stream;
  let caught =
    match with_hook hook (fun () -> Stream.destroy stream) with
    | () -> false
    | exception Hip_error { message = "hip_stream_synchronize"; _ } -> true
  in
  (* HIP can refuse the event wait too, in which case the caller must still be able to retry. *)
  let pending = not (Delimited_event.is_released event) in
  let ok = !waited = Some (not pending) in
  if retry then Delimited_event.synchronize event;
  (caught && ok && !destroyed && (not retry || Delimited_event.is_released event), pending, weak)

let test_refusal ~retry =
  let releases = ref [] in
  let hook ~message ~status =
    if message = "hip_event_destroy" then (
      releases := is_success status :: !releases;
      if not retry then raise (Hook message))
  in
  let passed, pending, weak =
    with_hook hook (fun () ->
        let result = refused_sync ~retry in
        Gc.full_major ();
        Gc.full_major ();
        result)
  in
  (* With no explicit event retry, wait for the device before releasing the executable. *)
  if pending && not retry then Context.synchronize ();
  match Weak.get weak 0 with
  | None -> false
  | Some exec ->
      Graph.exec_destroy exec;
      passed && !releases = (if pending then [ true ] else [])

let[@inline never] drop () = ignore (launch (Stream.create ()))

let finalizers () =
  let calls = ref [] in
  let hook ~message ~status =
    match message with
    | "hip_stream_synchronize" | "hip_stream_destroy" | "hip_graph_exec_destroy" ->
        calls := (message, is_success status) :: !calls;
        raise (Hook message)
    | _ -> ()
  in
  with_hook hook (fun () ->
      drop ();
      Gc.full_major ();
      Gc.full_major ();
      List.rev !calls
      = [
          ("hip_stream_synchronize", true);
          ("hip_stream_destroy", true);
          ("hip_graph_exec_destroy", true);
        ])

let () =
  init ();
  let ctx = Context.get_primary (Device.get ~ordinal:0) in
  Context.set_current ctx;
  test "create hook" create;
  test "synchronization hook" (fun () -> destroy `Sync);
  test "Hip_error hook" (fun () -> destroy `Hip);
  test "event hook" (fun () -> destroy `Event);
  test "stream and launch finalizers" finalizers;
  test "refused synchronization" (fun () -> test_refusal ~retry:true);
  test "dropped event" (fun () -> test_refusal ~retry:false);
  ignore (Sys.opaque_identity ctx)
