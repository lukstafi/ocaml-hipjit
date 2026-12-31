(* HIP destroys each delimited event once, never during a call on it and never before one, whenever
   the release comes: from a finalizer inside the call, from another thread during it, or again
   after an exception or a refusal. On a stub HIP runtime (event_release_hip.c, the argument), which
   counts what a real one may survive. *)

open Hip

let stub = Test_support.stub_variable
let read name = Ctypes.( !@ ) (stub name)
let set name value = Ctypes.( <-@ ) (stub name) value

let stub_function name typ =
  Ctypes.(coerce (ptr void) (Foreign.funptr typ))
    (Ctypes.ptr_of_raw_address (Hipjit_loader.symbol_address Hip_ffi.C.library name))

let get_hold () = stub_function "stub_get_hold" Ctypes.(void @-> returning int) ()
let set_hold value = stub_function "stub_set_hold" Ctypes.(int @-> returning void) value
let failf format = Printf.ksprintf failwith format

(* No event is left, and none was misused. *)
let check_events name =
  if read "stub_misuses" > 0 then failf "%s: HIP was given a destroyed event" name;
  let created = read "stub_creations" and destroyed = read "stub_destructions" in
  if created <> destroyed then failf "%s: %d events destroyed of %d" name destroyed created

(* A finalizer, a refusal or a destroyed stream can end a call with an exception. *)
let attempt call stream event =
  try call stream event with Exit | Hip_error _ | Use_after_free _ -> ()

let waiting = lazy (Stream.create ())

let calls =
  [
    ("query", fun _ event -> ignore (Delimited_event.query event : bool));
    ("synchronize", fun _ event -> Delimited_event.synchronize event);
    ("wait on another stream", fun _ event -> Delimited_event.wait (Lazy.force waiting) event);
    ("wait on its stream", Delimited_event.wait);
    ( "count",
      fun stream _ -> ignore (Stream.total_unreleased_unfinished_delimited_events stream) );
    ("synchronize its stream", fun stream _ -> Stream.synchronize stream);
  ]

let releases =
  [
    ("synchronize", fun _ event -> Delimited_event.synchronize event);
    ("synchronize its stream", fun stream _ -> Stream.synchronize stream);
    ("destroy its stream", fun stream _ -> Stream.destroy stream);
  ]

let recorded () =
  let stream = Stream.create () in
  (stream, Delimited_event.record stream)

(* Runs [case n] for each [n] from 1 for which it finds an [n]th allocation. *)
let at_each_allocation case =
  let rec from n = if case n then from (n + 1) in
  from 1

(* The release comes at each allocation of the call in turn. *)
let released_inside (call_name, call) (release_name, release) =
  let name = Printf.sprintf "%s at an allocation of %s" release_name call_name in
  at_each_allocation @@ fun n ->
  let stream, event = recorded () in
  let more =
    Test_support.at_allocation n
      (fun () -> release stream event)
      (fun () -> attempt call stream event)
  in
  if more then (
    if not (Delimited_event.is_released event) then failf "%s: not released" name;
    check_events name);
  Stream.destroy stream;
  check_events name;
  more

(* A finalizer raises at each allocation of the release in turn, and HIP refuses the first
   [refusals] destructions. The event knows whether it is destroyed, so a second try is safe. *)
let interrupted ~refusals (release_name, release) =
  let name = Printf.sprintf "%s, interrupted, %d refused" release_name refusals in
  at_each_allocation @@ fun n ->
  let stream, event = recorded () in
  let before = read "stub_destructions" in
  set "stub_refusals" refusals;
  let more =
    Test_support.at_allocation n
      (fun () -> raise Exit)
      (fun () -> attempt release stream event)
  in
  if Delimited_event.is_released event <> (read "stub_destructions" > before) then
    failf "%s: the event does not know whether it is destroyed" name;
  for _ = 0 to refusals do
    attempt (fun _ -> Delimited_event.synchronize) stream event
  done;
  check_events name;
  Stream.destroy stream;
  more

(* The stream is destroyed at each allocation of [record] in turn. *)
let destroyed_inside_record () =
  at_each_allocation @@ fun n ->
  let stream = Stream.create () in
  let more =
    Test_support.at_allocation n
      (fun () -> Stream.destroy stream)
      (fun () ->
        try ignore (Delimited_event.record stream) with Use_after_free _ -> ())
  in
  Stream.destroy stream;
  check_events "the stream is destroyed inside record";
  if Stream.total_unreleased_unfinished_delimited_events stream <> (0, 0, 0) then
    failwith "the stream is destroyed inside record: it owns an event";
  more

let owned = Stream.total_unreleased_unfinished_delimited_events

(* HIP refuses the first [refusals] destructions of an event that no stream will release later. Each
   collection tries again. *)
let refused_for_good ~refusals name leave_event =
  let name = Printf.sprintf "%s, %d refused" name refusals in
  let stream = Stream.create () in
  set "stub_refusals" refusals;
  leave_event stream;
  if owned stream <> (0, 0, 0) then failf "%s: the destroyed stream owns an event" name;
  for _ = 0 to refusals do
    Gc.full_major ()
  done;
  if read "stub_refusals" <> 0 then failf "%s: too few tries" name;
  check_events name;
  if owned stream <> (0, 0, 0) then failf "%s: the destroyed stream owns an event" name

let[@inline never] refused_with_its_stream stream =
  let event = Delimited_event.record stream in
  attempt (fun stream _ -> Stream.destroy stream) stream event

let with_hook hook f =
  hip_call_hook := Some (fun ~message ~status:_ -> hook message);
  Fun.protect ~finally:(fun () -> hip_call_hook := None) f

let[@inline never] refused_inside_record stream =
  with_hook
    (fun message -> if message = "hip_event_record" then Stream.destroy stream)
    (fun () ->
      match Delimited_event.record stream with
      | _ -> failwith "record accepts a destroyed stream"
      | exception Use_after_free _ -> ())

(* A failed recording takes only its own event from the stream. *)
let rollback_spares_others () =
  let stream, event = recorded () in
  Delimited_event.synchronize event;
  let before = owned stream in
  with_hook
    (fun message -> if message = "hip_event_record" then raise Exit)
    (fun () -> attempt (fun stream _ -> ignore (Delimited_event.record stream)) stream event);
  if before <> (1, 0, 0) || owned stream <> before then
    failwith "a failed recording changes what else the stream owns";
  Stream.destroy stream;
  check_events "a failed recording"

(* The hook makes a recording fail, and a finalizer raises at each allocation of the rollback. *)
let interrupted_rollback ~refusals =
  let name = Printf.sprintf "an interrupted rollback of record, %d refused" refusals in
  at_each_allocation @@ fun n ->
  let stream = Stream.create () in
  let failed = ref false and count = ref 0 and raised = ref false in
  set "stub_refusals" refusals;
  with_hook
    (fun message ->
      if message = "hip_event_record" then (
        failed := true;
        raise Exit))
    (fun () ->
      Test_support.at_allocations
        (fun () ->
          if !failed then (
            incr count;
            if !count = n then (
              raised := true;
              raise Exit)))
        (fun () ->
          (try ignore (Delimited_event.record stream) with Exit -> ());
          failed := false));
  if owned stream <> (0, 0, 0) then failf "%s: the stream owns the event" name;
  for _ = 0 to refusals do
    Gc.full_major ()
  done;
  Stream.destroy stream;
  check_events name;
  !raised

(* The hook of a synchronization records an event, which that synchronization has not waited for. *)
let recorded_meanwhile () =
  let name = "an event recorded during a synchronization of its stream" in
  let stream, event = recorded () in
  let late = ref None in
  hip_call_hook :=
    Some
      (fun ~message ~status:_ ->
        if message = "hip_stream_synchronize" && Option.is_none !late then
          late := Some (Delimited_event.record stream));
  Stream.synchronize stream;
  hip_call_hook := None;
  if not (Delimited_event.is_released event) then failf "%s: the earlier one is not released" name;
  if Option.fold ~none:true ~some:Delimited_event.is_released !late then
    failf "%s: it is released" name;
  Stream.destroy stream;
  check_events name

(* [second] comes while another thread is inside the HIP call of [first], which lasts until [second]
   has had the time to do harm. *)
let overlapped (first_name, first) (second_name, second) =
  let name = Printf.sprintf "%s during %s on another thread" second_name first_name in
  let stream, event = recorded () in
  let start call =
    let started = Atomic.make false and finished = Atomic.make false in
    let run () =
      Atomic.set started true;
      attempt call stream event;
      Atomic.set finished true
    in
    (Thread.create run (), started, finished)
  in
  let wait_until condition ~seconds =
    let deadline = Unix.gettimeofday () +. seconds in
    while not (condition ()) && Unix.gettimeofday () < deadline do
      Thread.delay 0.0005
    done
  in
  set_hold 1;
  let first, _, first_finished = start first in
  wait_until (fun () -> get_hold () = 2 || Atomic.get first_finished) ~seconds:60.;
  if get_hold () <> 2 then failf "%s: the first call never reached HIP" name;
  let second, second_started, second_finished = start second in
  wait_until (fun () -> Atomic.get second_started) ~seconds:60.;
  if not (Atomic.get second_started) then failf "%s: the second call never started" name;
  (* It need not finish: a release waits for the first call. *)
  wait_until (fun () -> Atomic.get second_finished) ~seconds:0.02;
  set_hold 0;
  List.iter Thread.join [ first; second ];
  Stream.destroy stream;
  check_events name

let () =
  Test_support.use_stub_hip Sys.argv.(1);
  init ();
  ignore (Lazy.force waiting);
  let each f = List.iter (fun call -> List.iter (f call) releases) calls in
  (* The first call of a HIP function also looks it up, which allocates. *)
  each (fun (_, call) (_, release) ->
      let stream, event = recorded () in
      call stream event;
      release stream event;
      Stream.destroy stream);
  each released_inside;
  List.iter (interrupted ~refusals:0) releases;
  List.iter (interrupted ~refusals:1) releases;
  destroyed_inside_record ();
  List.iter
    (fun refusals ->
      refused_for_good ~refusals "destroying the stream" refused_with_its_stream;
      refused_for_good ~refusals "the rollback of record" refused_inside_record;
      interrupted_rollback ~refusals)
    [ 1; 2 ];
  interrupted_rollback ~refusals:0;
  rollback_spares_others ();
  recorded_meanwhile ();
  each overlapped;
  List.iter (fun release -> List.iter (overlapped release) calls) releases;
  print_endline "HIP destroys each delimited event once, and not during a call on it"
