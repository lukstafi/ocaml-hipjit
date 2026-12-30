(* HIP destroys a delimited event exactly once, never during a call on the event, also when a
   finalizer raises at any allocation of the call that releases it, or when HIP refuses at first. *)
open Hip

external count_event_destroys : refusals:int -> unit = "count_event_destroys"
external event_destroys : unit -> int = "event_destroys"

exception Failed of string

let require condition reason = if not condition then raise (Failed reason)

(* Runs [call], which a finalizer, a refusal or a destroyed stream can end with an exception. *)
let attempt call stream event =
  try call stream event with Exit | Hip_error _ | Use_after_free _ -> ()

let synchronize _ event = Delimited_event.synchronize event
let synchronize_stream stream _ = Stream.synchronize stream
let wait stream event = Delimited_event.wait stream event
let query _ event = ignore (Delimited_event.query event)

(* Counts the points at which the finalizer's exception came before, and after, the destruction. *)
let report ~refusals name run =
  let before = ref 0 and after = ref 0 in
  let result =
    match run ~before ~after with
    | () when Test_support.has_memprof && (!before = 0 || (!after = 0 && refusals = 0)) ->
        "FAIL, no exception came before the destruction, or none after it"
    | () -> "PASS"
    | exception Failed reason -> "FAIL, " ^ reason
  in
  Printf.printf "%s: %s\n%!" name result;
  result = "PASS"

(* A finalizer raises at each allocation of [Delimited_event.synchronize] in turn. Then the caller
   tries again, which must do nothing if the event is destroyed. *)
let interrupted ~refusals name =
  report ~refusals name @@ fun ~before ~after ->
  let stream = Stream.create () in
  let rec from n =
    let event = Delimited_event.record stream in
    count_event_destroys ~refusals;
    let raised = ref false in
    let more =
      Test_support.at_allocation n
        (fun () ->
          raised := true;
          raise Exit)
        (fun () -> attempt synchronize stream event)
    in
    let destroyed = event_destroys () in
    if !raised then incr (if destroyed = 0 then before else after);
    require (Delimited_event.is_released event = (destroyed > 0))
      "the event does not know whether it is destroyed";
    for _ = 0 to refusals do
      attempt synchronize stream event
    done;
    require (Delimited_event.is_released event) "the event cannot be released any more";
    require (event_destroys () = 1)
      (Printf.sprintf "%d destructions at allocation %d" (event_destroys ()) n);
    if more then from (n + 1)
  in
  from 1;
  Stream.destroy stream

(* [release], twice, comes at each allocation of [call] in turn, and a finalizer raises at each
   later one. HIP destroys the event at the end of the call, whatever the caller does next. If it refuses,
   the event's finalizer tries again. *)
let released_during ~refusals name ~release call =
  report ~refusals name @@ fun ~before ~after ->
  let stream = Stream.create () in
  let overlapped = ref false in
  let[@inline never] run n later =
    let event = Delimited_event.record stream in
    count_event_destroys ~refusals;
    let released = ref false and during = ref false in
    let count =
      Test_support.counting_allocations
        (fun count ->
          if count = n then (
            released := true;
            for _ = 1 to 2 do
              attempt release stream event
            done;
            (* Else the release came before the call on the event, and did it all. *)
            during := Delimited_event.is_released event && event_destroys () = 0)
          else if count = later && !during then (
            incr (if event_destroys () = 0 then before else after);
            raise Exit))
        (fun () -> attempt call stream event)
    in
    if !during then (
      overlapped := true;
      if refusals = 0 then
        require (event_destroys () = 1)
          (Printf.sprintf "%d destructions after the call, at allocations %d and %d"
             (event_destroys ()) n later)
      else require (not (Delimited_event.is_released event)) "a refused event counts as released");
    (!released, !during && later < count)
  in
  let rec from n later =
    let released, more = run n later in
    if refusals > 0 && released then (
      Test_support.forget_action ();
      Gc.full_major ();
      Gc.full_major ();
      require (event_destroys () = 1)
        (Printf.sprintf "%d destructions of a dropped event, at allocations %d and %d"
           (event_destroys ()) n later));
    if more then from n (later + 1) else if released then from (n + 1) (n + 2)
  in
  from 1 2;
  require (!overlapped || not Test_support.has_memprof) "no release came during the call";
  count_event_destroys ~refusals:0;
  Stream.destroy stream

let () =
  init ();
  let ctx = Context.get_primary (Device.get ~ordinal:0) in
  Context.set_current ctx;
  (* The first calls also look up the HIP functions, which allocates. *)
  let stream = Stream.create () in
  let event = Delimited_event.record stream in
  List.iter (fun call -> call stream event) [ query; wait; synchronize_stream; synchronize ];
  let second = Delimited_event.record stream in
  synchronize stream second;
  Stream.destroy stream;
  let passed =
    List.map
      (fun case -> case ())
      [
        (fun () -> interrupted ~refusals:0 "synchronize interrupted");
        (fun () -> interrupted ~refusals:1 "synchronize interrupted, HIP refuses once");
        (fun () ->
          released_during ~refusals:0 "released during a wait" ~release:synchronize wait);
        (* The call raises by itself, so that the finalizer's exception is a second one. *)
        (fun () ->
          released_during ~refusals:0 "released during a wait that raises" ~release:synchronize
            (fun _ event -> Delimited_event.wait stream event));
        (fun () ->
          released_during ~refusals:0 "released during a query" ~release:synchronize query);
        (fun () ->
          released_during ~refusals:0 "released during a synchronize" ~release:synchronize
            synchronize);
        (fun () ->
          released_during ~refusals:0 "released by its stream during a wait"
            ~release:synchronize_stream wait);
        (fun () ->
          released_during ~refusals:1 "released by its stream during a wait, HIP refuses once"
            ~release:synchronize_stream wait);
      ]
  in
  ignore (Sys.opaque_identity ctx);
  if not (List.for_all Fun.id passed) then exit 1
