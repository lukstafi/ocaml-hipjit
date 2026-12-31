(* What the interface lets several domains do at once with delimited events: use them, release them
   by synchronizing them or their stream, and destroy the stream.

   The test cannot choose where the domains meet: test_no_device/event_release does. This one looks
   for a crash of the real HIP, for a refusal, and for an event that is destroyed twice or never.
   Each case runs in a process of its own, so that a crash has a name. *)
open Hip

let failf format = Printf.ksprintf failwith format
let expect what condition = if not condition then failwith what

(* Runs [first] and [second] at once, each in a domain of its own. *)
let together ctx first second =
  let arrived = Atomic.make 0 in
  let run f () =
    Context.set_current ctx;
    Atomic.incr arrived;
    while Atomic.get arrived < 2 do
      Domain.cpu_relax ()
    done;
    f ()
  in
  let other = Domain.spawn (run second) in
  let result = try Ok (run first ()) with exn -> Error exn in
  Domain.join other;
  Result.iter_error raise result

let use_every_way ~waiting events =
  List.iteri
    (fun i event ->
      ignore (Delimited_event.query event : bool);
      Delimited_event.wait waiting event;
      if i mod 3 = 0 then Delimited_event.synchronize event)
    events

let rec repeat_until deadline f =
  f ();
  if Unix.gettimeofday () < deadline then repeat_until deadline f

let record_on stream = List.init 20 (fun _ -> Delimited_event.record stream)
let all_released events = List.for_all Delimited_event.is_released events

(* Each domain uses the events of both, and synchronizes the stream in its own way. *)
let one_stream stream (first, second) ctx deadline =
  let latest = Atomic.make [] in
  let use synchronize () =
    let waiting = Stream.create () in
    repeat_until deadline (fun () ->
        let events = record_on stream in
        let others = Atomic.exchange latest events in
        use_every_way ~waiting others;
        use_every_way ~waiting events;
        ignore (Stream.total_unreleased_unfinished_delimited_events stream);
        synchronize ();
        expect "not released by its stream" (all_released events));
    Stream.destroy waiting
  in
  together ctx (use first) (use second)

let null_stream =
  one_stream Stream.no_stream
    (Context.synchronize, fun () -> Stream.synchronize Stream.no_stream)

let shared_stream ctx deadline =
  let stream = Stream.create () in
  let synchronize () = Stream.synchronize stream in
  one_stream stream (synchronize, synchronize) ctx deadline

let destroyed_stream ctx deadline =
  let waiting = Stream.create () in
  repeat_until deadline (fun () ->
      let stream = Stream.create () in
      let events = record_on stream in
      together ctx (fun () -> Stream.destroy stream) (fun () -> use_every_way ~waiting events);
      expect "not released by the destruction" (all_released events));
  Stream.destroy waiting

let cases =
  [
    ("no_stream", null_stream);
    ("one stream", shared_stream);
    ("a stream that is destroyed", destroyed_stream);
  ]

let run case =
  (* A damaged HIP can hang too. *)
  if not Sys.win32 then ignore (Unix.alarm 60 : int);
  init ();
  let ctx = Context.get_primary (Device.get ~ordinal:0) in
  Context.set_current ctx;
  let created = Atomic.make 0 and destroyed = Atomic.make 0 and refused = Atomic.make None in
  hip_call_hook :=
    Some
      (fun ~message ~status ->
        if not (is_success status) then Atomic.set refused (Some message)
        else if message = "hip_event_create_with_flags" then Atomic.incr created
        else if message = "hip_event_destroy" then Atomic.incr destroyed);
  case ctx (Unix.gettimeofday () +. 1.);
  hip_call_hook := None;
  Option.iter (failf "HIP refused %s") (Atomic.get refused);
  let created = Atomic.get created and destroyed = Atomic.get destroyed in
  if Array.mem "--report" Sys.argv then Printf.eprintf "%d events\n%!" created;
  if created <> destroyed then failf "%d events destroyed of %d" destroyed created;
  ignore (Sys.opaque_identity ctx)

(* Returns whether the case passed. *)
let run_in_process name =
  let arguments = Array.append [| Sys.executable_name; name |] Sys.argv in
  let pid = Unix.create_process Sys.executable_name arguments Unix.stdin Unix.stdout Unix.stderr in
  let verdict =
    match snd (Unix.waitpid [] pid) with
    | WEXITED 0 -> "PASS"
    | WEXITED code -> Printf.sprintf "FAIL: exit %d" code
    | WSIGNALED _ | WSTOPPED _ -> "FAIL: it crashed or hung"
  in
  Printf.printf "%s: %s\n%!" name verdict;
  verdict = "PASS"

let () =
  match List.assoc_opt (if Array.length Sys.argv > 1 then Sys.argv.(1) else "") cases with
  | Some case -> run case
  | None ->
      let passed = List.map (fun (name, _) -> run_in_process name) cases in
      if not (List.for_all Fun.id passed) then exit 1
