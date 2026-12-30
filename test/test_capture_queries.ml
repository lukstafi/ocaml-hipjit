(* What asking about a stream or an event, or waiting for it or for the device, does to an open
   graph capture. The golden records what HIP does, which [Graph.begin_capture] in hip.mli
   describes: if it changes with a new ROCm, so must the description. *)
open Hip

(* What the calls are made on. The events are the last ones recorded on the stream. *)
type target = { stream : Stream.t; event : Event.t; delimited : Delimited_event.t }

let record stream =
  let event = Event.create () in
  Event.record event stream;
  { stream; event; delimited = Delimited_event.record stream }

(* A refusal must leave the event unreleased: repeating the call would otherwise not reach HIP. *)
let synchronize_delimited event =
  match Delimited_event.synchronize event with
  | () -> if not (Delimited_event.is_released event) then failwith "the event was not released"
  | exception (Hip_error _ as refusal) ->
      if Delimited_event.is_released event then failwith "a refused call released the event";
      raise refusal

let on_stream =
  [
    ("Stream.is_ready", fun target -> ignore (Stream.is_ready target.stream));
    ("Stream.synchronize", fun target -> Stream.synchronize target.stream);
  ]

let on_event =
  [
    ("Event.query", fun target -> ignore (Event.query target.event));
    ("Event.synchronize", fun target -> Event.synchronize target.event);
    ("Delimited_event.query", fun target -> ignore (Delimited_event.query target.delimited));
    ("Delimited_event.synchronize", fun target -> synchronize_delimited target.delimited);
    ( "Stream.total_unreleased_unfinished_delimited_events",
      fun target -> ignore (Stream.total_unreleased_unfinished_delimited_events target.stream) );
  ]

(* These wait for the current device, and ignore the target. *)
let on_device = [ ("Context.synchronize", fun _ -> Context.synchronize ()) ]

let outcome = Test_support.outcome

(* [begin_] calls [capture], which begins the capture of the stream, and returns the target. [next]
   names a further call on the target before the capture ends. *)
let run ~mode ~thread ~begin_ ?next call =
  let stream = Stream.create () in
  let target = begin_ ~capture:(fun () -> Graph.begin_capture ~mode stream) stream in
  let called = ref "" in
  thread (fun () -> called := outcome (fun () -> call target));
  let next =
    match next with
    | None -> ""
    | Some (name, f) -> Printf.sprintf ", then %s %s" name (outcome (fun () -> f target))
  in
  let ended = outcome (fun () -> Graph.destroy (Graph.end_capture stream)) in
  (* However the capture ended, HIP takes the same call now. *)
  let after = outcome (fun () -> call target) in
  Printf.sprintf "call %s%s, capture %s%s" !called next ended
    (if after = "accepted" then "" else ", call after the capture " ^ after)

let modes = Graph.[ GLOBAL; THREAD_LOCAL; RELAXED ]
let mode_name mode = Sexplib0.Sexp.to_string (Graph.sexp_of_capture_mode mode)

let cases =
  List.concat_map
    (fun mode ->
      let name = mode_name mode in
      [
        (name, mode, fun f -> f ());
        (name ^ " on another thread", mode, Test_support.on_another_thread);
      ])
    modes

(* Prints for each call its different results, and the modes and threads that have each. *)
let report ?next name begin_ calls =
  Printf.printf "%s\n" name;
  List.iter
    (fun (call_name, call) ->
      (* Before running, so that a crash in the driver names its call. *)
      Printf.printf "  %s\n%!" call_name;
      let results =
        List.map (fun (case, mode, thread) -> (run ~mode ~thread ~begin_ ?next call, case)) cases
      in
      List.iter
        (fun result ->
          let same = List.filter (fun (other, _) -> other = result) results in
          let where =
            if List.length same = List.length cases then "any mode and thread"
            else String.concat ", " (List.map snd same)
          in
          Printf.printf "    %s: %s\n%!" where result)
        (List.sort_uniq compare (List.map fst results)))
    calls

(* One call while a capture in each mode is open: does it reach them all? *)
let report_simultaneous (call_name, call) =
  Printf.printf "  %s\n%!" call_name;
  let captures = List.map (fun mode -> (mode, Stream.create ())) modes in
  List.iter (fun (mode, stream) -> Graph.begin_capture ~mode stream) captures;
  let called = outcome call in
  let ended =
    List.map
      (fun (mode, stream) ->
        mode_name mode ^ " capture "
        ^ outcome (fun () -> Graph.destroy (Graph.end_capture stream)))
      captures
  in
  Printf.printf "    call %s, %s\n%!" called (String.concat ", " ended)

let () =
  init ();
  let ctx = Context.get_primary (Device.get ~ordinal:0) in
  Context.set_current ctx;
  report "the capturing stream, events recorded during the capture"
    (fun ~capture stream ->
      capture ();
      record stream)
    (on_stream @ on_event);
  report "the capturing stream, events recorded before the capture"
    (fun ~capture stream ->
      let target = record stream in
      capture ();
      target)
    on_event;
  let memory = Deviceptr.mem_alloc ~size_in_bytes:1 in
  let write target = Stream.memset_d8 memory Unsigned.UChar.zero ~length:1 target.stream in
  report "a stream that joined the capture" ~next:("work", write)
    (fun ~capture stream ->
      let joined = Stream.create () and fork = Event.create () in
      capture ();
      Event.record fork stream;
      Event.wait joined fork;
      let target = record joined in
      Event.wait stream target.event;
      target)
    (on_stream @ on_event);
  let elsewhere stream ~capture _ =
    let target = record (stream ()) in
    capture ();
    target
  in
  report "another stream" (elsewhere (fun () -> Stream.create ())) (on_stream @ on_event);
  report "the default stream" (elsewhere (fun () -> Stream.no_stream)) (on_stream @ on_event);
  report "the current device" (elsewhere (fun () -> Stream.no_stream)) on_device;
  print_endline "the current device, a capture in each mode at once";
  report_simultaneous ("Context.synchronize", Context.synchronize);
  ignore (Sys.opaque_identity ctx)
