(* What the thread that began a capture can still do once the capturing stream was destroyed, there
   or on another thread. The golden records what HIP does, which [Graph.begin_capture] in hip.mli
   describes: if it changes with a new ROCm, so must the description.

   A call that HIP refuses here writes to the memory of the destroyed stream. So each case makes
   only one, on a capturing thread of its own that then ends, before anything there can use that
   memory again; and these cases have a process to themselves. *)
open Hip

let outcome f =
  match f () with () -> "accepted" | exception Hip_error { status; _ } -> error_name status

(* HIP refuses to synchronize a capturing stream, but destroys it. *)
let destroy stream = try Stream.destroy stream with Hip_error _ -> ()

let collect () =
  Gc.full_major ();
  Gc.full_major ()

(* Begins a capture and ends it by the destruction of its stream, which [thread] runs. *)
let[@inline never] begin_and_destroy ~thread mode =
  let stream = Stream.create () in
  Graph.begin_capture ~mode stream;
  thread (fun () -> destroy stream)

let[@inline never] begin_and_keep mode =
  let stream = Stream.create () in
  Graph.begin_capture ~mode stream;
  ref (Some stream)

(* The same by the finalizer. [thread] also drops the stream, so that no collection on another one
   can find it. *)
let begin_and_drop ~thread mode =
  let kept = begin_and_keep mode in
  thread (fun () ->
      kept := None;
      collect ())

let here f = f ()
let elsewhere = Test_support.on_another_thread

let ways =
  [
    ("Stream.destroy on the capturing thread", true, begin_and_destroy ~thread:here);
    ("Stream.destroy on another thread", false, begin_and_destroy ~thread:elsewhere);
    ("the finalizer on the capturing thread", true, begin_and_drop ~thread:here);
    ("the finalizer on another thread", false, begin_and_drop ~thread:elsewhere);
  ]

let () =
  init ();
  let ctx = Context.get_primary (Device.get ~ordinal:0) in
  Context.set_current ctx;
  let destroyed_on = ref None in
  hip_call_hook :=
    Some
      (fun ~message ~status:_ ->
        if message = "hip_stream_destroy" then destroyed_on := Some (Thread.id (Thread.self ())));
  let idle = Stream.create () and event = Event.create () in
  Event.record event idle;
  let allocate () = Deviceptr.mem_alloc ~size_in_bytes:64 in
  (* Freed at the end, on a thread where HIP does not refuse it. *)
  let allocated = ref [] in
  (* Each makes the call ready before the capture. *)
  let calls =
    [
      ("Deviceptr.mem_alloc", fun () () -> allocated := allocate () :: !allocated);
      ( "Deviceptr.mem_free",
        fun () ->
          let ptr = allocate () in
          fun () -> Deviceptr.mem_free ptr );
      ("Stream.synchronize", fun () () -> Stream.synchronize idle);
      ("Stream.is_ready", fun () () -> ignore (Stream.is_ready idle));
      ("Event.synchronize", fun () () -> Event.synchronize event);
      ("Event.query", fun () () -> ignore (Event.query event));
      ("Stream.synchronize of no_stream", fun () () -> Stream.synchronize Stream.no_stream);
    ]
  in
  let run mode ~on_capturing_thread end_capture prepare =
    let result = ref "" in
    elsewhere (fun () ->
        let call = prepare () in
        destroyed_on := None;
        end_capture mode;
        let after = outcome call in
        result :=
          if after = "accepted" then after
          else Printf.sprintf "%s, on another thread %s" after
              (let other = ref "" in
               elsewhere (fun () -> other := outcome call);
               !other);
        match !destroyed_on with
        | None -> result := "FAIL, the stream was not destroyed"
        | Some thread ->
            if (thread = Thread.id (Thread.self ())) <> on_capturing_thread then
              result := "FAIL, the stream was destroyed on the wrong thread");
    !result
  in
  List.iter
    (fun mode ->
      List.iter
        (fun (way, on_capturing_thread, end_capture) ->
          Printf.printf "%s, stream destroyed by %s\n"
            (Sexplib0.Sexp.to_string (Graph.sexp_of_capture_mode mode))
            way;
          List.iter
            (fun (name, prepare) ->
              (* Before running, so that a crash in the driver names its call. *)
              Printf.printf "  %s: %!" name;
              print_endline (run mode ~on_capturing_thread end_capture prepare))
            calls)
        ways)
    Graph.[ GLOBAL; THREAD_LOCAL; RELAXED ];
  List.iter Deviceptr.mem_free !allocated;
  ignore (Sys.opaque_identity ctx)
