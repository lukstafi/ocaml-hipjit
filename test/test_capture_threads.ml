(* What the thread that began a capture can still do once the capturing stream was destroyed, there
   or on another thread. The golden records what HIP does, which [Graph.begin_capture] in hip.mli
   describes: if it changes with a new ROCm, so must the description.

   A call that HIP refuses here writes to the memory of the destroyed stream. So each case makes
   only one, on a capturing thread of its own that then ends, before anything there can use that
   memory again; and these cases have a process to themselves. *)
open Hip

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

(* Runs in the hook of a stream-ordered free, which holds the stream's handle meanwhile. *)
let during_free = ref ignore

(* The capturing thread calls [Stream.destroy], but another one is freeing, so that one has HIP
   destroy the stream. *)
let begin_and_hand_over mode =
  let stream = Stream.create () in
  let ptr = Stream.mem_alloc stream ~size_in_bytes:64 in
  let lock = Mutex.create () and changed = Condition.create () in
  let freeing = ref false and handed_over = ref false in
  let set flag =
    Mutex.lock lock;
    flag := true;
    Condition.broadcast changed;
    Mutex.unlock lock
  and wait_for flag =
    Mutex.lock lock;
    while not !flag do
      Condition.wait changed lock
    done;
    Mutex.unlock lock
  in
  (during_free :=
     fun () ->
       set freeing;
       wait_for handed_over);
  let free = Thread.create (fun () -> Stream.mem_free stream ptr) () in
  wait_for freeing;
  during_free := ignore;
  Graph.begin_capture ~mode stream;
  destroy stream;
  set handed_over;
  Thread.join free

let ways =
  [
    ("Stream.destroy on the capturing thread", true, begin_and_destroy ~thread:here);
    ("Stream.destroy on another thread", false, begin_and_destroy ~thread:elsewhere);
    ("a free on another thread, after Stream.destroy", false, begin_and_hand_over);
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
      (fun ~message ~status ->
        if message = "hip_free_async" then !during_free ();
        if message = "hip_stream_destroy" && is_success status then
          destroyed_on := Some (Thread.id (Thread.self ())));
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
        match !destroyed_on with
        | None -> result := "FAIL, HIP did not destroy the stream"
        | Some thread when (thread = Thread.id (Thread.self ())) <> on_capturing_thread ->
            result := "FAIL, the stream was destroyed on the wrong thread"
        | Some _ ->
            result := Test_support.outcome call;
            if !result <> "accepted" then
              elsewhere (fun () ->
                  result := !result ^ ", on another thread " ^ Test_support.outcome call));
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
