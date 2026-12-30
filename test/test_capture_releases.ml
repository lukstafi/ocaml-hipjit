(* What the collector finalizes while a graph is captured is released when the last open capture
   ends, whichever way it ends, and that capture is none the worse for it. *)
open Hip

(* The clean-up calls that HIP accepted or refused since this was last cleared, latest first. *)
let calls = ref []

let watched =
  [
    "hip_module_unload"; "hip_free"; "hip_free_async"; "hip_stream_synchronize";
    "hip_stream_destroy";
  ]

let record_call ~message ~status =
  if List.mem message watched then
    calls := (if is_success status then message else message ^ " refused") :: !calls

let collect () =
  Gc.full_major ();
  Gc.full_major ()

(* Values that only this list keeps, and how many of them were finalized since they were made. *)
type value = Value : 'a -> value

let values = ref []
let finalized = ref 0

let[@inline never] keep value =
  Gc.finalise (fun _ -> incr finalized) value;
  values := Value value :: !values

(* A kind of value: how to make and keep one, and what HIP receives when one is released. *)
type kind = { make : unit -> unit; releases : string list }

let size_in_bytes = 64
let failed = ref false

(* What went wrong in the current case. *)
let problems = ref []
let require what ok = if not ok then problems := what :: !problems
let show calls = "[" ^ String.concat "; " (List.rev calls) ^ "]"

let collect_during_capture () =
  let expected = List.length !values in
  values := [];
  collect ();
  require "the dropped values were not collected" (!finalized = expected);
  require ("released during the capture: " ^ show !calls) (!calls = [])

let end_capture stream =
  match Graph.end_capture stream with
  | graph -> Graph.destroy graph
  | exception exn -> require ("the capture failed: " ^ Printexc.to_string exn) false

let refused error f =
  match f () with
  | _ -> require ("expected " ^ error) false
  | exception Hip_error { status; _ } ->
      let name = error_name status in
      require (Printf.sprintf "expected %s, got %s" error name) (name = error)

(* Runs [scenario], which drops one value of each kind and ends every capture that it begins, and
   compares the clean-up calls: those of the values and [own], the scenario's. *)
let run_case ~own kinds scenario =
  values := [];
  finalized := 0;
  List.iter (fun kind -> kind.make ()) kinds;
  collect ();
  calls := [];
  scenario ();
  let released = !calls in
  let expected = own @ List.concat_map (fun kind -> kind.releases) kinds in
  require
    (Printf.sprintf "expected the calls %s, saw %s" (show (List.rev expected)) (show released))
    (List.sort compare released = List.sort compare expected);
  collect ();
  require ("released again: " ^ show !calls) (!calls = released)

let case label ?(own = []) kinds scenario =
  (* Before running, so that a crash in the driver names its case. *)
  Printf.printf "%s: %!" label;
  problems := [];
  (try run_case ~own kinds scenario
   with exn -> require ("raised " ^ Printexc.to_string exn) false);
  match !problems with
  | [] -> print_endline "PASS"
  | problems ->
      failed := true;
      Printf.printf "FAIL, %s\n%!" (String.concat ", " (List.rev problems))

let on_another_thread f =
  let result = ref (Ok ()) in
  Thread.join (Thread.create (fun () -> try f () with exn -> result := Error exn) ());
  Result.iter_error raise !result

(* Each capture has a stream of its own: ROCm 7.1 refuses work on a stream whose capture was
   invalidated. They are kept, so that only [begin_and_drop] adds a stream's clean-up. *)
let streams = ref []

let new_stream () =
  let stream = Stream.create () in
  streams := stream :: !streams;
  stream

let[@inline never] begin_and_drop () = Graph.begin_capture (Stream.create ())

let () =
  init ();
  hip_call_hook := Some record_call;
  let device = Device.get ~ordinal:0 in
  let ctx = Context.get_primary device in
  Context.set_current ctx;
  let attributes = Device.get_attributes device in
  let code =
    Hiprtc.compile_to_code ~hip_src:{|extern "C" __global__ void probe() {}|} ~name:"probe.hip"
      ~options:[ "--offload-arch=" ^ attributes.gcn_arch_name ]
      ~with_debug:false
  in
  let module_ =
    { make = (fun () -> keep (Module.load_data code)); releases = [ "hip_module_unload" ] }
  in
  let memory =
    { make = (fun () -> keep (Deviceptr.mem_alloc ~size_in_bytes)); releases = [ "hip_free" ] }
  in
  let idle_stream =
    {
      make = (fun () -> keep (Stream.create ()));
      releases = [ "hip_stream_synchronize"; "hip_stream_destroy" ];
    }
  in
  let pool_memory of_stream =
    if attributes.memory_pools_supported then
      [
        {
          make =
            (fun () ->
              keep (Stream.mem_alloc of_stream ~size_in_bytes);
              Stream.synchronize of_stream);
          releases = [ "hip_free_async" ];
        };
      ]
    else []
  in
  let both = [ module_; memory ] in
  List.iter
    (fun mode ->
      let name = Sexplib0.Sexp.to_string (Graph.sexp_of_capture_mode mode) in
      let capture ?(stream = new_stream ()) ?(on_thread = fun f -> f ()) label kinds =
        case (name ^ ", " ^ label) kinds (fun () ->
            Graph.begin_capture ~mode stream;
            on_thread collect_during_capture;
            end_capture stream)
      in
      capture "module and memory" both;
      capture "collected on another thread" ~on_thread:on_another_thread both;
      capture "idle stream" [ idle_stream ];
      let stream = new_stream () in
      capture "pool memory of the capturing stream" ~stream (pool_memory stream);
      capture "pool memory of another stream" (pool_memory (new_stream ()));
      (* ROCm 7.1 crashes when such memory is freed during a capture. *)
      capture "pool memory of the default stream" (pool_memory Stream.no_stream))
    Graph.[ GLOBAL; THREAD_LOCAL; RELAXED ];
  let stream = new_stream () and other = new_stream () in
  case "last of two captures" both (fun () ->
      Graph.begin_capture stream;
      Graph.begin_capture other;
      collect_during_capture ();
      end_capture stream;
      require "released before the second capture ended" (!calls = []);
      end_capture other);
  let stream = new_stream () in
  case "end refused on the wrong thread" both (fun () ->
      Graph.begin_capture stream;
      on_another_thread (fun () ->
          refused "hipErrorStreamCaptureWrongThread" (fun () -> Graph.end_capture stream));
      collect_during_capture ();
      end_capture stream);
  let stream = new_stream () in
  case "second begin refused" both (fun () ->
      Graph.begin_capture stream;
      refused "hipErrorIllegalState" (fun () -> Graph.begin_capture stream);
      collect_during_capture ();
      end_capture stream);
  case "begin refused" both (fun () ->
      refused "hipErrorStreamCaptureUnsupported" (fun () -> Graph.begin_capture Stream.no_stream);
      values := [];
      collect ());
  let stream = new_stream () in
  case "hook raised after the begin" both (fun () ->
      hip_call_hook := Some (fun ~message:_ ~status:_ -> raise Exit);
      (match Graph.begin_capture stream with
      | () -> require "the hook's exception was lost" false
      | exception Exit -> ());
      hip_call_hook := Some record_call;
      collect_during_capture ();
      end_capture stream);
  let explicit = Deviceptr.mem_alloc ~size_in_bytes in
  let stream = new_stream () in
  case "invalidated capture" ~own:[ "hip_free refused" ] both (fun () ->
      Graph.begin_capture stream;
      collect_during_capture ();
      (* An explicit free is not held. *)
      refused "hipErrorStreamCaptureUnsupported" (fun () -> Deviceptr.mem_free explicit);
      refused "hipErrorStreamCaptureInvalidated" (fun () -> Graph.end_capture stream));
  Deviceptr.mem_free explicit;
  let destroyed_capturing = [ "hip_stream_synchronize refused"; "hip_stream_destroy" ] in
  let stream = new_stream () in
  case "capturing stream destroyed" ~own:destroyed_capturing both (fun () ->
      Graph.begin_capture stream;
      collect_during_capture ();
      refused "hipErrorStreamCaptureUnsupported" (fun () -> Stream.destroy stream));
  (* The dropped stream does not wait for the other capture, and leaves it valid. *)
  let stream = new_stream () in
  case "capturing stream collected" ~own:destroyed_capturing both (fun () ->
      Graph.begin_capture stream;
      collect_during_capture ();
      begin_and_drop ();
      collect ();
      require
        ("the dropped stream was not destroyed alone: " ^ show !calls)
        (List.rev !calls = destroyed_capturing);
      end_capture stream);
  case "only capture's stream collected" ~own:destroyed_capturing both (fun () ->
      begin_and_drop ();
      values := [];
      collect ());
  ignore (Sys.opaque_identity ctx);
  if !failed then exit 1;
  (* The process can exit during a capture that holds a release. *)
  module_.make ();
  Graph.begin_capture (new_stream ());
  values := [];
  collect ()
