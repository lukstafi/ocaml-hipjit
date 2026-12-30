(* What the collector finalizes while a graph is captured is released by a later collection, once
   the last open capture has ended, whichever way it ends, and that capture is none the worse for
   it. *)
open Hip

(* The clean-up calls that HIP accepted or refused since this was last cleared, latest first. *)
let calls = ref []

let watched =
  [
    "hip_module_unload"; "hip_free"; "hip_free_async"; "hip_stream_synchronize";
    "hip_stream_destroy"; "hip_ctx_destroy"; "hip_device_primary_ctx_release"; "hip_get_device";
    "hip_set_device"; "hip_pointer_get_attribute";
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

let collect_during_capture ?(at_once = []) () =
  let expected = List.length !values in
  values := [];
  collect ();
  require "the dropped values were not collected" (!finalized = expected);
  require
    ("released during the capture: " ^ show !calls)
    (List.sort compare !calls = List.sort compare at_once)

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

(* Runs [scenario], which drops one value of each kind and ends every capture that it begins,
   collects, and compares the clean-up calls: those of the values and [own], the scenario's. Several
   values can be finalized in any order. *)
let run_case ~own kinds scenario =
  values := [];
  finalized := 0;
  List.iter (fun kind -> kind.make ()) kinds;
  collect ();
  calls := [];
  scenario ();
  collect ();
  let released = !calls in
  let expected = List.rev (own @ List.concat_map (fun kind -> kind.releases) kinds) in
  let comparable = match kinds with [ _ ] -> Fun.id | _ -> List.sort compare in
  require
    (Printf.sprintf "expected the calls %s, saw %s" (show expected) (show released))
    (comparable released = comparable expected);
  collect ();
  require ("released again: " ^ show !calls) (!calls = released)

let report label run =
  (* Before running, so that a crash in the driver names its case. *)
  Printf.printf "%s: %!" label;
  problems := [];
  (try run () with exn -> require ("raised " ^ Printexc.to_string exn) false);
  match !problems with
  | [] -> print_endline "PASS"
  | problems ->
      failed := true;
      Printf.printf "FAIL, %s\n%!" (String.concat ", " (List.rev problems))

let case label ?(own = []) kinds scenario =
  report label (fun () -> run_case ~own kinds scenario)

(* [scenario ~overlap] passes its call to [overlap], which runs [nested] at a later allocation of
   the call each time, until the call has no more. [nested] tells whether it met what the case is
   about; so does an exception that it raises for the call. *)
let overlapping ?(own = []) label kind ~nested scenario =
  report label (fun () ->
      let hits = ref 0 in
      let rec from offset =
        let ran = ref false in
        run_case ~own [ kind ]
          (scenario ~overlap:(fun call ->
               let before = !hits in
               let nested () =
                 match nested () with
                 | met -> if met then incr hits
                 | exception exn ->
                     incr hits;
                     raise exn
               in
               ran := Test_support.with_nested_at offset ~nested call;
               !hits > before));
        if !ran && !problems = [] then from (offset + 5)
      in
      from 0;
      require "the call was never overlapped as intended" (!hits > 0))

let begins stream =
  match Graph.begin_capture stream with () -> true | exception Hip_error _ -> false

(* The streams are kept, so that only [begin_and_drop] adds a stream's clean-up. *)
let streams = ref []

let new_stream () =
  let stream = Stream.create () in
  streams := stream :: !streams;
  stream

(* Begins a capture as other code would, which hipjit knows nothing of. *)
let begin_uncounted stream =
  match Stream.sexp_of_t stream with
  | List [ _; _; List [ Atom "stream"; Atom address ]; _ ] ->
      let handle = Scanf.sscanf address "@%nx" Ctypes.ptr_of_raw_address in
      let status =
        Hip_ffi.C.begin_capture
          Ctypes.(coerce (ptr void) Hip_ffi.Bindings_types.hip_stream handle)
          HIP_STREAM_CAPTURE_MODE_GLOBAL ~attempt:ignore ~refused:ignore
      in
      require "HIP refused to begin the capture" (status = HIP_SUCCESS)
  | _ -> failwith "the stream's handle was not found"

let[@inline never] begin_and_drop () = Graph.begin_capture (Stream.create ())

let () =
  init ();
  hip_call_hook := Some record_call;
  let device = Device.get ~ordinal:0 in
  let ctx = Context.get_primary device in
  Context.set_current ctx;
  let attributes = Device.get_attributes device in
  let code =
    Hiprtc.compile_to_code ~hip_src:Test_support.spin_source ~name:"spin.hip"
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
          releases =
            (* With the switches to the memory's own device and back. *)
            (if of_stream == Stream.no_stream then
             [
               "hip_pointer_get_attribute"; "hip_get_device"; "hip_set_device"; "hip_free_async";
               "hip_set_device";
             ]
            else [ "hip_free_async" ]);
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
            on_thread (fun () -> collect_during_capture ());
            end_capture stream)
      in
      capture "module and memory" both;
      capture "collected on another thread" ~on_thread:Test_support.on_another_thread both;
      capture "idle stream" [ idle_stream ];
      let stream = new_stream () in
      capture "pool memory of the capturing stream" ~stream (pool_memory stream);
      capture "pool memory of another stream" (pool_memory (new_stream ()));
      (* ROCm 7.1 crashes when such memory is freed during a capture. *)
      capture "pool memory of the default stream" (pool_memory Stream.no_stream))
    Graph.[ GLOBAL; THREAD_LOCAL; RELAXED ];
  case "hook raises while default stream memory is freed" (pool_memory Stream.no_stream) (fun () ->
      hip_call_hook :=
        Some
          (fun ~message ~status ->
            record_call ~message ~status;
            raise Exit);
      values := [];
      collect ();
      hip_call_hook := Some record_call);
  let stream = new_stream () and other = new_stream () in
  case "last of two captures" both (fun () ->
      Graph.begin_capture stream;
      Graph.begin_capture other;
      collect_during_capture ();
      end_capture stream;
      collect ();
      require "released before the second capture ended" (!calls = []);
      end_capture other);
  let stream = new_stream () in
  case "end refused on the wrong thread" both (fun () ->
      Graph.begin_capture stream;
      Test_support.on_another_thread (fun () ->
          refused "hipErrorStreamCaptureWrongThread" (fun () -> Graph.end_capture stream));
      collect_during_capture ();
      end_capture stream);
  let stream = new_stream () in
  case "second begin refused" both (fun () ->
      Graph.begin_capture stream;
      refused "hipErrorIllegalState" (fun () -> Graph.begin_capture stream);
      collect_during_capture ();
      end_capture stream);
  (* The stream takes part in the capture of another one, which alone can end it. *)
  let stream = new_stream () and joined = new_stream () in
  let fork = Event.create () and join = Event.create () in
  case "begin and end refused on a joined stream" both (fun () ->
      Graph.begin_capture stream;
      Event.record fork stream;
      Event.wait joined fork;
      refused "hipErrorIllegalState" (fun () -> Graph.begin_capture joined);
      refused "hipErrorStreamCaptureUnmatched" (fun () -> Graph.end_capture joined);
      Event.record join joined;
      Event.wait stream join;
      collect_during_capture ();
      end_capture stream);
  let stream = new_stream () in
  overlapping "begin overlapped by a begin and an end" memory
    ~nested:(fun () ->
      let began = begins stream in
      if began then Graph.destroy (Graph.end_capture stream);
      began)
    (fun ~overlap () ->
      ignore (overlap (fun () -> Graph.begin_capture stream));
      collect_during_capture ();
      end_capture stream);
  let stream = new_stream () in
  overlapping "end overlapped by a begin" memory
    ~nested:(fun () -> begins stream)
    (fun ~overlap () ->
      Graph.begin_capture stream;
      if overlap (fun () -> end_capture stream) then (
        collect_during_capture ();
        end_capture stream)
      else (
        values := [];
        collect ()));
  (* A finalizer destroys the stream at any point of a begin or an end, or ends its capture or raises
     after HIP's answer. The capture is counted off once all the same: it and the next one hold the
     release until they end. *)
  let ends stream =
    match Graph.end_capture stream with
    | graph ->
        Graph.destroy graph;
        true
    | exception (Hip_error _ | Use_after_free _) -> false
  in
  let is_capturing stream = not (begins stream && ends stream) in
  (* Destroys the stream at every point of the overlapped call, and tells whether this one is after
     HIP's answer. The stream is [capturing] from there on, or no longer. *)
  let destroy_and_tell ~capturing stream =
    let answered = is_capturing stream = capturing in
    (try Stream.destroy stream with Hip_error _ -> ());
    answered
  in
  let raise_if met = if met then raise Exit else false in
  let holds_until_its_end stream =
    collect_during_capture ();
    end_capture stream
  in
  let next_holds stream =
    calls := [];
    Graph.begin_capture stream;
    holds_until_its_end stream
  in
  let begin_ stream = Graph.begin_capture stream in
  let end_ stream = ignore (ends stream) in
  let destroy stream = try Stream.destroy stream with Hip_error _ -> () in
  let is_destroyed stream =
    match Stream.is_ready stream with
    | _ | (exception Hip_error _) -> false
    | exception Use_after_free _ -> true
  in
  let other = new_stream () in
  (* An exception at every allocation of [Stream.destroy], also at the last ones, which a real
     finalizer cannot be made to meet. HIP destroys the stream once, and the steps that the exception
     did not hit are done as well. *)
  let destruction_at_each_allocation what ~capturing =
    report ("destruction of " ^ what ^ " with an exception at each allocation") (fun () ->
        let met = ref false and destroyed = ref 0 in
        (* Counts before it allocates, where the exception can come too. *)
        let hook ~message ~status =
          if message = "hip_stream_destroy" && is_success status then incr destroyed;
          record_call ~message ~status
        in
        let rec from n =
          let live = Stream.get_total_live_streams () in
          let more = ref false and raised = ref false in
          run_case ~own:[] [ memory ] (fun () ->
              let stream = Stream.create () in
              let events = List.init 3 (fun _ -> Delimited_event.record stream) in
              if capturing then begin_ stream;
              destroyed := 0;
              more :=
                Test_support.at_allocation n
                  (fun () ->
                    if is_destroyed stream then met := true;
                    raise Exit)
                  (fun () -> try Stream.destroy stream with _ -> raised := true);
              require "the exception was lost" (!raised || not !more);
              (* Does nothing, unless the exception came before the destruction began. *)
              destroy stream;
              require (Printf.sprintf "HIP destroyed it %d times" !destroyed) (!destroyed = 1);
              require "wrong live count" (Stream.get_total_live_streams () = live);
              (* HIP refuses to synchronize them during a capture: their finalizers release them. *)
              if not capturing then
                require "more than one event was not released"
                  (List.length (List.filter Delimited_event.is_released events) >= 2);
              next_holds other);
          if !problems <> [] then require (Printf.sprintf "at allocation %d" n) false
          else if !more then from (n + 1)
        in
        hip_call_hook := Some hook;
        Fun.protect ~finally:(fun () -> hip_call_hook := Some record_call) (fun () -> from 1);
        require "no exception came during the destruction" (!met || not Test_support.has_memprof))
  in
  (* Before any capturing stream is destroyed so: a capture that this left open would make it fail. *)
  destruction_at_each_allocation "an idle stream" ~capturing:false;
  List.iter
    (fun (label, nested, scenario) ->
      let stream = ref other in
      overlapping label memory
        ~nested:(fun () -> nested !stream)
        (fun ~overlap () ->
          stream := new_stream ();
          let overlap call =
            ignore (overlap (fun () -> try call !stream with Exit | Use_after_free _ -> ()))
          in
          scenario ~overlap !stream;
          collect ();
          (* HIP gets slower with every stream that is left. *)
          let released = !calls in
          Stream.destroy !stream;
          calls := released))
    [
      ( "end overlapped by the stream's destruction",
        destroy_and_tell ~capturing:false,
        fun ~overlap stream ->
          begin_ stream;
          overlap end_;
          next_holds other );
      ( "begin overlapped by the stream's destruction",
        destroy_and_tell ~capturing:true,
        fun ~overlap stream ->
          overlap begin_;
          end_ stream;
          next_holds other );
      ( "begin overlapped by an end and the stream's destruction",
        (fun stream -> ends stream && destroy_and_tell ~capturing:false stream),
        fun ~overlap stream ->
          overlap begin_;
          end_ stream;
          next_holds other );
      ( "end overlapped by a finalizer that raises",
        (fun stream -> raise_if (not (is_capturing stream))),
        fun ~overlap stream ->
          begin_ stream;
          overlap end_;
          next_holds stream );
      ( "begin overlapped by a finalizer that raises",
        (fun stream -> raise_if (is_capturing stream)),
        fun ~overlap stream ->
          overlap begin_;
          holds_until_its_end stream );
      ( "capture after a begin overlapped by a finalizer that raises",
        (fun stream -> raise_if (is_capturing stream)),
        fun ~overlap stream ->
          overlap begin_;
          end_ stream;
          next_holds stream );
      ( "begin overlapped by an end and a finalizer that raises",
        (fun stream -> raise_if (ends stream)),
        fun ~overlap stream ->
          overlap begin_;
          end_ stream;
          next_holds stream );
      ( "destruction of a capturing stream overlapped by a finalizer that raises",
        (fun stream -> raise_if (is_destroyed stream)),
        fun ~overlap stream ->
          begin_ stream;
          overlap destroy;
          next_holds other );
    ];
  destruction_at_each_allocation "a capturing stream" ~capturing:true;
  (* The same for a begin and an end. The capture can be open or not after the exception, so [end_]
     ends it if it is. The next capture shows a wrong count: one too low lets the release go during
     it, and one too high keeps the release from ever coming. *)
  let stream = new_stream () in
  List.iter
    (fun (what, prepare, call) ->
      report (what ^ " with an exception at each allocation") (fun () ->
          let raised = ref false in
          let rec from n =
            let more = ref false in
            run_case ~own:[] [ memory ] (fun () ->
                prepare stream;
                raised := false;
                more :=
                  Test_support.at_allocation n
                    (fun () -> raise Exit)
                    (fun () -> try call stream with _ -> raised := true);
                require "the exception was lost" (!raised || not !more);
                end_ stream;
                next_holds stream);
            if !problems <> [] then require (Printf.sprintf "at allocation %d" n) false
            else if !more then from (n + 1)
            else require "the call was never interrupted" (n > 1 || not Test_support.has_memprof)
          in
          from 1))
    [
      ("begin", ignore, begin_);
      ("end", begin_, fun stream -> ignore (Graph.end_capture stream));
      ("end of a capture that other code began", begin_uncounted,
        fun stream -> ignore (Graph.end_capture stream));
    ];
  (* Destroying a context can pop the context stack of the thread, so it does not move to another
     one, and HIP allows it. *)
  let context =
    {
      make =
        (fun () ->
          keep (Context.create [] device);
          ignore (Context.pop_current ()));
      releases = [ "hip_ctx_destroy" ];
    }
  in
  let primary_context =
    {
      make = (fun () -> keep (Context.get_primary device));
      releases = [ "hip_device_primary_ctx_release" ];
    }
  in
  let stream = new_stream () in
  case "contexts are not held" [ context; primary_context ] (fun () ->
      Graph.begin_capture stream;
      collect_during_capture ~at_once:[ "hip_ctx_destroy"; "hip_device_primary_ctx_release" ] ();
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
  (* The stream and the others of its capture take work and captures again, and what was held during
     the capture is freed on them. *)
  let usable name stream =
    let attempt what f =
      try f ()
      with exn -> require (Printf.sprintf "%s: %s: %s" name what (Printexc.to_string exn)) false
    in
    attempt "synchronize" (fun () -> Stream.synchronize stream);
    attempt "record" (fun () -> Event.record (Event.create ()) stream);
    attempt "capture" (fun () ->
        Graph.begin_capture stream;
        Graph.destroy (Graph.end_capture stream))
  in
  List.iter
    (fun mode ->
      let stream = new_stream () and joined = new_stream () in
      let fork = Event.create () and join = Event.create () in
      case
        (Sexplib0.Sexp.to_string (Graph.sexp_of_capture_mode mode)
        ^ ", streams of an invalidated capture")
        ~own:[ "hip_stream_synchronize refused" ]
        (both @ pool_memory stream @ pool_memory joined)
        (fun () ->
          Graph.begin_capture ~mode stream;
          Event.record fork stream;
          Event.wait joined fork;
          Event.record join joined;
          Event.wait stream join;
          collect_during_capture ();
          refused "hipErrorStreamCaptureUnsupported" (fun () -> Stream.synchronize stream);
          refused "hipErrorStreamCaptureInvalidated" (fun () -> Graph.end_capture stream);
          collect ();
          let released = !calls in
          usable "stream" stream;
          usable "joined stream" joined;
          calls := released))
    Graph.[ GLOBAL; THREAD_LOCAL; RELAXED ];
  let target = Deviceptr.mem_alloc ~size_in_bytes in
  let read = Bigarray.(Array1.create int8_unsigned c_layout 1) in
  let write value stream =
    Stream.memset_d8 target (Unsigned.UChar.of_int value) ~length:1 stream
  in
  let spin = Module.get_function (Module.load_data code) ~name:"spin" in
  let invalidate stream =
    Graph.begin_capture ~mode:RELAXED stream;
    refused "hipErrorStreamCaptureUnsupported" (fun () -> Stream.synchronize stream)
  in
  (* The work of [forked] in the capture is not joined back to [stream]. *)
  let unjoin ?(mode = Graph.RELAXED) ?(forked = new_stream ()) stream =
    let fork = Event.create () in
    Graph.begin_capture ~mode stream;
    write 1 stream;
    Event.record fork stream;
    Event.wait forked fork;
    write 2 forked;
    write 3 stream
  in
  let end_unjoined stream =
    refused "hipErrorStreamCaptureUnjoined" (fun () -> Graph.end_capture stream)
  in
  List.iter
    (fun mode ->
      let stream = new_stream () and forked = new_stream () and other = new_stream () in
      case
        (Sexplib0.Sexp.to_string (Graph.sexp_of_capture_mode mode)
        ^ ", streams of an unjoined capture")
        (both @ pool_memory stream @ pool_memory forked @ pool_memory other)
        (fun () ->
          unjoin ~mode ~forked stream;
          collect_during_capture ();
          end_unjoined stream;
          collect ();
          let released = !calls in
          usable "stream" stream;
          usable "forked stream" forked;
          usable "stream outside the capture" other;
          calls := released))
    Graph.[ GLOBAL; THREAD_LOCAL; RELAXED ];
  (* [Graph.end_capture] keeps the runtime lock, so it must not wait for the stream. *)
  report "end of an unjoined capture with work pending" (fun () ->
      let stream = new_stream () in
      let result = Bigarray.(Array1.create int32 c_layout 1) in
      Deviceptr.memset_d32 target 0 ~length:1;
      Stream.launch_kernel spin ~grid_dim_x:1 ~block_dim_x:1 ~shared_mem_bytes:0 stream
        [ Stream.Tensor target ];
      unjoin stream;
      end_unjoined stream;
      require "it waited for the work" (not (Stream.is_ready stream));
      Stream.synchronize stream;
      Deviceptr.memcpy_D_to_H ~dst:(Bigarray.genarray_of_array1 result) ~src:target ();
      require "the work was lost" (result.{0} = Test_support.spin_of_zero));
  let end_invalidated stream =
    match Graph.end_capture stream with
    | graph ->
        Graph.destroy graph;
        require "a graph that nobody captured was returned" false
    | exception Hip_error _ -> ()
  in
  (* What a finalizer or another thread does on the stream at any point of [Graph.end_capture] comes
     before all of its HIP calls or after them: nothing lands in the empty capture, and that
     capture's graph stays private. *)
  List.iter
    (fun (who, run) ->
      let stream = new_stream () in
      let captured = ref false in
      overlapping ("end of an invalidated capture overlapped by " ^ who) memory
        ~own:[ "hip_stream_synchronize refused" ]
        ~nested:(fun () ->
          let ended_first = ref false in
          run (fun () ->
              match write 1 stream with
              | () ->
                  end_invalidated stream;
                  Graph.begin_capture ~mode:RELAXED stream;
                  captured := true
              | exception Hip_error _ ->
                  (* The invalidated capture is still open. The overlapped call finds none. *)
                  ended_first := true;
                  end_invalidated stream;
                  write 1 stream);
          !ended_first)
        (fun ~overlap () ->
          write 0 stream;
          Stream.synchronize stream;
          calls := [];
          captured := false;
          invalidate stream;
          let overlapped = overlap (fun () -> end_invalidated stream) in
          (* A capture begun meanwhile is still open. The captures are counted right: this one holds
             the release. *)
          let written = overlapped || !captured in
          if not !captured then Graph.begin_capture ~mode:RELAXED stream;
          collect_during_capture ~at_once:[ "hip_stream_synchronize refused" ] ();
          end_capture stream;
          collect ();
          let released = !calls in
          Stream.synchronize stream;
          Deviceptr.memcpy_D_to_H ~dst:(Bigarray.genarray_of_array1 read) ~src:target ();
          calls := released;
          require "accepted work was lost" (read.{0} = if written then 1 else 0)))
    [ ("a finalizer", fun f -> f ()); ("another thread", Test_support.on_another_thread) ];
  (* Neither thread waits for the other, so that either can be anywhere in its call. *)
  let forked = new_stream () in
  List.iter
    (fun (what, spoil) ->
      let stream = new_stream () in
      case ("end of an " ^ what ^ " capture raced by another thread") both (fun () ->
          for _ = 1 to 200 do
            spoil stream;
            let thread = Thread.create (fun () -> end_invalidated stream) () in
            end_invalidated stream;
            Thread.join thread
          done;
          calls := [];
          usable "stream" stream;
          calls := [];
          Graph.begin_capture stream;
          collect_during_capture ();
          end_capture stream))
    [ ("invalidated", invalidate); ("unjoined", fun stream -> unjoin ~forked stream) ];
  (* What the hook raises for the empty capture is suppressed, so it hears of all of it. *)
  List.iter
    (fun (what, spoil, query) ->
      report ("hook raises while the stream of an " ^ what ^ " capture is made usable") (fun () ->
          let stream = new_stream () in
          spoil stream;
          let heard = ref [] in
          hip_call_hook :=
            Some
              (fun ~message ~status ->
                (* An event that an earlier step dropped can be collected at any point. *)
                if message <> "hip_event_destroy" then
                  heard := (message, is_success status) :: !heard;
                raise Exit);
          (match Graph.end_capture stream with
          | _ -> require "the hook's exception was lost" false
          | exception Exit -> ());
          hip_call_hook := Some record_call;
          require "unexpected calls"
            (List.rev !heard
            = (("hip_stream_end_capture", false) :: query)
              @ [
                  ("hip_stream_begin_capture", true);
                  ("hip_stream_end_capture", true);
                  ("hip_graph_destroy", true);
                ]);
          usable "stream" stream))
    [
      ("invalidated", invalidate, []);
      ("unjoined", (fun stream -> unjoin stream), [ ("hip_stream_query", false) ]);
    ];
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
  let stream = new_stream () in
  case "hook raised after the begin and after the end" both (fun () ->
      let lost_in call =
        match call () with
        | () -> require "the hook's exception was lost" false
        | exception Exit -> hip_call_hook := Some record_call
      in
      hip_call_hook := Some (fun ~message:_ ~status:_ -> raise Exit);
      lost_in (fun () -> Graph.begin_capture stream);
      collect_during_capture ();
      (* The other calls of the hook release nothing, not even after the capture: the graph that HIP
         returned has no owner until it is destroyed. *)
      let destroyed = ref false in
      hip_call_hook :=
        Some
          (fun ~message ~status ->
            record_call ~message ~status;
            if message = "hip_graph_destroy" then destroyed := true;
            if message = "hip_stream_end_capture" then (
              ignore (begins Stream.no_stream);
              raise Exit));
      lost_in (fun () -> ignore (Graph.end_capture stream));
      require "the graph was not destroyed" !destroyed;
      require ("released by the end of the capture: " ^ show !calls) (!calls = []));
  (* OCaml does not run a finalizer inside another one, so a capture that one begins cannot come
     between the calls of a release. The hook makes a collection there, which finds [garbage]. *)
  let stream = new_stream () in
  case "release overlapped by a collection" [ idle_stream ] (fun () ->
      Graph.begin_capture stream;
      collect_during_capture ();
      let garbage = Weak.create 1 and in_release = ref false and began = ref false in
      let begin_later () =
        require "a capture began in the middle of a release" (not !in_release);
        began := begins stream
      in
      let[@inline never] drop_garbage () =
        let value = ref 0 in
        Weak.set garbage 0 (Some value);
        Gc.finalise_last begin_later value
      in
      hip_call_hook :=
        Some
          (fun ~message ~status ->
            record_call ~message ~status;
            if message = "hip_stream_synchronize" then (
              in_release := true;
              drop_garbage ();
              collect ();
              require "the collection did not find the garbage" (not (Weak.check garbage 0)))
            else if message = "hip_stream_destroy" then in_release := false);
      end_capture stream;
      collect ();
      hip_call_hook := Some record_call;
      require "no capture began after the release" !began;
      end_capture stream);
  (* Another finalizer can make a value reachable again. During a capture it is as good as new. The
     value is dropped with the others. *)
  let saved_by_finalizer make =
    let saved = ref None in
    let[@inline never] add () =
      let value = make () in
      Gc.finalise
        (fun value ->
          incr finalized;
          saved := Some value)
        value;
      values := Value value :: !values
    in
    add ();
    saved
  in
  let[@inline never] use saved f =
    match !saved with
    | None -> require "the value was not saved" false
    | Some value ->
        saved := None;
        f value
  in
  let stream = new_stream () in
  case "memory saved by a finalizer is captured" ~own:[ "hip_stream_synchronize"; "hip_free" ] []
    (fun () ->
      let saved = saved_by_finalizer (fun () -> Deviceptr.mem_alloc ~size_in_bytes) in
      Graph.begin_capture stream;
      collect_during_capture ();
      use saved (fun ptr ->
          Stream.launch_kernel spin ~grid_dim_x:1 ~block_dim_x:1 ~shared_mem_bytes:0 stream
            [ Stream.Tensor ptr ]);
      let graph = Graph.end_capture stream in
      (* Leaves the graph alone to retain what it captured. *)
      Stream.synchronize stream;
      collect ();
      require ("freed before the graph: " ^ show !calls) (!calls = [ "hip_stream_synchronize" ]);
      ignore (Sys.opaque_identity graph));
  let stream = new_stream () in
  case "a stream saved by a finalizer begins a capture" ~own:destroyed_capturing both (fun () ->
      let saved = saved_by_finalizer (fun () -> Stream.create ()) in
      Graph.begin_capture stream;
      collect_during_capture ();
      use saved Graph.begin_capture;
      end_capture stream);
  (* The process can exit while a release waits. *)
  report "exit during a capture" (fun () ->
      values := [];
      finalized := 0;
      module_.make ();
      calls := [];
      Graph.begin_capture (new_stream ());
      collect_during_capture ());
  ignore (Sys.opaque_identity (ctx, spin));
  if !failed then exit 1
