open Hip

exception Hook of string

let[@inline never] drop create = ignore (Sys.opaque_identity (create ()))

let test name expected ?destroy create =
  let calls = ref [] in
  let hook ~message ~status =
    if message = expected then (
      calls := is_success status :: !calls;
      raise (Hook message))
  in
  (* Check outside the hook, whose own failures the finalizer must suppress. *)
  let check_calls () =
    if !calls <> [ true ] then failwith (name ^ ": incomplete or failed cleanup");
    calls := []
  in
  let previous = !hip_call_hook in
  Fun.protect
    ~finally:(fun () -> hip_call_hook := previous)
    (fun () ->
      hip_call_hook := Some hook;
      drop create;
      Gc.full_major ();
      check_calls ();
      Option.iter
        (fun destroy ->
          let resource = create () in
          (match destroy resource with
          | () -> failwith (name ^ ": direct cleanup suppressed the hook")
          | exception Hook message when message = expected -> ());
          check_calls ())
        destroy);
  Printf.printf "%s: PASS\n" name

let () =
  init ();
  let device = Device.get ~ordinal:0 in
  let ctx = Context.get_primary device in
  Context.set_current ctx;
  let live = Stream.get_total_live_streams () in
  test "stream" "hip_stream_destroy" ~destroy:Stream.destroy (fun () -> Stream.create ());
  if Stream.get_total_live_streams () <> live then failwith "stream still counted";
  test "event" "hip_event_destroy" (fun () -> Event.create ());
  let stream = Stream.create () in
  let capture () =
    Graph.begin_capture stream;
    Graph.end_capture stream
  in
  test "graph" "hip_graph_destroy" ~destroy:Graph.destroy capture;
  test "executable graph" "hip_graph_exec_destroy" ~destroy:Graph.exec_destroy (fun () ->
      Graph.instantiate (capture ()));
  Stream.destroy stream;
  let image =
    Hiprtc.compile_to_code ~hip_src:"extern \"C\" __global__ void probe() {}" ~name:"probe.hip"
      ~options:[] ~with_debug:false
  in
  test "module" "hip_module_unload" (fun () -> Module.load_data_ex image []);
  test "context" "hip_ctx_destroy" (fun () ->
      let context = Context.create [] device in
      ignore (Context.pop_current ());
      context);
  test "primary context" "hip_device_primary_ctx_release" (fun () -> Context.get_primary device);
  ignore (Sys.opaque_identity ctx)
