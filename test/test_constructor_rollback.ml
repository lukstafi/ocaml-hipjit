(* What each constructor releases when [hip_call_hook] raises after the driver created something, by
   the driver calls that the hook sees. test_stream_cleanup covers [Stream.create]. *)
open Hip

exception Create_hook
exception Release_hook

let with_hook hook f =
  let previous = !hip_call_hook in
  hip_call_hook := Some hook;
  Fun.protect ~finally:(fun () -> hip_call_hook := previous) f

let collect () =
  Gc.full_major ();
  Gc.full_major ()

(* Finalizers of what an earlier case dropped must not add calls to the next one. *)
let start_calls () =
  collect ();
  ref []

let failed = ref false

let verdict ?(detail = "") label passed =
  if passed then Printf.printf "%s: PASS\n%!" label
  else (
    failed := true;
    Printf.printf "%s: FAIL%s\n%!" label detail)

let entry message status = if is_success status then message else message ^ " refused"
let show calls = Printf.sprintf ": saw [%s]" (String.concat "; " calls)

let expect label ~expected calls passed =
  let calls = List.rev !calls in
  verdict label (passed && calls = expected) ~detail:(show calls)

(* The hook raises on the successful [call], after running [on_create]. Every later driver call's
   hook collects garbage and raises too, so a rollback that lets its own failure through, or a
   dependency go, is caught. [expected] is what happened before the exception reached the caller,
   and [later] what a collection adds: a finalizer is no rollback, and must not release again. *)
let rolls_back ?(on_create = ignore) ?(later = []) label ~call ~expected f =
  let calls = start_calls () in
  let created = ref false in
  let raising = ref false in
  let hook ~message ~status =
    if !created then calls := entry message status :: !calls;
    if !raising then (
      collect ();
      raise Release_hook);
    if (not !created) && message = call && is_success status then (
      created := true;
      on_create ();
      raising := true;
      raise Create_hook)
  in
  let take () =
    let taken = List.rev !calls in
    calls := [];
    taken
  in
  with_hook hook (fun () ->
      let saw_original =
        match f () with
        | _ -> false
        | exception Create_hook -> true
        | exception exn ->
            Printf.printf "%s: raised %s\n" label (Printexc.to_string exn);
            false
      in
      let at_once = take () in
      collect ();
      let collected = take () in
      verdict label
        (saw_original && at_once = expected && collected = later)
        ~detail:(show at_once ^ ", then" ^ show collected))

(* The refused driver call is the last one: nothing is released, then or by a finalizer. *)
let refusal_releases_nothing label ~call f =
  let calls = start_calls () in
  let refused = ref false in
  let hook ~message ~status =
    if message = call && not (is_success status) then refused := true
    else if !refused then calls := entry message status :: !calls
  in
  let saw_refusal =
    with_hook hook (fun () ->
        let saw_refusal =
          match f () with
          | _ -> false
          | exception Hip_error { message; status } -> message = call && not (is_success status)
        in
        collect ();
        saw_refusal)
  in
  expect
    (label ^ " refused by the driver releases nothing")
    ~expected:[] calls (saw_refusal && !refused)

let kernel_name = "set_one"
let kernel_source = {|extern "C" __global__ void set_one(float *x) { *x = 1.0f; }|}

let compile device =
  Hiprtc.compile_to_code ~hip_src:kernel_source ~name:"set_one.hip"
    ~options:[ "--offload-arch=" ^ (Device.get_attributes device).gcn_arch_name ]
    ~with_debug:false

let[@inline never] capture_kernel code stream buffer =
  let func = Module.get_function (Module.load_data_ex code []) ~name:kernel_name in
  Graph.begin_capture stream;
  Stream.launch_kernel func ~grid_dim_x:1 ~block_dim_x:1 ~shared_mem_bytes:0 stream
    [ Stream.Tensor buffer ]

let too_large = 1 lsl 50

let test_refusals device stream =
  let corrupt = compile device in
  for i = 0 to 63 do
    Ctypes.(corrupt.Hiprtc.code +@ i <-@ '\000')
  done;
  refusal_releases_nothing "Module.load_data_ex" ~call:"hip_module_load_data_ex" (fun () ->
      Module.load_data_ex corrupt []);
  (* HIP wants interprocess events without timing. *)
  refusal_releases_nothing "Event.create" ~call:"hip_event_create_with_flags" (fun () ->
      Event.create ~enable_timing:true ~interprocess:true ());
  refusal_releases_nothing "Deviceptr.mem_alloc" ~call:"hip_malloc" (fun () ->
      Deviceptr.mem_alloc ~size_in_bytes:too_large);
  refusal_releases_nothing "Graph.end_capture" ~call:"hip_stream_end_capture" (fun () ->
      Graph.end_capture stream)

let test_pool_refusals stream =
  refusal_releases_nothing "Stream.mem_alloc" ~call:"hip_malloc_async" (fun () ->
      Stream.mem_alloc stream ~size_in_bytes:too_large);
  (* HIP instantiates a graph that allocates memory only once. *)
  Graph.begin_capture stream;
  Stream.mem_free stream (Stream.mem_alloc stream ~size_in_bytes:64);
  let graph = Graph.end_capture stream in
  let exec = Graph.instantiate graph in
  refusal_releases_nothing "Graph.instantiate" ~call:"hip_graph_instantiate_with_flags" (fun () ->
      Graph.instantiate graph);
  Graph.exec_destroy exec;
  Graph.destroy graph

let name ctx = Sexplib0.Sexp.to_string (Context.sexp_of_t ctx)

(* The current context, and the thread's whole context stack. *)
let contexts () =
  let current = Context.get_current () in
  let rec pop_all popped =
    match Context.pop_current () with
    | ctx -> pop_all (ctx :: popped)
    | exception Hip_error { message = "hip_ctx_pop_current"; _ } -> popped
  in
  let stack = pop_all [] in
  List.iter Context.push_current stack;
  (name current, List.map name stack)

(* [left] is what the hook leaves of the caller's stack. With one device all entries are equal, so
   only their number can go wrong. *)
let test_contexts device =
  let create ?(on_create = ignore) ?(calls = []) label ~left =
    let current, stack = contexts () in
    rolls_back label ~call:"hip_ctx_create" ~on_create ~expected:(calls @ [ "hip_ctx_destroy" ])
      (fun () -> Context.create [ Context.SCHED_AUTO ] device);
    let after = contexts () in
    verdict (label ^ ": context stack")
      (after = (current, left stack))
      ~detail:(show (snd after))
  in
  let pop () = ignore (Context.pop_current () : Context.t) in
  let push () = Context.push_current (Context.get_current ()) in
  let popped = "hip_ctx_pop_current" in
  create "Context.create" ~left:Fun.id;
  create "Context.create whose hook popped the new context" ~on_create:pop ~calls:[ popped ]
    ~left:Fun.id;
  create "Context.create whose hook popped the new context and pushed it back"
    ~on_create:(fun () -> Context.push_current (Context.pop_current ()))
    ~calls:[ popped; "hip_ctx_push_current" ]
    ~left:Fun.id;
  create "Context.create whose hook also popped the caller's"
    ~on_create:(fun () ->
      pop ();
      pop ())
    ~calls:[ popped; popped ] ~left:List.tl;
  create "Context.create whose hook pushed another context" ~on_create:push
    ~calls:[ "hip_ctx_get_current"; "hip_ctx_push_current" ]
    ~left:(fun stack -> fst (contexts ()) :: stack);
  rolls_back "Context.get_primary" ~call:"hip_device_primary_ctx_retain"
    ~expected:[ "hip_device_primary_ctx_release" ] (fun () -> Context.get_primary device)

let test_module code =
  rolls_back "Module.load_data_ex" ~call:"hip_module_load_data_ex" ~expected:[ "hip_module_unload" ]
    (fun () -> Module.load_data_ex code [])

let test_events stream =
  let event_create = "hip_event_create_with_flags" and event_record = "hip_event_record" in
  let expected = [ "hip_event_destroy" ] in
  rolls_back "Event.create" ~call:event_create ~expected Event.create;
  rolls_back "Delimited_event.record, creation" ~call:event_create ~expected (fun () ->
      Delimited_event.record stream);
  rolls_back "Delimited_event.record, recording" ~call:event_record ~expected (fun () ->
      Delimited_event.record stream);
  let destroyed_by step ~call ~expected =
    let calls = start_calls () in
    let doomed = Stream.create () in
    let hook ~message ~status =
      calls := entry message status :: !calls;
      if message = call then Stream.destroy doomed
    in
    let saw_dead_stream =
      with_hook hook (fun () ->
          match Delimited_event.record doomed with _ -> false | exception Use_after_free _ -> true)
    in
    expect
      (Printf.sprintf "Delimited_event.record on a stream that the %s hook destroyed" step)
      ~expected:(expected @ [ "hip_stream_synchronize"; "hip_stream_destroy"; "hip_event_destroy" ])
      calls saw_dead_stream
  in
  destroyed_by "creation" ~call:event_create ~expected:[ event_create ];
  destroyed_by "recording" ~call:event_record ~expected:[ event_create; event_record ]

let test_graphs stream =
  Graph.begin_capture stream;
  rolls_back "Graph.end_capture" ~call:"hip_stream_end_capture" ~expected:[ "hip_graph_destroy" ]
    (fun () -> Graph.end_capture stream);
  (* HIP refuses to synchronize a capturing stream, or to start a second capture on it. *)
  let graph =
    match
      Stream.synchronize stream;
      Graph.begin_capture stream;
      Graph.end_capture stream
    with
    | graph -> Some graph
    | exception Hip_error _ -> None
  in
  verdict "Graph.end_capture leaves the stream ready for work and another capture" (graph <> None);
  let graph = Option.get graph in
  rolls_back "Graph.instantiate" ~call:"hip_graph_instantiate_with_flags"
    ~expected:[ "hip_graph_exec_destroy" ] (fun () -> Graph.instantiate graph);
  Graph.destroy graph

(* The hook of [Graph.end_capture] synchronizes the stream, which drops the stream's records of the
   captured launch. *)
let test_captured_resources code stream =
  let buffer = Deviceptr.mem_alloc ~size_in_bytes:4 in
  capture_kernel code stream buffer;
  let calls = start_calls () in
  let hook ~message ~status =
    calls := entry message status :: !calls;
    if message = "hip_stream_end_capture" then Stream.synchronize stream
  in
  let graph =
    with_hook hook (fun () ->
        let graph = Graph.end_capture stream in
        collect ();
        graph)
  in
  expect "Graph.end_capture keeps the captured module when the hook drops it"
    ~expected:[ "hip_stream_end_capture"; "hip_stream_synchronize" ]
    calls true;
  Graph.destroy graph;
  (* Unloading the first module during the second capture would invalidate that capture. *)
  collect ();
  capture_kernel code stream buffer;
  rolls_back "Graph.end_capture destroys the graph before the captured module goes"
    ~on_create:(fun () ->
      Stream.synchronize stream;
      collect ())
    ~call:"hip_stream_end_capture"
    ~expected:[ "hip_stream_synchronize"; "hip_graph_destroy" ]
    ~later:[ "hip_module_unload" ]
    (fun () -> Graph.end_capture stream);
  ignore (Sys.opaque_identity buffer)

let size_in_bytes = 64

let test_allocation () =
  rolls_back "Deviceptr.mem_alloc" ~call:"hip_malloc" ~expected:[ "hip_free" ] (fun () ->
      Deviceptr.mem_alloc ~size_in_bytes)

let test_pool_allocations stream =
  rolls_back "Stream.mem_alloc" ~call:"hip_malloc_async" ~expected:[ "hip_free_async" ] (fun () ->
      Stream.mem_alloc stream ~size_in_bytes);
  let doomed = Stream.create () in
  rolls_back "Stream.mem_alloc on a stream that the hook destroyed" ~call:"hip_malloc_async"
    ~on_create:(fun () -> Stream.destroy doomed)
    ~expected:[ "hip_stream_synchronize"; "hip_stream_destroy"; "hip_free" ]
    (fun () -> Stream.mem_alloc doomed ~size_in_bytes);
  (* HIP refuses to synchronize a stream during its capture, but destroys it. *)
  let destroy_capturing stream =
    Graph.begin_capture stream;
    match Stream.destroy stream with () -> () | exception Hip_error _ -> ()
  in
  let doomed = Stream.create () in
  rolls_back "Stream.mem_alloc on a stream that the hook destroyed during a capture"
    ~call:"hip_malloc_async"
    ~on_create:(fun () -> destroy_capturing doomed)
    ~expected:
      [
        "hip_stream_begin_capture";
        "hip_stream_synchronize refused";
        "hip_stream_destroy";
        "hip_free";
      ]
    (fun () -> Stream.mem_alloc doomed ~size_in_bytes);
  (* The hook of a free allocates on the same stream. That free still holds the handle when the
     allocation's hook destroys the stream, so the handle is valid for the rollback. *)
  let doomed = Stream.create () in
  let first = Stream.mem_alloc doomed ~size_in_bytes in
  rolls_back "Stream.mem_alloc on a stream whose destruction another free delays"
    ~call:"hip_malloc_async"
    ~on_create:(fun () -> Stream.destroy doomed)
    ~expected:[ "hip_stream_synchronize"; "hip_free_async"; "hip_stream_destroy" ]
    (fun () ->
      let outer = Option.get !hip_call_hook and nested = ref false in
      let hook ~message ~status =
        if message = "hip_free_async" && not !nested then (
          nested := true;
          ignore (Stream.mem_alloc doomed ~size_in_bytes : Deviceptr.t))
        else outer ~message ~status
      in
      with_hook hook (fun () -> Stream.mem_free doomed first));
  (* A [hipFreeAsync] would go to the default stream of the device that the hook left current. *)
  rolls_back "Stream.mem_alloc on the default stream" ~call:"hip_malloc_async"
    ~expected:[ "hip_free" ] (fun () -> Stream.mem_alloc Stream.no_stream ~size_in_bytes)

(* While a stream is capturing, HIP refuses [hipFree]. The capture ends in the refusal's hook,
   before a finalizer can use up its only retry. *)
let retries label ?(before_capture = ignore) ~call f =
  let calls = start_calls () in
  let capture = Stream.create () in
  let created = ref false in
  let hook ~message ~status =
    if message = "hip_free" then calls := entry message status :: !calls;
    if message = "hip_free" && not (is_success status) then
      (* The refused free has invalidated the capture. *)
      match Graph.end_capture capture with
      | graph -> Graph.destroy graph
      | exception Hip_error _ -> ()
    else if message = call && not !created then (
      created := true;
      before_capture ();
      Graph.begin_capture capture;
      raise Create_hook)
  in
  let saw_original =
    with_hook hook (fun () ->
        let saw_original = match f () with _ -> false | exception Create_hook -> true in
        collect ();
        saw_original)
  in
  (* HIP refuses to synchronize it from now on, but destroys it. *)
  (match Stream.destroy capture with () -> () | exception Hip_error _ -> ());
  expect (label ^ " retries a refused rollback") ~expected:[ "hip_free refused"; "hip_free" ] calls
    saw_original

let test_pool_retries () =
  retries "Stream.mem_alloc on the default stream" ~call:"hip_malloc_async" (fun () ->
      Stream.mem_alloc Stream.no_stream ~size_in_bytes);
  let doomed = Stream.create () in
  retries "Stream.mem_alloc" ~call:"hip_malloc_async"
    ~before_capture:(fun () -> Stream.destroy doomed)
    (fun () -> Stream.mem_alloc doomed ~size_in_bytes)

let () =
  init ();
  let device = Device.get ~ordinal:0 in
  let ctx = Context.get_primary device in
  Context.set_current ctx;
  let code = compile device in
  let stream = Stream.create () in
  let pools = (Device.get_attributes device).memory_pools_supported in
  if not pools then
    print_endline "Skipped some cases: the device does not support memory pools";
  test_refusals device stream;
  if pools then test_pool_refusals stream;
  test_contexts device;
  test_module code;
  test_events stream;
  test_graphs stream;
  test_captured_resources code stream;
  test_allocation ();
  if pools then test_pool_allocations stream;
  retries "Deviceptr.mem_alloc" ~call:"hip_malloc" (fun () ->
      Deviceptr.mem_alloc ~size_in_bytes);
  if pools then test_pool_retries ();
  Stream.destroy stream;
  ignore (Sys.opaque_identity ctx);
  if !failed then exit 1
