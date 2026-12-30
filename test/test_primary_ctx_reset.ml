(* On the AMD platform neither [Device.primary_ctx_reset] nor the last [Device.primary_ctx_release]
   destroys anything, so the clean-ups of older values have no guard against them, unlike in cudajit
   (hip.mli states both). A HIP that starts to reset the context fails here. *)
open Hip

(* The HIP calls since this was last cleared, latest first. The hook that records them stays
   installed throughout: a finalizer can run at any allocation. *)
let calls = ref []

let record_calls () =
  hip_call_hook :=
    Some
      (fun ~message ~status ->
        calls := (if is_success status then message else message ^ " refused") :: !calls)

let collect () =
  Gc.full_major ();
  Gc.full_major ()

let failed = ref false

let verdict ?(detail = "") label passed =
  let result =
    match passed () with
    | true -> "PASS"
    | false -> "FAIL" ^ detail
    | exception exn -> "FAIL, raised " ^ Printexc.to_string exn
  in
  if result <> "PASS" then failed := true;
  Printf.printf "%s: %s\n%!" label result

(* Whether the recorded calls are [expected], in any order. *)
let verdict_calls label ~expected =
  let seen = List.rev !calls in
  verdict label
    ~detail:(": saw [" ^ String.concat "; " seen ^ "]")
    (fun () -> List.sort compare seen = List.sort compare expected)

let kernel_source = {|extern "C" __global__ void add_one(int *x) { *x += 1; }|}

let compile device =
  Hiprtc.compile_to_code ~hip_src:kernel_source ~name:"add_one.hip"
    ~options:[ "--offload-arch=" ^ (Device.get_attributes device).gcn_arch_name ]
    ~with_debug:false

let size_in_bytes = 1 lsl 20
let fill byte ptr = Deviceptr.memset_d8 ptr (Unsigned.UChar.of_int byte) ~length:size_in_bytes

let holds byte ptr =
  let host = Bigarray.(Genarray.create int8_unsigned c_layout [| size_in_bytes |]) in
  Deviceptr.memcpy_D_to_H ~dst:host ~src:ptr ();
  let rec same i = i = size_in_bytes || (Bigarray.Genarray.get host [| i |] = byte && same (i + 1)) in
  same 0

let read_int ptr =
  let host = Bigarray.(Genarray.create int32 c_layout [| 1 |]) in
  Deviceptr.memcpy_D_to_H ~dst:host ~src:ptr ();
  Int32.to_int (Bigarray.Genarray.get host [| 0 |])

type old_values = {
  memory : Deviceptr.t;
  pool_memory : Deviceptr.t option;
  event : Event.t;
  delimited_event : Delimited_event.t;
  kernel : Module.func;
  graph : Graph.t;
  exec : Graph.exec;
}

let launch kernel stream counter =
  Stream.launch_kernel kernel ~grid_dim_x:1 ~block_dim_x:1 ~shared_mem_bytes:0 stream
    [ Stream.Tensor counter ]

let pool_alloc ~pools stream =
  if pools then Some (Stream.mem_alloc stream ~size_in_bytes) else None

let make_old_values ~pools code stream counter =
  let memory = Deviceptr.mem_alloc ~size_in_bytes in
  let pool_memory = pool_alloc ~pools stream in
  fill 1 memory;
  Option.iter (fill 1) pool_memory;
  let kernel = Module.get_function (Module.load_data_ex code []) ~name:"add_one" in
  Graph.begin_capture stream;
  launch kernel stream counter;
  let graph = Graph.end_capture stream in
  let exec = Graph.instantiate graph in
  let event = Event.create () in
  Event.record event stream;
  Stream.synchronize stream;
  let delimited_event = Delimited_event.record stream in
  { memory; pool_memory; event; delimited_event; kernel; graph; exec }

let check_new_memory label (old : old_values) new_memory new_pool_memory =
  let olds = old.memory :: Option.to_list old.pool_memory in
  let news = new_memory :: Option.to_list new_pool_memory in
  verdict (label ^ " leaves no old address to new memory") (fun () ->
      not (List.exists (fun ptr -> List.exists (Deviceptr.equal ptr) olds) news));
  List.iter (fill 2) news;
  verdict (label ^ " keeps hipMalloc memory") (fun () -> holds 1 old.memory);
  Option.iter
    (fun ptr -> verdict (label ^ " keeps hipMallocAsync memory") (fun () -> holds 1 ptr))
    old.pool_memory

let check_use label (old : old_values) stream counter =
  verdict (label ^ " keeps events") (fun () ->
      Event.synchronize old.event;
      Event.record old.event stream;
      Event.synchronize old.event;
      Event.query old.event);
  verdict (label ^ " keeps streams, modules and graphs") (fun () ->
      Deviceptr.memset_d32 counter 0 ~length:1;
      launch old.kernel stream counter;
      Graph.launch old.exec stream;
      let new_exec = Graph.instantiate old.graph in
      Graph.launch new_exec stream;
      Stream.synchronize stream;
      Graph.exec_destroy new_exec;
      read_int counter = 3)

let context_address ctx = Sexplib0.Sexp.to_string (Context.sexp_of_t ctx)

(* Not inlined: once it returns, only finalizers hold the old values. It clears the recorded calls
   while it still holds them, so no clean-up is missed. *)
let[@inline never] use_old_values ~pools code device stream counter label end_context =
  let old = make_old_values ~pools code stream counter in
  let before = Context.get_primary device in
  end_context device;
  let after = Context.get_primary device in
  verdict (label ^ " keeps the context's address") (fun () ->
      context_address before = context_address after);
  let new_memory = Deviceptr.mem_alloc ~size_in_bytes in
  let new_pool_memory = pool_alloc ~pools stream in
  check_new_memory label old new_memory new_pool_memory;
  calls := [];
  Delimited_event.synchronize old.delimited_event;
  verdict_calls
    ("the explicit clean-up of a delimited event after " ^ label ^ " succeeds")
    ~expected:[ "hip_event_synchronize"; "hip_event_destroy" ];
  check_use label old stream counter;
  calls := [];
  ignore (Sys.opaque_identity (old, before, after));
  (new_memory, new_pool_memory)

let test ~pools code device label end_context =
  let stream = Stream.create () in
  let counter = Deviceptr.mem_alloc ~size_in_bytes:4 in
  let new_memory, new_pool_memory =
    use_old_values ~pools code device stream counter label end_context
  in
  collect ();
  (* One call for each old value left to its finalizer, and for each of the two context references. *)
  let expected =
    [ "hip_device_primary_ctx_release"; "hip_device_primary_ctx_release"; "hip_event_destroy";
      "hip_free"; "hip_graph_destroy"; "hip_graph_exec_destroy"; "hip_module_unload" ]
    @ if pools then [ "hip_free_async" ] else []
  in
  verdict_calls ("finalizers after " ^ label ^ " all reach HIP and succeed") ~expected;
  verdict ("clean-ups after " ^ label ^ " leave new memory alone") (fun () ->
      holds 2 new_memory && Option.fold ~none:true ~some:(holds 2) new_pool_memory);
  Deviceptr.mem_free new_memory;
  Option.iter (Stream.mem_free stream) new_pool_memory;
  Deviceptr.mem_free counter;
  calls := [];
  Stream.destroy stream;
  verdict_calls
    ("the explicit clean-up of a stream after " ^ label ^ " succeeds")
    ~expected:[ "hip_stream_synchronize"; "hip_stream_destroy" ]

let () =
  init ();
  record_calls ();
  let device = Device.get ~ordinal:0 in
  let ctx = Context.get_primary device in
  Context.set_current ctx;
  let code = compile device in
  let pools = (Device.get_attributes device).memory_pools_supported in
  if not pools then
    print_endline "Skipped hipMallocAsync memory: the device does not support memory pools";
  let test = test ~pools code device in
  (* First, because the finalizers of the other case release contexts too. More releases than this
     program made references, so the last one is among them. *)
  test "the last release" (fun device ->
      for _ = 1 to 16 do
        Device.primary_ctx_release device
      done);
  test "a reset" Device.primary_ctx_reset;
  ignore (Sys.opaque_identity ctx);
  if !failed then exit 1
