(* Streams and their allocations are cleaned up by the collector, in either order, and memory is
   freed only once the stream's work is known to be done with it. *)
open Hip

let size_in_bytes = 1 lsl 20

(* Long enough that the kernel is normally still running when its stream is dropped. *)
let source =
  {|extern "C" __global__ void spin(unsigned *data) {
  unsigned x = data[0];
  for (int i = 0; i < 20000000; ++i) x = x * 1664525u + 1013904223u;
  data[0] = x;
}|}

let compile () =
  let arch = (Device.get_attributes (Device.get ~ordinal:0)).gcn_arch_name in
  let code =
    Hiprtc.compile_to_code ~hip_src:source ~name:"spin.hip"
      ~options:[ "--offload-arch=" ^ arch ]
      ~with_debug:false
  in
  Module.get_function (Module.load_data_ex code []) ~name:"spin"

let launch kernel stream ptr =
  Stream.launch_kernel kernel ~grid_dim_x:1 ~block_dim_x:1 ~shared_mem_bytes:0 stream
    [ Stream.Tensor ptr ]

let watched =
  [
    "hip_stream_synchronize"; "hip_stream_destroy"; "hip_event_destroy"; "hip_free_async";
    "hip_free";
  ]

let collect () =
  Gc.full_major ();
  Gc.full_major ()

(* Runs [f], collects, and compares the clean-up calls that HIP accepted or refused. *)
let test name ?(on_call = fun _ -> ()) ~accept f =
  let calls = ref [] in
  let live = Stream.get_total_live_streams () in
  let hook ~message ~status =
    if List.mem message watched then (
      let ok = is_success status in
      calls := (if ok then message else message ^ " refused") :: !calls;
      on_call message)
  in
  let previous = !hip_call_hook in
  hip_call_hook := Some hook;
  Fun.protect
    ~finally:(fun () -> hip_call_hook := previous)
    (fun () ->
      f ();
      collect ());
  let calls = List.rev !calls in
  if not (List.mem calls accept) then
    failwith (Printf.sprintf "%s: unexpected clean-up [%s]" name (String.concat "; " calls));
  if Stream.get_total_live_streams () <> live then failwith (name ^ ": wrong live count");
  Printf.printf "%s: PASS\n%!" name

let[@inline never] drop_both ?kernel () =
  let stream = Stream.create () in
  let ptr = Stream.mem_alloc stream ~size_in_bytes in
  Option.iter (fun kernel -> launch kernel stream ptr) kernel

let[@inline never] drop_after kernel finish =
  let stream = Stream.create () in
  let ptr = Stream.mem_alloc stream ~size_in_bytes in
  launch kernel stream ptr;
  finish stream ptr;
  (* A collection inside [finish] must not find it dropped already. *)
  ignore (Sys.opaque_identity ptr)

let[@inline never] record_and_drop kernel =
  let stream = Stream.create () in
  launch kernel stream (Stream.mem_alloc stream ~size_in_bytes);
  Delimited_event.record stream

(* The allocation stays reachable until the stream is destroyed. *)
let[@inline never] destroy_capturing kept =
  let stream = Stream.create () in
  kept := Some stream;
  let ptr = Stream.mem_alloc stream ~size_in_bytes in
  Graph.begin_capture stream;
  let refused =
    match Stream.destroy stream with
    | () -> false
    | exception Hip_error { message = "hip_stream_synchronize"; _ } -> true
  in
  ignore (Sys.opaque_identity ptr);
  if not refused then failwith "synchronization succeeded during capture"

let end_capture stream =
  match Graph.end_capture stream with
  | graph -> Graph.destroy graph
  | exception Hip_error { status; _ }
    when error_name status = "hipErrorStreamCaptureInvalidated" -> ()

let () =
  init ();
  let device = Device.get ~ordinal:0 in
  let ctx = Context.get_primary device in
  Context.set_current ctx;
  if not (Device.get_attributes device).memory_pools_supported then
    print_endline "Skipped: the device does not support memory pools"
  else
    let kernel = compile () in
    let sync = "hip_stream_synchronize" and destroy = "hip_stream_destroy" in
    let free_async = "hip_free_async" and free = "hip_free" in
    test "both dropped after a launch"
      ~accept:[ [ sync; destroy; free ] ]
      (fun () -> drop_both ~kernel ());
    test "both dropped without a launch"
      ~accept:[ [ sync; destroy; free ]; [ free_async; sync; destroy ] ]
      (fun () -> drop_both ());
    test "allocation dropped after destroy"
      ~accept:[ [ sync; destroy; free ] ]
      (fun () -> drop_after kernel (fun stream _ -> Stream.destroy stream));
    test "explicit free, then both dropped"
      ~accept:[ [ free_async; sync; destroy ] ]
      (fun () -> drop_after kernel Stream.mem_free);
    test "explicit free and destroy"
      ~accept:[ [ free_async; sync; destroy ] ]
      (fun () ->
        drop_after kernel (fun stream ptr ->
            Stream.mem_free stream ptr;
            Stream.destroy stream));
    let event_destroy = "hip_event_destroy" in
    test "event dropped with both"
      ~accept:[ [ sync; event_destroy; destroy; free ] ]
      (fun () -> ignore (record_and_drop kernel));
    (* Its stream's finalizer would destroy the event, so it waits until the event is released. *)
    test "event kept when both are dropped"
      ~accept:[ [ event_destroy; sync; destroy; free ] ]
      (fun () ->
        let live = Stream.get_total_live_streams () in
        let event = record_and_drop kernel in
        collect ();
        ignore (Delimited_event.query event);
        Delimited_event.synchronize event;
        collect ();
        if Stream.get_total_live_streams () <> live then
          failwith "a released event keeps its stream";
        ignore (Sys.opaque_identity event));
    (* Holds the stream while its allocation is dropped. *)
    let kept = ref None in
    let[@inline never] drop_alloc () =
      let stream = Stream.create () in
      kept := Some stream;
      ignore (Stream.mem_alloc stream ~size_in_bytes);
      stream
    in
    test "allocation dropped, stream kept"
      ~accept:[ [ free_async; sync; destroy ] ]
      (fun () ->
        let stream = drop_alloc () in
        collect ();
        Stream.destroy stream);
    (* Destruction that starts while a finalizer is freeing leaves the handle to that finalizer. *)
    let returned = ref false and handed_over = ref false in
    test "destroy during a finalizer's free"
      ~accept:[ [ free_async; sync; destroy ] ]
      ~on_call:(fun message ->
        if message = free_async then (
          Stream.destroy (Option.get !kept);
          returned := true)
        else if message = destroy then handed_over := !returned)
      (fun () -> ignore (drop_alloc ()));
    if not !handed_over then failwith "the stream was destroyed under the finalizer";
    (* HIP refuses to synchronize a stream during its capture. Ending the capture in the hook lets
       the driver destroy the stream, which leaves no way to tell when the memory is idle. *)
    test "allocation dropped after a refused synchronization"
      ~accept:[ [ sync ^ " refused"; destroy ] ]
      ~on_call:(fun message -> if message = sync then end_capture (Option.get !kept))
      (fun () -> destroy_capturing kept);
    kept := None;
    ignore (Sys.opaque_identity ctx)
