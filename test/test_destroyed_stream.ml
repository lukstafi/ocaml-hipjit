(* Every operation on a destroyed stream raises before HIP is called, except [Stream.mem_free],
   which test_dropped_stream covers. *)
open Hip

let size_in_bytes = 64

let source =
  {|extern "C" __global__ void touch(unsigned *data) { data[0] += 1; }|}

let compile device =
  let code =
    Hiprtc.compile_to_code ~hip_src:source ~name:"touch.hip"
      ~options:[ "--offload-arch=" ^ (Device.get_attributes device).gcn_arch_name ]
      ~with_debug:false
  in
  Module.get_function (Module.load_data_ex code []) ~name:"touch"

let with_hook hook f =
  let previous = !hip_call_hook in
  hip_call_hook := Some hook;
  Fun.protect ~finally:(fun () -> hip_call_hook := previous) f

let instantiate_empty () =
  let stream = Stream.create () in
  Graph.begin_capture stream;
  let graph = Graph.end_capture stream in
  Stream.destroy stream;
  Graph.instantiate graph

(* Each operation, under the name its exception must carry. *)
let operations device =
  let kernel = compile device in
  let exec = instantiate_empty () in
  let dst = Deviceptr.mem_alloc ~size_in_bytes and src = Deviceptr.mem_alloc ~size_in_bytes in
  let host = Bigarray.(Genarray.create int32 c_layout [| size_in_bytes / 4 |]) in
  let event = Event.create () in
  let pending = Delimited_event.record Stream.no_stream in
  [
    ("Stream.get_device", fun stream -> ignore (Stream.get_device stream));
    ("Stream.get_device_id", fun stream -> ignore (Stream.get_device_id stream));
    ("Stream.is_ready", fun stream -> ignore (Stream.is_ready stream));
    ("Stream.mem_alloc", fun stream -> ignore (Stream.mem_alloc stream ~size_in_bytes));
    ("Stream.memcpy_H_to_D", fun stream -> Stream.memcpy_H_to_D ~dst ~src:host stream);
    ("Stream.memcpy_D_to_H", fun stream -> Stream.memcpy_D_to_H ~dst:host ~src stream);
    ("Stream.memcpy_D_to_D", fun stream -> Stream.memcpy_D_to_D ~size_in_bytes ~dst ~src stream);
    ( "Stream.memcpy_peer",
      fun stream ->
        Stream.memcpy_peer ~size_in_bytes ~dst ~dst_device:device ~src ~src_device:device stream );
    ("Stream.memset_d8", fun stream -> Stream.memset_d8 dst Unsigned.UChar.zero ~length:1 stream);
    ( "Stream.memset_d16",
      fun stream -> Stream.memset_d16 dst Unsigned.UShort.zero ~length:1 stream );
    ("Stream.memset_d32", fun stream -> Stream.memset_d32 dst 0 ~length:1 stream);
    ( "Stream.launch_kernel",
      fun stream ->
        Stream.launch_kernel kernel ~grid_dim_x:1 ~block_dim_x:1 ~shared_mem_bytes:0 stream
          [ Stream.Tensor dst ] );
    ("Event.record", Event.record event);
    ("Event.wait", fun stream -> Event.wait stream event);
    ("Delimited_event.record", fun stream -> ignore (Delimited_event.record stream));
    ("Delimited_event.wait", fun stream -> Delimited_event.wait stream pending);
    ("Graph.launch", Graph.launch exec);
    ("Graph.begin_capture", fun stream -> Graph.begin_capture stream);
    ("Graph.end_capture", fun stream -> ignore (Graph.end_capture stream));
    ("Stream.synchronize", Stream.synchronize);
  ]

let run stream (name, operation) =
  let calls = ref [] in
  let outcome =
    with_hook
      (fun ~message ~status:_ -> calls := message :: !calls)
      (fun () ->
        match operation stream with
        | () -> "returned"
        | exception Use_after_free { func; arg = "stream" } when func = name -> "raised"
        | exception exn -> Printexc.to_string exn)
  in
  let passed = outcome = "raised" && !calls = [] in
  if passed then Printf.printf "%s: PASS\n%!" name
  else Printf.printf "%s: FAIL (%s after [%s])\n%!" name outcome (String.concat "; " !calls);
  passed

(* [hipGetStreamDeviceId] returns no status, so its report, which [run] relies on, has a check of
   its own. The hook also shows that it can call [error_name] without running itself again. *)
let get_device_id_is_reported () =
  let stream = Stream.create () in
  let reported = ref "nothing" in
  with_hook
    (fun ~message ~status ->
      let status = error_name status in
      if message = "hip_get_stream_device_id" then reported := status)
    (fun () -> ignore (Stream.get_device_id stream));
  let passed = !reported = "hipSuccess" in
  Printf.printf "Hook hears of Stream.get_device_id: %s\n%!" (if passed then "PASS" else "FAIL");
  passed

let[@inline never] drop_allocation stream = ignore (Stream.mem_alloc stream ~size_in_bytes)

(* Runs [f] on a stream that is destroyed but whose handle is still valid, because a finalizer is
   freeing on it: a call that wrongly reaches HIP is then reported instead of crashing. *)
let with_valid_handle f =
  let stream = Stream.create () in
  let result = ref None in
  let hook ~message ~status:_ =
    if message = "hip_free_async" && !result = None then (
      result := Some false;
      Stream.destroy stream;
      result := Some (f stream))
  in
  with_hook hook (fun () ->
      drop_allocation stream;
      Gc.full_major ();
      Gc.full_major ());
  match !result with Some passed -> passed | None -> failwith "no finalizer freed on the stream"

(* The NULL stream cannot be destroyed, so trying to must not make it unusable. *)
let destroy_null_stream () =
  let live = Stream.get_total_live_streams () in
  let passed =
    match
      Stream.destroy Stream.no_stream;
      Stream.synchronize Stream.no_stream
    with
    | () -> Stream.get_total_live_streams () = live
    | exception _ -> false
  in
  Printf.printf "NULL stream after destroy: %s\n%!" (if passed then "PASS" else "FAIL");
  passed

let () =
  init ();
  let device = Device.get ~ordinal:0 in
  let ctx = Context.get_primary device in
  Context.set_current ctx;
  let null_stream_usable = destroy_null_stream () in
  let reported = get_device_id_is_reported () in
  if not (Device.get_attributes device).memory_pools_supported then
    print_endline "Skipped the rest: the device does not support memory pools"
  else (
    let operations = operations device in
    let all stream = List.for_all Fun.id (List.map (run stream) operations) in
    print_endline "While a finalizer holds the handle:";
    if not (with_valid_handle all) then exit 1;
    print_endline "After the handle is gone:";
    let stream = Stream.create () in
    let released = Delimited_event.record stream in
    Stream.destroy stream;
    if not (all stream) then exit 1;
    (* Nothing to wait for, so nothing reaches HIP. *)
    Delimited_event.wait stream released;
    print_endline "Delimited_event.wait on a released event: PASS";
    ignore (Sys.opaque_identity ctx));
  if not (null_stream_usable && reported) then exit 1
