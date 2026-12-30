(* Every operation on a destroyed stream raises before HIP is called, except [Stream.mem_free],
   which test_dropped_stream covers. A stream that is destroyed during an operation outlives it. *)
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

(* These two need a scenario around them: test_capture_releases has the same case for them. *)
let captures = [ "Graph.begin_capture"; "Graph.end_capture" ]

let queue_no_work =
  [
    "Stream.get_device"; "Stream.get_device_id"; "Stream.is_ready"; "Stream.mem_alloc";
    "Stream.synchronize";
  ]

(* The first call of a HIP function also looks it up, which allocates. Without this the later calls
   would have fewer allocations, and the search for the last one would end too early. *)
let warm_up operation =
  let stream = Stream.create () in
  operation stream;
  Stream.destroy stream

(* Each use of a delimited event on its own stream, whose destruction releases the event. *)
let own_event =
  [
    ("Delimited_event.wait", fun stream event -> Delimited_event.wait stream event);
    ("Delimited_event.query", fun _ event -> ignore (Delimited_event.query event));
    ("Delimited_event.synchronize", fun _ event -> Delimited_event.synchronize event);
    ( "Stream.total_unreleased_unfinished_delimited_events",
      fun stream _ -> ignore (Stream.total_unreleased_unfinished_delimited_events stream) );
  ]

type outcome = Returned | Refused | Raised

(* What can happen in the middle of an operation: at each of its allocations in turn, or in a real
   finalizer, which cannot be made to run at each of them. *)
type overlap = Each_allocation | Finalizer

(* The stream is destroyed during the operation, at a later point each time, by code that then
   raises if [raising]. The operation raises before its HIP call, or HIP accepts it and destroys the
   stream only then. In between comes a synchronization for the work that the operation queued: the
   destruction's own can have been too early. [prepare] makes the operation, before the overlap.
   With [own], it uses an event of the stream, which HIP must not destroy before either. *)
let destroyed_during ?(raising = false) ?(overlap = Each_allocation) ?(own = false) name prepare =
  let problem = ref None and met = ref false in
  let fail reason = if !problem = None then problem := Some reason in
  let queues =
    if own then name = "Delimited_event.wait" else not (List.mem name queue_no_work)
  in
  let run, first, step =
    match overlap with
    | Each_allocation -> (Test_support.at_allocation, 1, 1)
    | Finalizer -> ((fun offset nested f -> Test_support.with_nested_at offset ~nested f), 0, 23)
  in
  let rec from point =
    let stream = Stream.create () in
    let operation = prepare stream in
    let synchronized = ref 0 and destroyed = ref 0 and events = ref 0 in
    let outlived = ref false and event_outlived = ref false in
    let ran = ref false and accepted = ref false in
    let hook ~message ~status =
      match message with
      | "hip_stream_synchronize" -> incr synchronized
      | "hip_stream_destroy" ->
          if is_success status then incr destroyed else fail "HIP refused to destroy the stream"
      | "hip_event_destroy" ->
          if is_success status then incr events else fail "HIP refused to destroy the event"
      (* [Delimited_event.record] then raises all the same. *)
      | "hip_event_record" -> accepted := is_success status
      | _ -> ()
    in
    let nested () =
      ran := true;
      Stream.destroy stream;
      outlived := !destroyed = 0;
      event_outlived := !events = 0;
      if raising then raise Exit
    in
    let outcome = ref Returned in
    let more =
      with_hook hook (fun () ->
          run point nested (fun () ->
              match operation () with
              | () -> ()
              | exception Use_after_free { arg = "stream"; _ } -> outcome := Refused
              | exception Exit when raising -> outcome := Raised
              | exception exn -> fail (Printexc.to_string exn)))
    in
    if !ran && !destroyed <> 1 then fail "the stream was not destroyed once";
    if !ran && own && !events <> 1 then fail "the event was not destroyed once";
    let accepted = !accepted || !outcome = Returned in
    if !outlived && accepted && queues && !synchronized <> 2 then
      fail "the work was not synchronized before the stream was destroyed";
    if (if own then !event_outlived else !outlived) && (accepted || !outcome = Raised) then
      met := true;
    Stream.destroy stream;
    if more && !problem = None then from (point + step)
  in
  warm_up (fun stream -> prepare stream ());
  from first;
  if (overlap = Finalizer || Test_support.has_memprof) && not !met then
    fail "it was never overlapped between its check and the end of its HIP call";
  Printf.printf "%s: %s\n%!" name
    (match !problem with None -> "PASS" | Some reason -> "FAIL, " ^ reason);
  !problem = None

(* The stream is destroyed inside a launch, and at one of the later allocations of the launch a
   finalizer raises. All synchronizations succeed, so the stream's memory can still be freed. *)
let memory_is_freed exec =
  let launch stream = Graph.launch exec stream in
  let try_with action =
    let stream = Stream.create () in
    let memory = Stream.mem_alloc stream ~size_in_bytes in
    let refused = ref false in
    let count =
      Test_support.counting_allocations (action stream) (fun () ->
          try launch stream with
          | Exit -> ()
          | Use_after_free _ -> refused := true)
    in
    (stream, memory, count, !refused)
  in
  warm_up launch;
  (* Where a destruction comes after the launch's check of the stream. *)
  let rec first_inside n =
    let destroyed = ref false and inside = ref false in
    let hook ~message ~status:_ = if message = "hip_stream_destroy" then destroyed := true in
    let _, _, count, refused =
      with_hook hook (fun () ->
          try_with (fun stream count ->
              if count = n then (
                Stream.destroy stream;
                inside := not !destroyed)))
    in
    if !inside && not refused then Some n else if count < n then None else first_inside (n + 1)
  in
  let rec from n later =
    let stream, memory, count, _ =
      try_with (fun stream count ->
          if count = n then Stream.destroy stream else if count = later then raise Exit)
    in
    Stream.mem_free stream memory;
    Deviceptr.is_freed memory && (count < later || from n (later + 1))
  in
  let passed =
    match first_inside 1 with
    | None -> not Test_support.has_memprof
    | Some n -> from n (n + 1)
  in
  Printf.printf "Stream.mem_free after a launch that was interrupted twice: %s\n%!"
    (if passed then "PASS" else "FAIL");
  passed

(* A launch that HIP accepted retains its arguments also when a finalizer raises after that, at any
   allocation. [value] is one of the arguments. *)
let launch_retains kernel =
  let base = Deviceptr.mem_alloc ~size_in_bytes and stream = Stream.create () in
  let host = Bigarray.(Array1.create int32 c_layout 1) in
  let met = ref false and lost = ref false in
  let launch value stream =
    Stream.launch_kernel kernel ~grid_dim_x:1 ~block_dim_x:1 ~shared_mem_bytes:0 stream
      [ Stream.Tensor_at value ]
  in
  let rec from n =
    Deviceptr.memset_d32 base 0 ~length:1;
    let collected = ref false and raised = ref false in
    let[@inline never] launch () =
      let value = { Deviceptr.base; offset_bytes = 0 } in
      Gc.finalise_last (fun () -> collected := true) value;
      launch value stream
    in
    let more =
      Test_support.at_allocation n
        (fun () -> raise Exit)
        (fun () -> try launch () with Exit -> raised := true)
    in
    Gc.full_major ();
    let early = !collected in
    Stream.synchronize stream;
    Deviceptr.memcpy_D_to_H ~dst:(Bigarray.genarray_of_array1 host) ~src:base ();
    if host.{0} = 1l then (
      if early then lost := true;
      if !raised then met := true);
    if more then from (n + 1)
  in
  warm_up (launch (Deviceptr.region_of base));
  from 1;
  Stream.destroy stream;
  let passed = (!met || not Test_support.has_memprof) && not !lost in
  Printf.printf "Stream.launch_kernel retains its arguments when a finalizer raises: %s\n%!"
    (if passed then "PASS"
     else if !lost then "FAIL, they were collected before the synchronization"
     else "FAIL, no finalizer raised after HIP accepted the launch");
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
  let retained = launch_retains (compile device) in
  if not (Device.get_attributes device).memory_pools_supported then
    print_endline "Skipped the rest: the device does not support memory pools"
  else (
    let operations = operations device in
    let all stream = List.for_all Fun.id (List.map (run stream) operations) in
    print_endline "While a finalizer holds the handle:";
    if not (with_valid_handle all) then exit 1;
    let overlapped ?raising ?overlap chosen =
      List.filter (fun (name, _) -> chosen name) operations
      |> List.map (fun (name, operation) ->
             destroyed_during ?raising ?overlap name (fun stream () -> operation stream))
      |> List.for_all Fun.id
    in
    (* One operation that queues work, and one that does not: the others treat these cases alike. *)
    let two name = List.mem name [ "Stream.get_device"; "Stream.memset_d8" ] in
    print_endline "Destroyed by a finalizer during the operation:";
    if not (overlapped ~overlap:Finalizer two) then exit 1;
    print_endline "Destroyed at each allocation of the operation:";
    if not (overlapped (fun name -> not (List.mem name captures))) then exit 1;
    print_endline "Destroyed at each allocation, with an exception:";
    if not (overlapped ~raising:true two) then exit 1;
    print_endline "Destroyed with the event that the operation uses:";
    let with_own_event (name, operation) =
      destroyed_during ~own:true name (fun stream ->
          let event = Delimited_event.record stream in
          fun () -> operation stream event)
    in
    if not (List.for_all Fun.id (List.map with_own_event own_event)) then exit 1;
    if not (memory_is_freed (instantiate_empty ())) then exit 1;
    print_endline "After the handle is gone:";
    let stream = Stream.create () in
    let released = Delimited_event.record stream in
    Stream.destroy stream;
    if not (all stream) then exit 1;
    (* Nothing to wait for, so nothing reaches HIP. *)
    Delimited_event.wait stream released;
    print_endline "Delimited_event.wait on a released event: PASS";
    ignore (Sys.opaque_identity ctx));
  if not (null_stream_usable && reported && retained) then exit 1
