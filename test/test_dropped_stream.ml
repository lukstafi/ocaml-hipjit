(* Streams and their allocations are cleaned up by the collector, in either order, and memory is
   freed only once the stream's work is known to be done with it. *)
open Hip

let size_in_bytes = 1 lsl 20

let compile () =
  let arch = (Device.get_attributes (Device.get ~ordinal:0)).gcn_arch_name in
  let code =
    Hiprtc.compile_to_code ~hip_src:Test_support.spin_source ~name:"spin.hip"
      ~options:[ "--offload-arch=" ^ arch ]
      ~with_debug:false
  in
  Module.get_function (Module.load_data_ex code []) ~name:"spin"

(* Any work counts: also a free or an event that was queued after the kernel. *)
let require_pending stream =
  if Stream.is_ready stream then failwith "the work ended before the clean-up"

let launch kernel stream ptr =
  Stream.memset_d32 ptr 0 ~length:1 stream;
  Stream.launch_kernel kernel ~grid_dim_x:1 ~block_dim_x:1 ~shared_mem_bytes:0 stream
    [ Stream.Tensor ptr ];
  (* Here nothing comes after the kernel, so this shows that the kernel itself is still running when
     the case goes on to its free, event or destruction. *)
  require_pending stream

(* Whether work was still pending when the last stream from [note_pending] was finalized, if it
   was. *)
let finalized_pending = ref None

(* The last function registered is called first, so before the one from [Stream.create], which waits
   for the work. The stream must not be destroyed explicitly. *)
let note_pending stream =
  Gc.finalise (fun stream -> finalized_pending := Some (not (Stream.is_ready stream))) stream

let watched =
  [
    "hip_stream_synchronize"; "hip_stream_destroy"; "hip_event_destroy"; "hip_free_async";
    "hip_free"; "hip_pointer_get_attribute"; "hip_get_device"; "hip_set_device";
  ]

let collect () =
  Gc.full_major ();
  Gc.full_major ()

(* Runs [f], collects, and compares the clean-up calls that HIP accepted or refused. *)
let test name ?(on_call = fun _ -> ()) ~accept f =
  (* Before running, so that a crash in the driver names its case. *)
  Printf.printf "%s: %!" name;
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
  print_endline "PASS"

(* Runs [f], which launches a kernel and drops its stream after [note_pending], and collects. Work
   must still be pending when the stream is finalized, not only when [f] returns. *)
let drop_pending f =
  finalized_pending := None;
  f ();
  collect ();
  match !finalized_pending with
  | Some true -> ()
  | Some false -> failwith "the work ended before its stream was finalized"
  | None -> failwith "the stream was not finalized"

let[@inline never] drop_both ?kernel () =
  let stream = Stream.create () in
  let ptr = Stream.mem_alloc stream ~size_in_bytes in
  Option.iter
    (fun kernel ->
      launch kernel stream ptr;
      note_pending stream)
    kernel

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
  note_pending stream;
  Delimited_event.record stream

(* Returns a flag that is set once the allocation was found unreachable. *)
let[@inline never] drop_allocation alloc finish =
  let collected = ref false in
  let ptr = alloc ~size_in_bytes in
  Gc.finalise (fun _ -> collected := true) ptr;
  finish ptr;
  collected

let destroy_refusing stream =
  Graph.begin_capture stream;
  let refused =
    match Stream.destroy stream with
    | () -> false
    | exception Hip_error { message = "hip_stream_synchronize"; _ } -> true
  in
  if not refused then failwith "synchronization succeeded during capture"

(* The allocation stays reachable until [finish] returns. *)
let[@inline never] destroy_capturing finish =
  let stream = Stream.create () in
  let ptr = Stream.mem_alloc stream ~size_in_bytes in
  destroy_refusing stream;
  finish stream ptr;
  ignore (Sys.opaque_identity ptr)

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
      (fun () -> drop_pending (drop_both ~kernel));
    test "both dropped without a launch"
      ~accept:[ [ sync; destroy; free ]; [ free_async; sync; destroy ] ]
      (fun () -> drop_both ());
    test "allocation dropped after destroy"
      ~accept:[ [ sync; destroy; free ] ]
      (fun () -> drop_after kernel (fun stream _ -> Stream.destroy stream));
    test "explicit free, then both dropped"
      ~accept:[ [ free_async; sync; destroy ] ]
      (fun () ->
        drop_pending (fun () ->
            drop_after kernel (fun stream ptr ->
                Stream.mem_free stream ptr;
                note_pending stream)));
    test "explicit free and destroy"
      ~accept:[ [ free_async; sync; destroy ] ]
      (fun () ->
        drop_after kernel (fun stream ptr ->
            Stream.mem_free stream ptr;
            require_pending stream;
            Stream.destroy stream));
    (* A free on the default stream makes the memory's own device current, and then the previous
       one. With one device this shows the calls, not that a free under another device is right. *)
    let switch = "hip_set_device" in
    let on_own_device =
      [ "hip_pointer_get_attribute"; "hip_get_device"; switch; free_async; switch ]
    in
    let test_on_default_stream name ?on_call ?(calls = on_own_device)
        ?(alloc = Stream.mem_alloc Stream.no_stream) finish =
      test name ?on_call ~accept:[ calls ] (fun () ->
          let collected = drop_allocation alloc finish in
          collect ();
          if not !collected then failwith (name ^ ": the allocation was not collected"))
    in
    test_on_default_stream "allocation on the default stream dropped" ignore;
    let free_on_default = Stream.mem_free Stream.no_stream in
    test_on_default_stream "explicit free on the default stream, then dropped" free_on_default;
    test_on_default_stream "explicit free on the default stream of memory from hipMalloc"
      ~alloc:Deviceptr.mem_alloc free_on_default;
    let alloc_nothing ~size_in_bytes:_ = Stream.mem_alloc Stream.no_stream ~size_in_bytes:0 in
    test_on_default_stream "allocation of no bytes on the default stream dropped"
      ~calls:[ free_async ] ~alloc:alloc_nothing ignore;
    test_on_default_stream "explicit free of an allocation of no bytes on the default stream"
      ~calls:[ free_async ] ~alloc:alloc_nothing (fun ptr ->
        free_on_default ptr;
        if not (Deviceptr.is_freed ptr) then failwith "the memory is reported as not freed");
    let other = Stream.create () in
    test_on_default_stream "explicit free on the default stream of another stream's memory"
      ~alloc:(Stream.mem_alloc other) free_on_default;
    Stream.destroy other;
    (* The free is done, and every call reported, when the first exception reaches the caller. *)
    let raised = ref 0 in
    test_on_default_stream "explicit free on the default stream, with a hook that raises"
      ~on_call:(fun _ ->
        incr raised;
        failwith (string_of_int !raised))
      (fun ptr ->
        (match free_on_default ptr with
        | () -> failwith "the hook's exception was lost"
        | exception Failure first -> if first <> "1" then failwith ("raised exception " ^ first));
        if not (Deviceptr.is_freed ptr) then failwith "the memory is reported as not freed");
    let event_destroy = "hip_event_destroy" in
    test "event dropped with both"
      ~accept:[ [ sync; event_destroy; destroy; free ] ]
      (fun () -> drop_pending (fun () -> ignore (record_and_drop kernel)));
    (* Its stream's finalizer would destroy the event, so it waits until the event is released. *)
    test "event kept when both are dropped"
      ~accept:[ [ event_destroy; sync; destroy; free ] ]
      (fun () ->
        let live = Stream.get_total_live_streams () in
        let event = record_and_drop kernel in
        collect ();
        if Delimited_event.query event then failwith "the work ended before the collection";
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
    (* The same for an explicit free, whose own exception then comes before the destruction's. *)
    handed_over := false;
    returned := false;
    test "destroy during an explicit free"
      ~accept:[ [ free_async; sync; destroy ] ]
      ~on_call:(fun message ->
        if message = free_async then (
          (match Stream.destroy (Option.get !kept) with
          | () -> returned := true
          | exception Not_found -> ());
          raise Exit)
        else if message = destroy then (
          handed_over := !returned;
          raise Not_found))
      (fun () ->
        let stream = Stream.create () in
        kept := Some stream;
        let ptr = Stream.mem_alloc stream ~size_in_bytes in
        match Stream.mem_free stream ptr with
        | () -> failwith "the free's exception was lost"
        | exception Exit -> ());
    if not !handed_over then failwith "the stream was destroyed under the explicit free";
    kept := None;
    (* While one free holds the handle, another one also uses it, as before the destruction: a
       stream-ordered free needs no finished synchronization. *)
    let second_free name ~accept ~destroy_first ~accepted =
      let nested = ref ignore in
      test name ~accept
        ~on_call:(fun message ->
          if message = free_async then (
            let free_second = !nested in
            nested := ignore;
            free_second ()))
        (fun () ->
          let stream = Stream.create () in
          let first = Stream.mem_alloc stream ~size_in_bytes in
          let second = Stream.mem_alloc stream ~size_in_bytes in
          nested :=
            (fun () ->
              destroy_first stream;
              match Stream.mem_free stream second with
              | () -> ()
              | exception Hip_error { message = "hip_free_async"; _ } when not accepted -> ());
          Stream.mem_free stream first;
          if Deviceptr.is_freed second <> accepted then failwith (name ^ ": wrong flag"))
    in
    second_free "second free while the first holds the handle"
      ~accept:[ [ free_async; sync; free_async; destroy ] ]
      ~destroy_first:Stream.destroy ~accepted:true;
    (* The capture that makes HIP refuse to synchronize makes it refuse the second free too. *)
    second_free "second free after a refused synchronization"
      ~accept:[ [ free_async; sync ^ " refused"; free_async ^ " refused"; destroy ] ]
      ~destroy_first:destroy_refusing ~accepted:false;
    test "explicit free after destroy"
      ~accept:[ [ sync; destroy; free ] ]
      (fun () ->
        drop_after kernel (fun stream ptr ->
            Stream.destroy stream;
            Stream.mem_free stream ptr;
            if not (Deviceptr.is_freed ptr) then failwith "the explicit free did nothing"));
    (* HIP refuses to synchronize a stream during its capture, but destroys it. That leaves no way
       to tell when the memory is idle. *)
    test "allocation dropped after a refused synchronization"
      ~accept:[ [ sync ^ " refused"; destroy ] ]
      (fun () -> destroy_capturing (fun _ _ -> ()));
    test "explicit free after a refused synchronization"
      ~accept:[ [ sync ^ " refused"; destroy ] ]
      (fun () ->
        destroy_capturing (fun stream ptr ->
            Stream.mem_free stream ptr;
            if Deviceptr.is_freed ptr then failwith "a kept allocation is reported as freed"));
    ignore (Sys.opaque_identity ctx)
