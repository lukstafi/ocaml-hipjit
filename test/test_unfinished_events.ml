(* The delimited events that a stream counts as unfinished are those whose work is still pending. *)
open Hip

(* Runs for about a second, so that it is still running when the events are counted, which the test
   checks. The shift keeps the compiler from shortening the loop. *)
let source =
  {|extern "C" __global__ void spin(unsigned *data) {
  unsigned x = data[0];
  for (int i = 0; i < 200000000; ++i) x = (x ^ (x >> 13)) * 1664525u + 1013904223u;
  data[0] = x;
}|}

let compile device =
  let code =
    Hiprtc.compile_to_code ~hip_src:source ~name:"spin.hip"
      ~options:[ "--offload-arch=" ^ (Device.get_attributes device).gcn_arch_name ]
      ~with_debug:false
  in
  Module.get_function (Module.load_data_ex code []) ~name:"spin"

let report name stream =
  let total, unreleased, unfinished = Stream.total_unreleased_unfinished_delimited_events stream in
  Printf.printf "%s: total %d, unreleased %d, unfinished %d\n%!" name total unreleased unfinished

(* Runs [f] and prints how many queries reached the hook, and how many of them as successes. *)
let report_queries f =
  let queries = ref [] in
  let previous = !hip_call_hook in
  hip_call_hook :=
    Some
      (fun ~message ~status ->
        if message = "hip_event_query" || message = "hip_stream_query" then
          queries := is_success status :: !queries);
  Fun.protect ~finally:(fun () -> hip_call_hook := previous) f;
  Printf.printf "queries reported: %d, as successes: %d\n%!" (List.length !queries)
    (List.length (List.filter Fun.id !queries))

let () =
  init ();
  let device = Device.get ~ordinal:0 in
  let ctx = Context.get_primary device in
  Context.set_current ctx;
  let kernel = compile device in
  let data = Deviceptr.mem_alloc ~size_in_bytes:4 in
  Deviceptr.memset_d32 data 0 ~length:1;
  let stream = Stream.create () in
  report "no events" stream;
  let released = Delimited_event.record stream in
  Delimited_event.synchronize released;
  ignore (Delimited_event.record stream);
  (* Finishes the second event without releasing it. *)
  Context.synchronize ();
  Stream.launch_kernel kernel ~grid_dim_x:1 ~block_dim_x:1 ~shared_mem_bytes:0 stream
    [ Stream.Tensor data ];
  (* One more than the finished events, so that the two cannot be mistaken for each other. *)
  let first = Delimited_event.record stream in
  ignore (Delimited_event.record stream);
  (* The count queries the three unreleased events, and the check makes two more queries. *)
  report_queries (fun () ->
      report "one released, one finished, two pending" stream;
      (* Still pending now, so also during the count. *)
      if Delimited_event.query first || Stream.is_ready stream then
        failwith "the kernel ended before the events were counted");
  Context.synchronize ();
  report "one released, three finished" stream;
  Stream.synchronize stream;
  report "after Stream.synchronize" stream;
  Stream.destroy stream;
  Deviceptr.mem_free data;
  ignore (Sys.opaque_identity ctx)
