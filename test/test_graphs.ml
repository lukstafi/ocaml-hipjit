(* Stream capture into a HIP graph, instantiation, and repeated replay. The capture targets a
   non-default stream: the legacy NULL stream cannot be captured. *)

let kernel =
  {|
extern "C" __global__ void add_scalar(float *buf, float v, size_t n) {
  size_t tid = blockIdx.x * blockDim.x + threadIdx.x;
  if (tid < n) {
    buf[tid] = buf[tid] + v;
  }
}
|}

let () =
  let num_blocks = 4 in
  let num_threads = 32 in
  Hip.init ();
  let device = Hip.Device.get ~ordinal:0 in
  let ctx = Hip.Context.get_primary device in
  Hip.Context.set_current ctx;
  let code = Hiprtc.compile_to_code ~hip_src:kernel ~name:"add_scalar.hip" ~options:[] ~with_debug:false in
  let module_ = Hip.Module.load_data_ex code [] in
  let kernel = Hip.Module.get_function module_ ~name:"add_scalar" in
  let size = num_threads * num_blocks in
  let module Host = Bigarray.Genarray in
  let hBuf = Host.init Bigarray.Float32 Bigarray.C_layout [| size |] (fun _ -> 0.0) in
  let dBuf = Hip.Deviceptr.alloc_and_memcpy hBuf in
  let stream = Hip.Stream.create () in
  let launch v =
    Hip.Stream.launch_kernel kernel ~grid_dim_x:num_blocks ~block_dim_x:num_threads
      ~shared_mem_bytes:0 stream
      [ Tensor dBuf; Single v; Size_t (Unsigned.Size_t.of_int size) ]
  in
  (* Captured work is recorded, not executed: the buffer stays zero until the graph launches. *)
  Hip.Graph.begin_capture stream;
  launch 1.0;
  launch 2.0;
  let graph = Hip.Graph.end_capture stream in
  let exec = Hip.Graph.instantiate graph in
  Hip.Graph.destroy graph;
  Hip.Stream.synchronize stream;
  Hip.Deviceptr.memcpy_D_to_H ~dst:hBuf ~src:dBuf ();
  Printf.printf "after capture, before launch: buf[0] = %.1f\n" (Host.get hBuf [| 0 |]);
  (* Each replay adds 1.0 then 2.0 to every element. *)
  Hip.Graph.launch exec stream;
  Hip.Graph.launch exec stream;
  Hip.Stream.synchronize stream;
  Hip.Deviceptr.memcpy_D_to_H ~dst:hBuf ~src:dBuf ();
  Printf.printf "after two launches: buf[0] = %.1f, buf[%d] = %.1f\n" (Host.get hBuf [| 0 |])
    (size - 1)
    (Host.get hBuf [| size - 1 |]);
  Hip.Graph.exec_destroy exec;
  (* Idempotent: a second destroy and the GC finalizer are both no-ops. *)
  Hip.Graph.exec_destroy exec;
  Gc.full_major ();
  Printf.printf "done\n"
