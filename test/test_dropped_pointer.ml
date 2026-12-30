(* An operation on the last use of a device pointer keeps it alive until its driver call has
   returned, also when a collection runs at any allocation inside the operation. Its finalizer
   is what frees an allocation. A pointer to a global retains the module, which owns the memory, and
   so does a function of the module. *)
open Hip

let source =
  {|__device__ unsigned data[8];
extern "C" __global__ void touch(unsigned *x) { x[0] += data[0]; }|}

let size_in_bytes = 32
let half = size_in_bytes / 2

(* A module is not unloaded before the value from [make], its only user, is dropped, and is unloaded
   after that. A finalizer makes the value reachable again first, which must not end the hold. *)
let test_hold name make =
  (* Whether HIP accepted each unload, latest first. *)
  let unloads = ref [] in
  let hook ~message ~status =
    if message = "hip_module_unload" then unloads := is_success status :: !unloads
  in
  let collect () =
    Gc.full_major ();
    Gc.full_major ()
  in
  let kept = ref None in
  let[@inline never] get_and_drop () =
    Gc.finalise (fun value -> kept := Some value) (make ())
  in
  hip_call_hook := Some hook;
  get_and_drop ();
  collect ();
  collect ();
  let early = !unloads <> [] and was_kept = Option.is_some !kept in
  kept := None;
  collect ();
  hip_call_hook := None;
  Printf.printf "%s: %s\n%!" name
    (if not was_kept then "FAIL, the test's own finalizer did not run"
     else if early then "FAIL, the module was unloaded while in use"
     else if !unloads <> [ true ] then "FAIL, no single successful unload after the drop"
     else "PASS")

let () =
  init ();
  let device = Device.get ~ordinal:0 in
  let ctx = Context.get_primary device in
  Context.set_current ctx;
  let code =
    Hiprtc.compile_to_code ~hip_src:source ~name:"touch.hip"
      ~options:[ "--offload-arch=" ^ (Device.get_attributes device).gcn_arch_name ]
      ~with_debug:false
  in
  test_hold "Module.get_global" (fun () ->
      fst (Module.get_global (Module.load_data code) ~name:"data"));
  test_hold "Module.get_function" (fun () ->
      Module.get_function (Module.load_data code) ~name:"touch");
  test_hold "Module.load_data" (fun () -> Module.load_data code);
  let module_ = Module.load_data code in
  let kernel = Module.get_function module_ ~name:"touch" in
  let stream = Stream.create () in
  let kept = Deviceptr.mem_alloc ~size_in_bytes in
  let host =
    Bigarray.genarray_of_array1
      (Bigarray.Array1.create Bigarray.char Bigarray.c_layout size_in_bytes)
  in
  Bigarray.Genarray.fill host 'x';
  let raw = Ctypes.(allocate_n char ~count:size_in_bytes) in
  let raw_host = Ctypes.to_voidp raw in
  (* Each pointer is to the global of [module_], which owns the memory. *)
  let last_use name =
    Test_support.last_use ~stream
      ~make:(fun () -> fst (Module.get_global module_ ~name:"data"))
      name
  in
  let zero8 = Unsigned.UChar.zero and zero16 = Unsigned.UShort.zero in
  last_use "Deviceptr.memset_d8" "hip_memset_d8" (fun ptr ->
      Deviceptr.memset_d8 ptr zero8 ~length:32);
  last_use "Deviceptr.memset_d16" "hip_memset_d16" (fun ptr ->
      Deviceptr.memset_d16 ptr zero16 ~length:16);
  last_use "Deviceptr.memset_d32" "hip_memset_d32" (fun ptr ->
      Deviceptr.memset_d32 ptr 0 ~length:8);
  last_use "Deviceptr.memcpy_H_to_D" "hip_memcpy_H_to_D" (fun dst ->
      Deviceptr.memcpy_H_to_D ~dst ~src:host ());
  last_use "Deviceptr.memcpy_H_to_D at an offset" "hip_memcpy_H_to_D" (fun dst ->
      Deviceptr.memcpy_H_to_D ~dst_offset:half ~dst ~src:host ());
  last_use "Deviceptr.memcpy_H_to_D_unsafe" "hip_memcpy_H_to_D" (fun dst ->
      Deviceptr.memcpy_H_to_D_unsafe ~dst ~src:raw_host ~size_in_bytes);
  last_use "Deviceptr.memcpy_D_to_H" "hip_memcpy_D_to_H" (fun src ->
      Deviceptr.memcpy_D_to_H ~dst:host ~src ());
  last_use "Deviceptr.memcpy_D_to_H at an offset" "hip_memcpy_D_to_H" (fun src ->
      Deviceptr.memcpy_D_to_H ~src_offset:half ~dst:host ~src ());
  last_use "Deviceptr.memcpy_D_to_H_unsafe" "hip_memcpy_D_to_H" (fun src ->
      Deviceptr.memcpy_D_to_H_unsafe ~dst:raw_host ~src ~size_in_bytes);
  last_use "Deviceptr.memcpy_D_to_D, destination" "hip_memcpy_D_to_D" (fun dst ->
      Deviceptr.memcpy_D_to_D ~size_in_bytes ~dst ~src:kept ());
  last_use "Deviceptr.memcpy_D_to_D, source" "hip_memcpy_D_to_D" (fun src ->
      Deviceptr.memcpy_D_to_D ~size_in_bytes ~dst:kept ~src ());
  last_use "Deviceptr.memcpy_peer, destination" "hip_memcpy_peer" (fun dst ->
      Deviceptr.memcpy_peer ~size_in_bytes ~dst ~dst_device:device ~src:kept ~src_device:device ());
  last_use "Deviceptr.memcpy_peer, source" "hip_memcpy_peer" (fun src ->
      Deviceptr.memcpy_peer ~size_in_bytes ~dst:kept ~dst_device:device ~src ~src_device:device ());
  last_use "Stream.memset_d8" "hip_memset_d8_async" (fun ptr ->
      Stream.memset_d8 ptr zero8 ~length:32 stream);
  last_use "Stream.memset_d16" "hip_memset_d16_async" (fun ptr ->
      Stream.memset_d16 ptr zero16 ~length:16 stream);
  last_use "Stream.memset_d32" "hip_memset_d32_async" (fun ptr ->
      Stream.memset_d32 ptr 0 ~length:8 stream);
  last_use "Stream.memcpy_H_to_D" "hip_memcpy_H_to_D_async" (fun dst ->
      Stream.memcpy_H_to_D ~dst ~src:host stream);
  last_use "Stream.memcpy_H_to_D at an offset" "hip_memcpy_H_to_D_async" (fun dst ->
      Stream.memcpy_H_to_D ~dst_offset:half ~dst ~src:host stream);
  last_use "Stream.memcpy_D_to_H" "hip_memcpy_D_to_H_async" (fun src ->
      Stream.memcpy_D_to_H ~dst:host ~src stream);
  last_use "Stream.memcpy_D_to_H at an offset" "hip_memcpy_D_to_H_async" (fun src ->
      Stream.memcpy_D_to_H ~src_offset:half ~dst:host ~src stream);
  last_use "Stream.memcpy_D_to_D, destination" "hip_memcpy_D_to_D_async" (fun dst ->
      Stream.memcpy_D_to_D ~size_in_bytes ~dst ~src:kept stream);
  last_use "Stream.memcpy_D_to_D, source" "hip_memcpy_D_to_D_async" (fun src ->
      Stream.memcpy_D_to_D ~size_in_bytes ~dst:kept ~src stream);
  last_use "Stream.memcpy_peer, destination" "hip_memcpy_peer_async" (fun dst ->
      Stream.memcpy_peer ~size_in_bytes ~dst ~dst_device:device ~src:kept ~src_device:device
        stream);
  last_use "Stream.memcpy_peer, source" "hip_memcpy_peer_async" (fun src ->
      Stream.memcpy_peer ~size_in_bytes ~dst:kept ~dst_device:device ~src ~src_device:device
        stream);
  let launch param =
    Stream.launch_kernel kernel ~grid_dim_x:1 ~block_dim_x:1 ~shared_mem_bytes:0 stream [ param ]
  in
  last_use "Stream.launch_kernel" "hip_module_launch_kernel" (fun ptr ->
      launch (Stream.Tensor ptr));
  last_use "Stream.launch_kernel at an offset" "hip_module_launch_kernel" (fun ptr ->
      launch (Stream.Tensor_at (Deviceptr.offset ptr ~bytes:half)));
  ignore (Sys.opaque_identity (module_, kept, host, raw, ctx));
  Stream.destroy stream
