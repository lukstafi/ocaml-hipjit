(* A host copy on the last use of its bigarray keeps the bigarray alive until the driver call has
   returned, also when a collection runs at any allocation inside the copy. *)
open Hip

let size = 32

let () =
  init ();
  let ctx = Context.get_primary (Device.get ~ordinal:0) in
  Context.set_current ctx;
  let stream = Stream.create () in
  let device = Deviceptr.mem_alloc ~size_in_bytes:size in
  let whole =
    Bigarray.genarray_of_array1 (Bigarray.Array1.create Bigarray.char Bigarray.c_layout size)
  in
  Bigarray.Genarray.fill whole 'x';
  (* Each bigarray is a view of [whole], which owns the memory. *)
  let last_use name =
    Test_support.last_use ~stream ~make:(fun () -> Bigarray.Genarray.sub_left whole 0 size) name
  in
  last_use "Deviceptr.memcpy_H_to_D" "hip_memcpy_H_to_D" (fun src ->
      Deviceptr.memcpy_H_to_D ~dst:device ~src ());
  last_use "Deviceptr.memcpy_H_to_D of an interval" "hip_memcpy_H_to_D" (fun src ->
      Deviceptr.memcpy_H_to_D ~host_offset:8 ~length:8 ~dst:device ~src ());
  last_use "Deviceptr.memcpy_D_to_H" "hip_memcpy_D_to_H" (fun dst ->
      Deviceptr.memcpy_D_to_H ~dst ~src:device ());
  last_use "Deviceptr.memcpy_D_to_H of an interval" "hip_memcpy_D_to_H" (fun dst ->
      Deviceptr.memcpy_D_to_H ~host_offset:8 ~length:8 ~dst ~src:device ());
  last_use "Stream.memcpy_H_to_D" "hip_memcpy_H_to_D_async" (fun src ->
      Stream.memcpy_H_to_D ~dst:device ~src stream);
  last_use "Stream.memcpy_H_to_D of an interval" "hip_memcpy_H_to_D_async" (fun src ->
      Stream.memcpy_H_to_D ~host_offset:8 ~length:8 ~dst:device ~src stream);
  last_use "Stream.memcpy_D_to_H" "hip_memcpy_D_to_H_async" (fun dst ->
      Stream.memcpy_D_to_H ~dst ~src:device stream);
  last_use "Stream.memcpy_D_to_H of an interval" "hip_memcpy_D_to_H_async" (fun dst ->
      Stream.memcpy_D_to_H ~host_offset:8 ~length:8 ~dst ~src:device stream);
  ignore (Sys.opaque_identity (whole, device, ctx));
  Stream.destroy stream
