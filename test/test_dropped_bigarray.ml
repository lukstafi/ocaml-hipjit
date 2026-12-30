(* A host copy on the last use of its bigarray keeps the bigarray alive until the driver call has
   returned, also when a collection runs at any allocation inside the copy. *)
open Hip

(* Collects at every allocation of [f], also between reading the bigarray's address and the driver
   call that uses it. OCaml 5.0 to 5.2 lack Memprof: there this only runs [f]. *)
let collecting_at_allocations f =
  match Scanf.sscanf Sys.ocaml_version "%d.%d" (fun major minor -> (major, minor)) with
  | 5, (0 | 1 | 2) -> f ()
  | _ ->
      let on_alloc _ =
        Gc.full_major ();
        None
      in
      let tracker =
        { Gc.Memprof.null_tracker with alloc_minor = on_alloc; alloc_major = on_alloc }
      in
      ignore (Gc.Memprof.start ~sampling_rate:1. ~callstack_size:0 tracker);
      Fun.protect ~finally:Gc.Memprof.stop f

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
  (* Runs [copy] on the last use of a bigarray, and checks that the driver call [operation] returns
     before the bigarray is found unreachable. The bigarray is a view of [whole], which owns the
     memory: so a failing case, or an asynchronous copy still running, touches no freed memory. *)
  let last_use name operation copy =
    let returned = ref false and early = ref false and collected = ref false in
    let hook ~message ~status:_ = if message = operation then returned := true in
    let[@inline never] run () =
      let view = Bigarray.Genarray.sub_left whole 0 size in
      Gc.finalise
        (fun _ ->
          collected := true;
          if not !returned then early := true)
        view;
      collecting_at_allocations (fun () -> copy view)
    in
    hip_call_hook := Some hook;
    run ();
    Stream.synchronize stream;
    Gc.full_major ();
    Gc.full_major ();
    hip_call_hook := None;
    Printf.printf "%s: %s\n%!" name
      (if not !returned then "FAIL, no driver call"
       else if not !collected then "FAIL, the test itself keeps the bigarray"
       else if !early then "FAIL, collected before the call returned"
       else "PASS")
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
