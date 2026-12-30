(* Frees on the default stream while another device than the memory's is current, on a stub HIP
   runtime with two devices (two_devices_hip.c, the argument): on one GPU, a free that reaches the
   wrong device's stream does not show. *)

open Hip

(* The loader takes HIP_PATH before the SDK of the build. *)
let use_stub file =
  let absolute name = Filename.concat (Sys.getcwd ()) name in
  let sdk = absolute "two_devices_sdk" in
  let dir = Filename.concat sdk "lib" in
  List.iter (fun d -> if not (Sys.file_exists d) then Sys.mkdir d 0o755) [ sdk; dir ];
  let link = Filename.concat dir (Printf.sprintf "libamdhip64.so.%d" Hip_ffi.C.major) in
  (try Sys.remove link with Sys_error _ -> ());
  Unix.symlink (absolute file) link;
  Unix.putenv "HIP_PATH" sdk

(* A variable of the stub. Fails if another library was loaded. *)
let stub name =
  Ctypes.(
    from_voidp int (ptr_of_raw_address (Hipjit_loader.symbol_address Hip_ffi.C.library name)))

let set_device ordinal = Device.set_current (Device.get ~ordinal)
let current_device () = Device.get_ordinal (Device.get_current ())

(* Memory of device 1, with device 0 current. *)
let on_other_device alloc =
  set_device 1;
  let ptr = alloc () in
  set_device 0;
  ptr

(* Keeps the memory, so that no finalizer frees during another case. *)
let kept = ref []

let keep ptr =
  kept := ptr :: !kept;
  ptr

(* Runs [free] and checks what reached HIP. Returns the number of frees that HIP accepted. *)
let checking name free =
  let open Ctypes in
  let frees = stub "stub_frees" and misplaced = stub "stub_misplaced_frees" in
  let before = !@frees and misplaced_before = !@misplaced in
  free ();
  if !@misplaced <> misplaced_before then
    failwith (name ^ ": the free missed the default stream of the memory's device");
  if current_device () <> 0 then failwith (name ^ ": the free changed the current device");
  !@frees - before

let refusing refuse f =
  let open Ctypes in
  let flag = stub "stub_refuse_frees" in
  flag <-@ Bool.to_int refuse;
  Fun.protect ~finally:(fun () -> flag <-@ 0) f

let test_free name ~refuse alloc =
  let ptr = keep (on_other_device alloc) in
  let heard = ref 0 in
  let hook ~message ~status:_ =
    if message = "hip_free_async" then (
      incr heard;
      if current_device () <> 0 then failwith (name ^ ": the hook ran with another device current"))
  in
  let accepted =
    refusing refuse @@ fun () ->
    checking name (fun () ->
        hip_call_hook := Some hook;
        Fun.protect ~finally:(fun () -> hip_call_hook := None) @@ fun () ->
        match Stream.mem_free Stream.no_stream ptr with
        | () -> if refuse then failwith (name ^ ": the refusal did not raise")
        | exception Hip_error { message = "hip_free_async"; _ } when refuse -> ())
  in
  if !heard <> 1 || accepted <> Bool.to_int (not refuse) then
    failwith (name ^ ": expected one free");
  if Deviceptr.is_freed ptr = refuse then failwith (name ^ ": wrong freed flag")

let test_finalizer alloc =
  let[@inline never] drop () = ignore (on_other_device alloc) in
  let accepted =
    checking "finalizer" (fun () ->
        drop ();
        Gc.full_major ();
        Gc.full_major ())
  in
  if accepted <> 1 then failwith "finalizer: expected one free"

(* An exception from a finalizer at any allocation of the free: the flag must tell whether HIP freed
   the memory. *)
let test_exceptions name ~refuse alloc =
  refusing refuse @@ fun () ->
  let raised = ref 0 in
  let rec from offset =
    let ptr = keep (on_other_device alloc) in
    let more = ref true in
    let accepted =
      checking name (fun () ->
          match
            Test_support.with_nested_at offset
              ~nested:(fun () -> raise Exit)
              (fun () -> try Stream.mem_free Stream.no_stream ptr with Hip_error _ -> ())
          with
          | collected -> more := collected
          | exception Exit -> incr raised)
    in
    if Deviceptr.is_freed ptr <> (accepted = 1) then
      failwith (name ^ ": an exception left the wrong freed flag");
    (* An allocation takes at least two words. *)
    if !more then from (offset + 2)
  in
  from 0;
  if !raised = 0 then failwith (name ^ ": no finalizer raised during the free")

let () =
  use_stub Sys.argv.(1);
  init ();
  let stream_memory size_in_bytes () = Stream.mem_alloc Stream.no_stream ~size_in_bytes in
  let device_memory () = Deviceptr.mem_alloc ~size_in_bytes:1 in
  List.iter
    (fun refuse ->
      let name what = what ^ if refuse then ", refused" else "" in
      test_free (name "memory of the default stream") ~refuse (stream_memory 1);
      test_free (name "memory of no stream") ~refuse device_memory;
      test_free (name "memory of no bytes") ~refuse (stream_memory 0);
      test_exceptions (name "exceptions") ~refuse (stream_memory 1);
      test_exceptions (name "exceptions, memory of no bytes") ~refuse (stream_memory 0))
    [ false; true ];
  test_finalizer (stream_memory 1);
  print_endline "Frees on the default stream reach the device of the memory"
