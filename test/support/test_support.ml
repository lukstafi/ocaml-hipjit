open Hip

let has_memprof =
  match Scanf.sscanf Sys.ocaml_version "%d.%d" (fun major minor -> (major, minor)) with
  | 5, (0 | 1 | 2) -> false
  | _ -> true

let on_another_thread f =
  let result = ref (Ok ()) in
  Thread.join (Thread.create (fun () -> try f () with exn -> result := Error exn) ());
  Result.iter_error raise !result

(* What HIP makes of the call. *)
let outcome f =
  match f () with () -> "accepted" | exception Hip_error { status; _ } -> error_name status

(* Runs [action] at every allocation of [f]. Without Memprof this only runs [f]. *)
let at_allocations action f =
  if not has_memprof then f ()
  else
    let on_alloc _ =
      action ();
      None
    in
    let tracker =
      { Gc.Memprof.null_tracker with alloc_minor = on_alloc; alloc_major = on_alloc }
    in
    ignore (Gc.Memprof.start ~sampling_rate:1. ~callstack_size:0 tracker);
    Fun.protect ~finally:Gc.Memprof.stop f

(* Collects at every allocation of [f], also between reading a value's address and the driver call
   that uses it. *)
let collecting_at_allocations f = at_allocations Gc.full_major f

(* Runs [action] at each allocation of [f], with its number from 1, where a finalizer could run and
   do the same, also raise. [f] must not raise. Returns the number of allocations. *)
let counting_allocations action f =
  let inside = ref false and count = ref 0 in
  let step () =
    if !inside then (
      incr count;
      action !count)
  in
  at_allocations step (fun () ->
      inside := true;
      f ();
      inside := false);
  !count

(* Runs [action] at the [n]th allocation of [f] only, and returns whether [f] has so many. *)
let at_allocation n action f =
  counting_allocations (fun count -> if count = n then action ()) f >= n

(* Runs [run] on the last use of the value from [make], and checks that the driver call [operation]
   returns before the value is found unreachable. Afterwards it synchronizes [stream], where [run]
   can have queued work. Something else must own the memory that the value stands for: then
   neither a failing case nor work still running touches freed memory. *)
let last_use ~stream ~make name operation run =
  let returned = ref false and early = ref false and collected = ref false in
  let hook ~message ~status:_ = if message = operation then returned := true in
  let[@inline never] run () =
    let value = make () in
    Gc.finalise
      (fun _ ->
        collected := true;
        if not !returned then early := true)
      value;
    collecting_at_allocations (fun () -> run value)
  in
  hip_call_hook := Some hook;
  run ();
  Stream.synchronize stream;
  Gc.full_major ();
  Gc.full_major ();
  hip_call_hook := None;
  Printf.printf "%s: %s\n%!" name
    (if not !returned then "FAIL, no driver call"
     else if not !collected then "FAIL, the test itself keeps the value"
     else if !early then "FAIL, collected before the call returned"
     else "PASS")

(* Runs [call] with [nested] in a finalizer that a minor collection starts during it, once [offset]
   more words are allocated. Whether to try further offsets: not if the call allocated too little for
   a collection. One that came before the call, for the major heap's sake, says nothing about that:
   [nested] did not run then, but it can at another offset. No offset reaches the last allocations of
   a call if something in it makes the collection come early: see [at_allocation]. *)
let with_nested_at offset ~nested call =
  let inside = ref false and collected = ref false in
  let[@inline never] arm () =
    Gc.finalise_last
      (fun () ->
        collected := true;
        if !inside then nested ())
      (ref 0)
  in
  Gc.minor ();
  arm ();
  while Gc.get_minor_free () > offset do
    ignore (Sys.opaque_identity (ref 0))
  done;
  inside := true;
  call ();
  inside := false;
  !collected

(* The kernel [spin] runs for about a second. The shift keeps the compiler from shortening the loop. *)
let spin_source =
  {|extern "C" __global__ void spin(unsigned *data) {
  unsigned x = data[0];
  for (int i = 0; i < 200000000; ++i) x = (x ^ (x >> 13)) * 1664525u + 1013904223u;
  data[0] = x;
}|}

(* What [spin] makes of a zero. *)
let spin_of_zero = 0x42d42951l

(* Has hipjit load [file], a HIP runtime of the test's own, before any HIP call: the loader takes
   HIP_PATH before the SDK of the build. Not on Windows, where it takes the system's runtime
   first. *)
let use_stub_hip file =
  let absolute name = Filename.concat (Sys.getcwd ()) name in
  let sdk = absolute (Filename.remove_extension (Filename.basename file) ^ "_sdk") in
  let dir = Filename.concat sdk "lib" in
  List.iter (fun d -> if not (Sys.file_exists d) then Sys.mkdir d 0o755) [ sdk; dir ];
  let link = Filename.concat dir (Printf.sprintf "libamdhip64.so.%d" Hip_ffi.C.major) in
  (try Sys.remove link with Sys_error _ -> ());
  Unix.symlink (absolute file) link;
  Unix.putenv "HIP_PATH" sdk

(* An [int] variable of that runtime. Fails if another library was loaded. *)
let stub_variable name =
  Ctypes.(
    from_voidp int (ptr_of_raw_address (Hipjit_loader.symbol_address Hip_ffi.C.library name)))
