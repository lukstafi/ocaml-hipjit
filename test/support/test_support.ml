open Hip

(* Collects at every allocation of [f], also between reading a value's address and the driver call
   that uses it. OCaml 5.0 to 5.2 lack Memprof: there this only runs [f]. *)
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
   [nested] did not run then, but it can at another offset. *)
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
