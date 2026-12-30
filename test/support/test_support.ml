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
