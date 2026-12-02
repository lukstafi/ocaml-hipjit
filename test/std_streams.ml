(* The HIP runtime, loaded at first use, must not take over a C stderr the program installed
   before that use. ROCclr copies [stderr] into its log stream when the library loads, and once
   the runtime is initialized its exit handler fcloses that copy if it differs from [stderr] by
   then. Here the program installs its own C stderr (glibc only: elsewhere [stderr] cannot be
   assigned), loads and initializes the HIP runtime, then puts glibc's stream back. Had the
   runtime copied the program's stream, it would close it at exit -- with a stream allocated by
   fdopen, as in OCANNL, freeing memory still in use -- and the stream reports the close on
   stdout. *)

external replace_stderr : unit -> bool = "std_streams_replace_stderr"
external restore_stderr : unit -> unit = "std_streams_restore_stderr"

let () =
  let replaced = replace_stderr () in
  Hip.init ();
  if replaced then restore_stderr ();
  print_endline "HIP runtime initialized while the program had its own C stderr"
