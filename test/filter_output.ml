(* Usage: filter_output PROGRAM [ARGUMENT]...

   Runs a test and passes its standard output on, without the banner line "HIP Library Path: ..."
   that amdhip64_*.dll prints there when it loads: test outputs are to be the same on all machines
   and platforms. Exits with the test's status.

   The output of a failed test goes to stderr instead: dune does not show what a failed action sent
   to a file, so the lines that say which check failed would be lost. *)

let is_banner line = String.length line >= 17 && String.sub line 0 17 = "HIP Library Path:"

let () =
  let command = Array.sub Sys.argv 1 (Array.length Sys.argv - 1) in
  let from_test = Unix.open_process_args_in command.(0) command in
  (* Unix opens it in binary mode, which on Windows would keep the carriage returns. *)
  set_binary_mode_in from_test false;
  let output = Buffer.create 4096 in
  (try
     while true do
       let line = input_line from_test in
       if not (is_banner line) then (
         Buffer.add_string output line;
         Buffer.add_char output '\n')
     done
   with End_of_file -> ());
  match Unix.close_process_in from_test with
  | Unix.WEXITED 0 -> print_string (Buffer.contents output)
  | status ->
      prerr_string (Buffer.contents output);
      exit
        (match status with
        | Unix.WEXITED code -> code
        | Unix.WSIGNALED signal | Unix.WSTOPPED signal ->
            Printf.eprintf "%s was killed by signal %d (OCaml's number)\n" command.(0) signal;
            2)
