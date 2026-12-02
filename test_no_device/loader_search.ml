(* Hipjit_loader's search and failure reporting, on a library that does not exist: candidates in
   the SDK directory named by HIP_PATH come in order (the exact file name first, then compatible
   ones by rank), files that fail to load are reported, the system's search comes last, and the
   failure is an exception from the first call rather than a failure to start. Fake candidates
   are empty files, which the system loader rejects. *)

let () =
  let sdk = Filename.concat (Sys.getcwd ()) "loader_search_sdk" in
  let dir = Filename.concat sdk (if Sys.win32 then "bin" else "lib") in
  List.iter (fun d -> if not (Sys.file_exists d) then Sys.mkdir d 0o755) [ sdk; dir ];
  let files = [ "hipjit_fake_7"; "hipjit_fake_7_2"; "hipjit_fake_7_5"; "hipjit_fake_6_9"; "other" ] in
  List.iter (fun f -> close_out (open_out (Filename.concat dir f))) files;
  (* Only for this test: hipjit itself never changes the environment. *)
  Unix.putenv "HIP_PATH" sdk;
  let compatible name =
    let prefix = "hipjit_fake_7_" in
    let n = String.length prefix in
    if String.length name > n && String.sub name 0 n = prefix then
      int_of_string_opt (String.sub name n (String.length name - n))
    else None
  in
  let library =
    Hipjit_loader.make
      {
        library = "a fake library";
        version = (7, 1);
        file = "hipjit_fake_7";
        compatible;
        symbol = Fun.id;
        system_first = false;
        preload = (fun _ -> false);
      }
  in
  let module F = Hipjit_loader.Foreign (struct
    let library = library
  end) in
  (* Binding a function loads nothing. *)
  let fake_call = F.foreign "hipjit_fake_function" Ctypes.(int @-> returning int) in
  Printf.printf "available: %b\n" (Hipjit_loader.available library);
  Printf.printf "loaded from: %s\n"
    (Option.value ~default:"<none>" (Hipjit_loader.loaded_from library));
  match fake_call 1 with
  | _ -> print_endline "the call unexpectedly succeeded"
  | exception (Hipjit_loader.Library_not_found { library; built_against; attempts } as exn) ->
      Printf.printf "Library_not_found: %s, built against %s\n" library built_against;
      List.iter
        (fun (where, _why) ->
          if Filename.dirname where = dir then Printf.printf "tried %s\n" (Filename.basename where)
          else if where = "hipjit_fake_7" then print_endline "tried the system search")
        attempts;
      Printf.printf "last tried the system search: %b\n"
        (fst (List.nth attempts (List.length attempts - 1)) = "hipjit_fake_7");
      let message = Printexc.to_string exn in
      let expected = "hipjit: cannot load a fake library (hipjit was built against HIP 7.1" in
      Printf.printf "printer: %b\n"
        (String.length message >= String.length expected
        && String.sub message 0 (String.length expected) = expected)
