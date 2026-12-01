(* The provenance queries that need no device: after a compilation (which makes hiprtc load comgr),
   the loader-selected libraries, and host driver identity. Nothing here calls [Hip.init].
   Set HIPJIT_SHOW_PROVENANCE=true to also dump the raw values. *)

let () =
  ignore
  @@ Hiprtc.compile_to_code ~hip_src:"extern \"C\" __global__ void k(float *x) { x[0] = 1.0f; }"
       ~name:"k.hip" ~options:[ "--offload-arch=gfx1100" ] ~with_debug:false;
  let libs = Hip.Provenance.loaded_libraries () in
  let has component = List.exists (fun l -> l.Hip.Provenance.component = component) libs in
  List.iter
    (fun c -> Printf.printf "loaded %s: %b\n%!" c (has c))
    [ "amdhip64"; "hiprtc"; "amd_comgr" ];
  Printf.printf "loaded library paths exist: %b\n%!"
    (List.for_all (fun l -> Sys.file_exists l.Hip.Provenance.path) libs);
  Printf.printf "loaded libraries are deterministic: %b\n%!"
    (libs = Hip.Provenance.loaded_libraries ());
  let driver = Hip.Provenance.driver () in
  (* A Windows machine without an AMD display adapter (e.g. CI) has no AMD driver entries. *)
  Printf.printf "driver identity present where expected: %b\n%!" (Sys.win32 || driver <> []);
  Printf.printf "driver identity is deterministic: %b\n%!" (driver = Hip.Provenance.driver ());
  if Sys.getenv_opt "HIPJIT_SHOW_PROVENANCE" = Some "true" then (
    List.iter
      (fun l -> prerr_endline @@ Sexplib0.Sexp.to_string_hum @@ Hip.Provenance.sexp_of_library l)
      libs;
    List.iter (fun (k, v) -> Printf.eprintf "driver %s = %s\n" k v) driver);
  Printf.printf "OK\n%!"
