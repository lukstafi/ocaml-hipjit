(* Provenance queries: what the loader actually selected, and driver / firmware identity. Prints
   only machine-independent facts; set HIPJIT_SHOW_PROVENANCE=true to also dump the raw values. *)

let () =
  Hip.init ();
  let device = Hip.Device.get ~ordinal:0 in
  (* comgr (and the LLVM it links) is loaded lazily, on the first compilation. *)
  ignore
  @@ Hiprtc.compile_to_code ~hip_src:"extern \"C\" __global__ void k(float *x) { x[0] = 1.0f; }"
       ~name:"k.hip" ~options:[] ~with_debug:false;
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
  Printf.printf "driver identity non-empty: %b\n%!" (driver <> []);
  Printf.printf "driver identity is deterministic: %b\n%!" (driver = Hip.Provenance.driver ());
  let firmware = Hip.Provenance.device_firmware device in
  Printf.printf "device firmware is deterministic: %b\n%!"
    (firmware = Hip.Provenance.device_firmware device);
  if Sys.getenv_opt "HIPJIT_SHOW_PROVENANCE" = Some "true" then (
    Printf.printf "runtime %d, driver_get_version %d\n" (Hip.runtime_get_version ())
      (Hip.driver_get_version ());
    List.iter
      (fun l -> print_endline @@ Sexplib0.Sexp.to_string_hum @@ Hip.Provenance.sexp_of_library l)
      libs;
    List.iter (fun (k, v) -> Printf.printf "driver %s = %s\n" k v) driver;
    List.iter (fun (k, v) -> Printf.printf "firmware %s = %s\n" k v) firmware);
  Printf.printf "OK\n%!"
