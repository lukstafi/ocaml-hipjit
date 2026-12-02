(* Every function bound in hip_ffi/bindings.ml and hiprtc_ffi/bindings.ml is exported by the
   library hipjit loads. The libraries are loaded at first use rather than linked, so a binding to
   a symbol the library lacks would otherwise fail only at its first call -- and without a GPU
   most HIP functions are never called. Looks the symbols up without calling anything (no
   hipInit). *)

let check library_name library table =
  let names = List.map fst table in
  Printf.printf "%s: %s bindings\n" library_name
    (if names <> [] then "some" else "no");
  match Hipjit_loader.missing_symbols library names with
  | [] -> Printf.printf "%s: missing: none\n%!" library_name
  | missing ->
      Printf.printf "%s: missing:\n" library_name;
      List.iter
        (fun name ->
          let symbol = List.assoc name table in
          if symbol = name then Printf.printf "  %s\n" name
          else Printf.printf "  %s (exported as %s)\n" name symbol)
        missing;
      Printf.printf "%!"

let ends_with ~suffix s =
  let n = String.length s and k = String.length suffix in
  n >= k && String.sub s (n - k) k = suffix

let () =
  check "HIP runtime" Hip_ffi.C.library (Hip_ffi.C.symbol_table ());
  check "hiprtc" Hiprtc_ffi.C.library (Hiprtc_ffi.C.symbol_table ());
  (* HIP 6 changed hipDeviceProp_t's layout; its headers rename the function taking it. *)
  let symbol = Hip_ffi.C.symbol "hipGetDeviceProperties" in
  let expected =
    if Hip_ffi.C.major >= 6 then ends_with ~suffix:"R0600" symbol
    else symbol = "hipGetDeviceProperties"
  in
  Printf.printf "hipGetDeviceProperties symbol matches the HIP major version: %b%s\n" expected
    (if expected then "" else " (" ^ symbol ^ ")")
