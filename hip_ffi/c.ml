module Types = Types_generated

external symbol : string -> string = "hipjit_hip_symbol"

(* Every function bound in bindings.ml, with its exported symbol: see gen_symbols.ml. *)
external symbol_table : unit -> (string * string) list = "hipjit_hip_symbol_table"

let major = Types_generated.hip_version_major
let minor = Types_generated.hip_version_minor

(* The HIP runtime: [libamdhip64.so.<major>] on Linux; on Windows [amdhip64_<major>.dll] (from ROCm
   6; earlier versions shipped an unversioned [amdhip64.dll]), which the AMD display driver installs
   in System32 -- the copy matching the driver, hence searched first, as the loader would do for a
   linked DLL. *)
let library =
  let file =
    if not Sys.win32 then Printf.sprintf "libamdhip64.so.%d" major
    else if major >= 6 then Printf.sprintf "amdhip64_%d.dll" major
    else "amdhip64.dll"
  in
  Hipjit_loader.make
    {
      library = "the HIP runtime (amdhip64)";
      version = (major, minor);
      file;
      compatible = (fun _ -> None);
      symbol;
      system_first = Sys.win32;
      preload =
        (fun n ->
          Sys.win32
          && String.length n > 9
          && String.sub n 0 9 = "amd_comgr"
          && Filename.check_suffix n ".dll");
    }

module Functions = Bindings.Functions (Hipjit_loader.Foreign (struct
  let library = library
end))
