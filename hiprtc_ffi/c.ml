module Types = Types_generated

external symbol : string -> string = "hipjit_hiprtc_symbol"

(* Every function bound in bindings.ml, with its exported symbol: see gen_symbols.ml. *)
external symbol_table : unit -> (string * string) list = "hipjit_hiprtc_symbol_table"

let major = Types_generated.hip_version_major
let minor = Types_generated.hip_version_minor

(* [hiprtc<MM><mm>.dll] with the same major version, ranked by the minor version; [None] for
   anything else, including [hiprtc-builtins<MM><mm>.dll]. *)
let windows_minor name =
  let is_digit c = c >= '0' && c <= '9' in
  if
    String.length name = 14
    && String.sub name 0 6 = "hiprtc"
    && Filename.check_suffix name ".dll"
    && String.for_all is_digit (String.sub name 6 4)
    && int_of_string (String.sub name 6 2) = major
  then Some (int_of_string (String.sub name 8 2))
  else None

(* hiprtc: [libhiprtc.so.<major>] on Linux; on Windows [hiprtc<MM><mm>.dll] in the SDK's bin
   directory, where hiprtc-builtins and comgr live too. *)
let library =
  Hipjit_loader.make
    {
      library = "the HIP runtime compiler (hiprtc)";
      version = (major, minor);
      file =
        (if Sys.win32 then Printf.sprintf "hiprtc%02d%02d.dll" major minor
         else Printf.sprintf "libhiprtc.so.%d" major);
      compatible = (if Sys.win32 then windows_minor else fun _ -> None);
      symbol;
      system_first = false;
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
