open Hiprtc_ffi.Bindings_types
module Hiprtc_funs = Hiprtc_ffi.C.Functions

type result = hiprtc_result
(** See {{:https://rocm.docs.amd.com/projects/HIP/en/latest/reference/hiprtc.html} hiprtcResult}. *)

let sexp_of_result = sexp_of_hiprtc_result

exception Hiprtc_error of { status : result; message : string }

let error_printer = function
  | Hiprtc_error { status; message } ->
      ignore @@ Format.flush_str_formatter ();
      Format.fprintf Format.str_formatter "%s:@ %a" message Sexplib0.Sexp.pp_hum
        (sexp_of_result status);
      Some (Format.flush_str_formatter ())
  | _ -> None

let () = Printexc.register_printer error_printer

exception Library_not_found = Hipjit_loader.Library_not_found

let library_available () = Hipjit_loader.available Hiprtc_ffi.C.library
let is_success = function HIPRTC_SUCCESS -> true | _ -> false

let error_string status = Hiprtc_funs.hiprtc_get_error_string status

let version () =
  let open Ctypes in
  let major = allocate int 0 in
  let minor = allocate int 0 in
  let status = Hiprtc_funs.hiprtc_version major minor in
  if status <> HIPRTC_SUCCESS then
    raise @@ Hiprtc_error { status; message = "hiprtc_version" };
  (!@major, !@minor)

type compile_to_code_result = {
  log : string option;
  code : (char Ctypes.ptr[@sexp.opaque]);
  code_length : int;
  included_files : string list option;
}

let sexp_of_compile_to_code_result { log; code = _; code_length; included_files } =
  let log_sexp =
    match log with
    | None -> Sexplib0.Sexp.Atom "None"
    | Some s -> Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "Some"; Sexplib0.Sexp.Atom s ]
  in
  Sexplib0.Sexp.List
    [
      Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "log"; log_sexp ];
      Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "code"; Sexplib0.Sexp.Atom "<opaque>" ];
      Sexplib0.Sexp.List
        [ Sexplib0.Sexp.Atom "code_length"; Sexplib0.Sexp.Atom (Int.to_string code_length) ];
      Sexplib0.Sexp.List
        [
          Sexplib0.Sexp.Atom "included_files";
          (match included_files with
          | None -> Sexplib0.Sexp.Atom "None"
          | Some files ->
              Sexplib0.Sexp.List
                [
                  Sexplib0.Sexp.Atom "Some";
                  Sexplib0.Sexp.List (List.map (fun f -> Sexplib0.Sexp.Atom f) files);
                ]);
        ];
    ]

(* The make-rule target name of the dependency file requested by [~track_includes]. *)
let deps_target = "hipjit_included_files"

(* Parses a make-syntax dependency file ["<target>: dep1 dep2 \\\n dep3 ..."] as written by clang:
   backslash-newline continues the line, backslash-space is a space inside a path, [\#] is [#] and
   [$$] is [$]; any other backslash is literal (Windows path separators). *)
let parse_deps_file contents =
  let prefix = deps_target ^ ":" in
  let plen = String.length prefix in
  if String.length contents < plen || String.sub contents 0 plen <> prefix then None
  else
    let n = String.length contents in
    let files = ref [] and buf = Buffer.create 128 in
    let flush () =
      if Buffer.length buf > 0 then (
        files := Buffer.contents buf :: !files;
        Buffer.clear buf)
    in
    let i = ref plen in
    while !i < n do
      let c = contents.[!i] in
      (if c = '\\' && !i + 1 < n then (
         match contents.[!i + 1] with
         | '\n' ->
             flush ();
             incr i
         | '\r' when !i + 2 < n && contents.[!i + 2] = '\n' ->
             flush ();
             i := !i + 2
         | (' ' | '#') as c' ->
             Buffer.add_char buf c';
             incr i
         | _ -> Buffer.add_char buf c)
       else if c = '$' && !i + 1 < n && contents.[!i + 1] = '$' then (
         Buffer.add_char buf '$';
         incr i)
       else
         match c with ' ' | '\t' | '\n' | '\r' -> flush () | _ -> Buffer.add_char buf c);
      incr i
    done;
    flush ();
    Some (List.rev !files)

(* Reads a whole file; [None] on any error. Avoids [In_channel] (OCaml >= 4.14). Reads in chunks
   until end of file rather than trusting the reported length, which sysfs files misreport. *)
let read_file file =
  match open_in_bin file with
  | exception Sys_error _ -> None
  | ic ->
      Fun.protect
        ~finally:(fun () -> close_in_noerr ic)
        (fun () ->
          let buf = Buffer.create 256 and chunk = Bytes.create 4096 in
          let rec go () =
            match input ic chunk 0 (Bytes.length chunk) with
            | 0 -> ()
            | n ->
                Buffer.add_subbytes buf chunk 0 n;
                go ()
          in
          match go () with exception Sys_error _ -> None | () -> Some (Buffer.contents buf))

let read_included_files ~name deps_file =
  match read_file deps_file with
  | None -> None
  | Some contents -> (
      match parse_deps_file contents with
      | None -> None
      | Some files
        when not
               (List.exists (fun f -> Filename.basename f = Filename.basename name) files) ->
          (* The dependencies are not those of the program: with comgr's compilation cache on
             (ROCm >= 7.2 by default), clang compiles a preprocessed temporary (".hipi") whose
             dependencies are just itself, or a cache hit compiles nothing at all. *)
          None
      | Some files ->
          (* Drop comgr's ephemeral working copies (the source itself, and hiprtc's built-in
             headers), which are deleted once compilation finishes; keep the first occurrence of
             each remaining file. *)
          let seen = Hashtbl.create 16 in
          Some
            (List.filter
               (fun f ->
                 if Hashtbl.mem seen f || not (Sys.file_exists f) then false
                 else (
                   Hashtbl.add seen f ();
                   true))
               files))

let compile ~track_includes ~hip_src ~name ~options ~with_debug =
  let open Ctypes in
  let deps_file =
    if not track_includes then None
    else
      match Filename.temp_file "hipjit_deps" ".d" with
      | exception Sys_error _ -> None
      | f -> Some f
  in
  let remove_deps_file () =
    match deps_file with None -> () | Some f -> ( try Sys.remove f with Sys_error _ -> ())
  in
  let options =
    match deps_file with
    | None -> options
    | Some f ->
        (* Clang's cc1 dependency-file options, forwarded through comgr. [-sys-header-deps] is
           needed: the HIP headers, and anything reached through [-isystem], count as system
           headers. *)
        options
        @ [
            "-Xclang"; "-dependency-file"; "-Xclang"; f; "-Xclang"; "-MT"; "-Xclang"; deps_target;
            "-Xclang"; "-sys-header-deps";
          ]
  in
  let prog = allocate_n hiprtc_program ~count:1 in
  (* Unlike NVRTC, hiprtc ships its own built-in HIP headers (hiprtc-builtins), so no include path
     needs to be prepended to the options. *)
  let options = Array.of_list options in
  let status =
    Hiprtc_funs.hiprtc_create_program prog hip_src name 0 (from_voidp string null)
      (from_voidp string null)
  in
  if status <> HIPRTC_SUCCESS then (
    remove_deps_file ();
    raise @@ Hiprtc_error { status; message = "hiprtc_create_program " ^ name });
  let num_options = Array.length options in
  let get_c_options options =
    (* Keep string arrays alive to prevent GC during the hiprtc call. *)
    let string_arrays = Array.map (fun v -> CArray.of_string v) options in
    let c_options = CArray.make (ptr char) num_options in
    Array.iteri (fun i arr -> CArray.start arr |> CArray.set c_options i) string_arrays;
    (c_options, string_arrays)
  in
  let c_options, string_arrays_keep_alive = get_c_options options in
  let status = Hiprtc_funs.hiprtc_compile_program !@prog num_options @@ CArray.start c_options in
  ignore (Sys.opaque_identity string_arrays_keep_alive);
  let log_msg log = Option.value log ~default:"no compilation log" in
  let error prefix status log =
    ignore @@ Hiprtc_funs.hiprtc_destroy_program prog;
    remove_deps_file ();
    raise @@ Hiprtc_error { status; message = prefix ^ " " ^ name ^ ": " ^ log_msg log }
  in
  let log =
    if status = HIPRTC_SUCCESS && not with_debug then None
    else
      let log_size = allocate size_t Unsigned.Size_t.zero in
      let status = Hiprtc_funs.hiprtc_get_program_log_size !@prog log_size in
      if status <> HIPRTC_SUCCESS then None
      else
        let count = Unsigned.Size_t.to_int !@log_size in
        if count <= 1 then None
        else
          let log = allocate_n char ~count in
          let status = Hiprtc_funs.hiprtc_get_program_log !@prog log in
          if status = HIPRTC_SUCCESS then Some (string_from_ptr log ~length:(count - 1)) else None
  in
  if status <> HIPRTC_SUCCESS then error "hiprtc_compile_program" status log;
  let code_size = allocate size_t Unsigned.Size_t.zero in
  let status = Hiprtc_funs.hiprtc_get_code_size !@prog code_size in
  if status <> HIPRTC_SUCCESS then error "hiprtc_get_code_size" status log;
  let count = Unsigned.Size_t.to_int !@code_size in
  let code = allocate_n char ~count in
  let status = Hiprtc_funs.hiprtc_get_code !@prog code in
  if status <> HIPRTC_SUCCESS then error "hiprtc_get_code" status log;
  ignore @@ Hiprtc_funs.hiprtc_destroy_program prog;
  let included_files = Option.bind deps_file (read_included_files ~name) in
  remove_deps_file ();
  { log; code; code_length = count; included_files }

let compile_to_code ~hip_src ~name ~options ~with_debug =
  compile ~track_includes:false ~hip_src ~name ~options ~with_debug

let compile_to_code_with_includes ~hip_src ~name ~options ~with_debug =
  compile ~track_includes:true ~hip_src ~name ~options ~with_debug

let string_from_code prog = Ctypes.string_from_ptr prog.code ~length:prog.code_length
let compilation_log prog = prog.log
let included_files prog = prog.included_files
