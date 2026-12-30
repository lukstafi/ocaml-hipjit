external dl_open : string -> bool -> nativeint = "hipjit_dl_open"
external dl_sym : nativeint -> string -> nativeint = "hipjit_dl_sym"

let build_hip_path = Build_config.hip_path

exception
  Library_not_found of {
    library : string;
    built_against : string;
    attempts : (string * string) list;
  }

let () =
  Printexc.register_printer (function
    | Library_not_found { library; built_against; attempts } ->
        let buf = Buffer.create 256 in
        Printf.bprintf buf "hipjit: cannot load %s (hipjit was built against HIP %s from %s)."
          library built_against build_hip_path;
        if attempts <> [] then Buffer.add_string buf " Tried:";
        List.iter (fun (where, why) -> Printf.bprintf buf "\n  %s: %s" where why) attempts;
        Printf.bprintf buf
          "\n\
           Set HIP_PATH to a HIP SDK of major version %s, or after changing the SDK rebuild \
           hipjit against it (opam reinstall conf-hip-config)."
          (List.hd (String.split_on_char '.' built_against));
        Some (Buffer.contents buf)
    | _ -> None)

type spec = {
  library : string;
  version : int * int;
  file : string;
  compatible : string -> int option;
  symbol : string -> string;
  system_first : bool;
  preload : string -> bool;
}

type loaded = { handle : nativeint; from : string }
type t = { spec : spec; state : loaded option Atomic.t; lock : Mutex.t }

let make spec = { spec; state = Atomic.make None; lock = Mutex.create () }
let is_dir d = try Sys.is_directory d with Sys_error _ -> false

let getenv_nonempty v =
  match Sys.getenv_opt v with Some s when String.trim s <> "" -> Some s | _ -> None

(* Version-named subdirectories of [parent], newest first. *)
let version_dirs parent =
  let version name =
    try Some (List.map int_of_string (String.split_on_char '.' name)) with Failure _ -> None
  in
  match Sys.readdir parent with
  | exception Sys_error _ -> []
  | names ->
      Array.to_list names
      |> List.filter_map (fun n ->
             match version n with
             | Some v when is_dir (Filename.concat parent n) -> Some (v, Filename.concat parent n)
             | _ -> None)
      |> List.sort (fun (a, _) (b, _) -> compare b a)
      |> List.map snd

(* [dirs] made absolute (loading with the library's directory searched first takes an absolute
   path), in order, duplicates removed. *)
let absolute_unique dirs =
  let key d =
    let d = if Sys.win32 then String.lowercase_ascii d else d in
    String.map (function '\\' -> '/' | c -> c) d
  in
  let seen = Hashtbl.create 8 in
  List.filter_map
    (fun d ->
      let d = if Filename.is_relative d then Filename.concat (Sys.getcwd ()) d else d in
      let k = key d in
      if Hashtbl.mem seen k then None
      else (
        Hashtbl.add seen k ();
        Some d))
    dirs

(* The SDK directories to search, in order. *)
let sdk_dirs () =
  let prefixes = List.filter_map Fun.id [ getenv_nonempty "HIP_PATH"; Some build_hip_path ] in
  let dirs =
    if Sys.win32 then
      List.map (fun p -> Filename.concat p "bin") prefixes
      @
      let program_files =
        Option.value ~default:"C:\\Program Files" (getenv_nonempty "ProgramFiles")
      in
      List.map
        (fun d -> Filename.concat d "bin")
        (version_dirs (Filename.concat (Filename.concat program_files "AMD") "ROCm"))
    else List.concat_map (fun p -> [ Filename.concat p "lib"; Filename.concat p "lib64" ]) prefixes
  in
  absolute_unique dirs

(* Candidate files for [spec] in [dir]: the exact file name, and the compatible ones in the order
   to try them. *)
let in_dir spec dir =
  match Sys.readdir dir with
  | exception Sys_error _ -> ([], [])
  | names ->
      (* Windows file names are case-insensitive. *)
      let norm n = if Sys.win32 then String.lowercase_ascii n else n in
      let file = norm spec.file in
      let names = Array.to_list names in
      let exact = List.filter (fun n -> norm n = file) names in
      let others =
        List.filter_map
          (fun n ->
            if norm n = file then None
            else Option.map (fun rank -> (rank, n)) (spec.compatible (String.lowercase_ascii n)))
          names
        |> List.sort (fun (a, _) (b, _) -> compare b a)
        |> List.map snd
      in
      (List.map (Filename.concat dir) exact, List.map (Filename.concat dir) others)

let preload_next_to spec dir =
  match Sys.readdir dir with
  | exception Sys_error _ -> ()
  | names ->
      Array.iter
        (fun n ->
          if spec.preload (String.lowercase_ascii n) then
            try ignore (dl_open (Filename.concat dir n) true) with Failure _ -> ())
        names

let load spec =
  let attempts = ref [] in
  let attempt ~from_dir file =
    match dl_open file from_dir with
    | handle -> Some { handle; from = file }
    | exception Failure why ->
        attempts := (file, why) :: !attempts;
        None
  in
  (* The system's search for the exact file name; on Windows, where the name carries a minor
     version, then the compatible files in the PATH directories (the system's search for a bare
     name cannot match a pattern). *)
  let system () =
    match attempt ~from_dir:false spec.file with
    | Some _ as found -> found
    | None when not Sys.win32 -> None
    | None ->
        let path_dirs =
          match getenv_nonempty "PATH" with
          | None -> []
          | Some p -> List.filter (fun d -> d <> "") (String.split_on_char ';' p)
        in
        List.fold_left
          (fun found dir ->
            match found with
            | Some _ -> found
            | None ->
                let found =
                  List.fold_left
                    (fun found file ->
                      match found with Some _ -> found | None -> attempt ~from_dir:true file)
                    None (snd (in_dir spec dir))
                in
                if found <> None then preload_next_to spec dir;
                found)
          None
          (List.filter is_dir (absolute_unique path_dirs))
  in
  let dirs () =
    List.fold_left
      (fun found dir ->
        match found with
        | Some _ -> found
        | None when not (is_dir dir) -> None
        | None -> (
            match (fun (exact, others) -> exact @ others) (in_dir spec dir) with
            | [] ->
                attempts := (dir, "no " ^ spec.file ^ " or compatible library") :: !attempts;
                None
            | files ->
                let found =
                  List.fold_left
                    (fun found file ->
                      match found with Some _ -> found | None -> attempt ~from_dir:true file)
                    None files
                in
                if found <> None then preload_next_to spec dir;
                found))
      None (sdk_dirs ())
  in
  let ( |? ) a b = match a () with Some _ as r -> r | None -> b () in
  let result = if spec.system_first then system |? dirs else dirs |? system in
  match result with
  | Some loaded -> loaded
  | None ->
      let major, minor = spec.version in
      raise
        (Library_not_found
           {
             library = spec.library;
             built_against = Printf.sprintf "%d.%d" major minor;
             attempts = List.rev !attempts;
           })

let get t =
  match Atomic.get t.state with
  | Some loaded -> loaded
  | None ->
      Mutex.lock t.lock;
      Fun.protect ~finally:(fun () -> Mutex.unlock t.lock) @@ fun () ->
      (match Atomic.get t.state with
      | Some loaded -> loaded
      | None ->
          let loaded = load t.spec in
          Atomic.set t.state (Some loaded);
          loaded)

let handle t = (get t).handle
let available t = match get t with _ -> true | exception _ -> false
let loaded_from t = Option.map (fun l -> l.from) (Atomic.get t.state)

let missing_symbols t names =
  let loaded = get t in
  List.filter (fun name -> dl_sym loaded.handle (t.spec.symbol name) = 0n) names

let symbol_address t name =
  let loaded = get t in
  let symbol = t.spec.symbol name in
  let addr = dl_sym loaded.handle symbol in
  if addr = 0n then
    failwith
      (Printf.sprintf "hipjit: %s (%s) does not export %s" t.spec.library loaded.from symbol);
  addr

module Foreign (L : sig
  val library : t
end) =
struct
  type 'a fn = 'a Ctypes.fn
  type 'a return = 'a

  let ( @-> ) = Ctypes.( @-> )
  let returning = Ctypes.returning

  type 'a result = 'a

  let foreign name fn =
    let resolved = Atomic.make None in
    let resolve () =
      match Atomic.get resolved with
      | Some f -> f
      | None ->
          let addr = symbol_address L.library name in
          let f =
            Ctypes.coerce (Ctypes.ptr Ctypes.void)
              (Foreign.funptr ~name ~runtime_lock:true fn)
              (Ctypes.ptr_of_raw_address addr)
          in
          Atomic.set resolved (Some f);
          f
    in
    fun x -> resolve () x

  let foreign_value name _typ =
    invalid_arg ("Hipjit_loader.Foreign.foreign_value: not supported (" ^ name ^ ")")
end
