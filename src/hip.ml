module Hip = Hip_ffi.C.Functions
open Hip_ffi.Bindings_types
open Sexplib0.Sexp_conv

type result = hip_result

let sexp_of_result = sexp_of_hip_result

exception Hip_error of { status : result; message : string }
exception Use_after_free of { func : string; arg : string }

let hip_error_printer = function
  | Hip_error { status; message } ->
      ignore @@ Format.flush_str_formatter ();
      Format.fprintf Format.str_formatter "%s:@ %a" message Sexplib0.Sexp.pp_hum
        (sexp_of_result status);
      Some (Format.flush_str_formatter ())
  | Use_after_free { func; arg } -> Some (func ^ ": " ^ arg ^ " is already freed")
  | _ -> None

let () = Printexc.register_printer hip_error_printer
let is_success = function HIP_SUCCESS -> true | _ -> false

(* The hook does not hear of these two: it can call them on the status it is given, and would then
   run itself without end. *)
let error_name status = Hip.hip_get_error_name status
let error_string status = Hip.hip_get_error_string status

let hip_call_hook : (message:string -> status:result -> unit) option ref = ref None

let check message status =
  (match !hip_call_hook with None -> () | Some callback -> callback ~message ~status);
  if status <> HIP_SUCCESS then raise @@ Hip_error { status; message }

exception Library_not_found = Hipjit_loader.Library_not_found

let library_available () = Hipjit_loader.available Hip_ffi.C.library

let check_freed ~func args =
  List.iter (fun (arg, freed) -> if Atomic.get freed then raise @@ Use_after_free { func; arg }) args

let quietly cleanup value = try cleanup value with _ -> ()

let rec prepend list item =
  let old = Atomic.get list in
  if not (Atomic.compare_and_set list old (item :: old)) then prepend list item

(* The captures that [Graph.begin_capture] started and that have not ended, on any thread and in any
   mode, plus the attempts to start one that HIP has not answered. Captures started by other code are
   unknown here. *)
let open_captures = Atomic.make 0

(* The releases that wait for [open_captures] to reach zero, latest first. *)
let held_releases = Atomic.make []

let run_held_releases () =
  List.iter (fun release -> release ()) @@ List.rev @@ Atomic.exchange held_releases []

let retire_captures count =
  if count > 0 && Atomic.fetch_and_add open_captures (-count) = count then run_held_releases ()

(* A finalizer's release. A driver or hook exception escaping it would surface at an unrelated
   allocation.

   During a capture HIP refuses to unload a module, free memory or synchronize a stream, which can
   also invalidate the capture, and a finalizer has no second attempt, so the release waits. It waits
   for captures of every mode and thread: whichever thread is capturing on the device, in whichever
   mode, ROCm 7.1 refuses [hipFreeAsync] on another stream, crashes in it on the default stream, and
   records it into the graph on the capturing stream.

   [cleanup] can run on another thread than the one that collected [value], with another current
   device and context stack, so it must depend on neither. *)
let rec finalize cleanup value =
  if Atomic.get open_captures = 0 then quietly cleanup value
  else (
    prepend held_releases (fun () -> finalize cleanup value);
    (* The last capture can have ended on another thread before this release was in the list. *)
    if Atomic.get open_captures = 0 then run_held_releases ())

(* Finishes a constructor after its driver call: runs the call's hook, then [own], which wraps the
   handle and registers its finalizer. Until [own] returns nobody else can release what the driver
   created, so any exception before that releases it here, and still reaches the caller when
   [release] fails or its hook raises too. After a refusal there is nothing to release.

   [own] also keeps what it captures alive through [release]: the hook can drop the last other
   reference to the resources that a graph uses. *)
let own_created message status ~release own =
  try
    check message status;
    own ()
  with exn ->
    let bt = Printexc.get_raw_backtrace () in
    if is_success status then quietly release ();
    ignore (Sys.opaque_identity own : unit -> _);
    Printexc.raise_with_backtrace exn bt

let init ?(flags = 0) () = check "hip_init" @@ Hip.hip_init @@ Unsigned.UInt.of_int flags

let driver_get_version () =
  let open Ctypes in
  let version = allocate int 0 in
  check "hip_driver_get_version" @@ Hip.hip_driver_get_version version;
  !@version

let runtime_get_version () =
  let open Ctypes in
  let version = allocate int 0 in
  check "hip_runtime_get_version" @@ Hip.hip_runtime_get_version version;
  !@version

type memptr = Unsigned.uint64

let string_of_memptr ptr = Unsigned.UInt64.to_hexstring ptr
let sexp_of_memptr ptr = Sexplib0.Sexp.Atom (string_of_memptr ptr)

(* On the AMD platform [hipDeviceptr_t] is [void*]; we keep an integer representation for pointer
   arithmetic (offsets) and hashing, converting at the FFI boundary. *)
let voidp_of_memptr ptr =
  Ctypes.ptr_of_raw_address @@ Int64.to_nativeint @@ Unsigned.UInt64.to_int64 ptr

let memptr_of_voidp voidp =
  Unsigned.UInt64.of_int64 @@ Int64.of_nativeint @@ Ctypes.raw_address_of_ptr voidp

type atomic_bool = bool Atomic.t

let sexp_of_atomic_bool flag = sexp_of_bool @@ Atomic.get flag

type deviceptr = Deviceptr of { ptr : memptr; freed : atomic_bool }

let sexp_of_deviceptr (Deviceptr { ptr; freed }) =
  Sexplib0.Sexp.List
    [
      Sexplib0.Sexp.Atom "Deviceptr";
      sexp_of_memptr ptr;
      Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "freed"; sexp_of_atomic_bool freed ];
    ]

let string_from_carray arr =
  let len = Ctypes.CArray.length arr in
  let b = Buffer.create 64 in
  (try
     for i = 0 to len - 1 do
       let c = Ctypes.CArray.get arr i in
       if Char.equal c '\000' then raise Exit else Buffer.add_char b c
     done
   with Exit -> ());
  Buffer.contents b

module Device = struct
  type t = hip_device

  let sexp_of_t = sexp_of_hip_device

  let get_count () =
    let open Ctypes in
    let count = allocate int 0 in
    check "hip_get_device_count" @@ Hip.hip_get_device_count count;
    !@count

  let get ~ordinal =
    let open Ctypes in
    let device = allocate Hip_ffi.Types_generated.hip_device (Hip_device 0) in
    check "hip_device_get" @@ Hip.hip_device_get device ordinal;
    !@device

  let get_ordinal (Hip_device ordinal) = ordinal

  let primary_ctx_release device =
    check "hip_device_primary_ctx_release" @@ Hip.hip_device_primary_ctx_release device

  let primary_ctx_reset device =
    check "hip_device_primary_ctx_reset" @@ Hip.hip_device_primary_ctx_reset device

  let get_free_and_total_mem () =
    let open Ctypes in
    let free = allocate size_t Unsigned.Size_t.zero in
    let total = allocate size_t Unsigned.Size_t.zero in
    check "hip_mem_get_info" @@ Hip.hip_mem_get_info free total;
    (Unsigned.Size_t.to_int !@free, Unsigned.Size_t.to_int !@total)

  let total_mem device =
    let open Ctypes in
    let total = allocate size_t Unsigned.Size_t.zero in
    check "hip_device_total_mem" @@ Hip.hip_device_total_mem total device;
    Unsigned.Size_t.to_int !@total

  let set_current (Hip_device ordinal) = check "hip_set_device" @@ Hip.hip_set_device ordinal

  let get_current () =
    let open Ctypes in
    let ordinal = allocate int 0 in
    check "hip_get_device" @@ Hip.hip_get_device ordinal;
    Hip_device !@ordinal

  let can_access_peer ~dst:(Hip_device dst) ~src:(Hip_device src) =
    let open Ctypes in
    let can = allocate int 0 in
    check "hip_device_can_access_peer" @@ Hip.hip_device_can_access_peer can dst src;
    !@can <> 0

  (* Enables the current device to access memory of [peer]. *)
  let enable_peer_access ?(flags = 0) (Hip_device peer) =
    check "hip_device_enable_peer_access"
    @@ Hip.hip_device_enable_peer_access peer (Unsigned.UInt.of_int flags)

  let disable_peer_access (Hip_device peer) =
    check "hip_device_disable_peer_access" @@ Hip.hip_device_disable_peer_access peer

  type attributes = {
    name : string;
    gcn_arch_name : string;
    total_global_mem : int;
    shared_mem_per_block : int;
    regs_per_block : int;
    warp_size : int;
    max_threads_per_block : int;
    max_threads_dim : int * int * int;
    max_grid_size : int * int * int;
    clock_rate : int;
    total_const_mem : int;
    compute_capability_major : int;
    compute_capability_minor : int;
    multiprocessor_count : int;
    integrated : bool;
    can_map_host_memory : bool;
    compute_mode : int;
    concurrent_kernels : bool;
    pci_bus_id : int;
    pci_device_id : int;
    pci_domain_id : int;
    async_engine_count : int;
    unified_addressing : bool;
    memory_clock_rate : int;
    memory_bus_width : int;
    l2_cache_size : int;
    max_threads_per_multiprocessor : int;
    shared_mem_per_multiprocessor : int;
    managed_memory : bool;
    is_multi_gpu_board : bool;
    host_native_atomic_supported : bool;
    pageable_memory_access : bool;
    concurrent_managed_access : bool;
    cooperative_launch : bool;
    cooperative_multi_device_launch : bool;
    memory_pools_supported : bool;
    max_shared_memory_per_multiprocessor : int;
    clock_instruction_rate : int;
    is_large_bar : bool;
    asic_revision : int;
  }

  let sexp_of_attributes a =
    let open Sexplib0.Sexp in
    let entry name sexp = List [ Atom name; sexp ] in
    let int_entry name i = entry name (Atom (Int.to_string i)) in
    let bool_entry name b = entry name (sexp_of_bool b) in
    let triple_entry name (x, y, z) =
      entry name
        (List [ Atom (Int.to_string x); Atom (Int.to_string y); Atom (Int.to_string z) ])
    in
    List
      [
        entry "name" (Atom a.name);
        entry "gcn_arch_name" (Atom a.gcn_arch_name);
        int_entry "total_global_mem" a.total_global_mem;
        int_entry "shared_mem_per_block" a.shared_mem_per_block;
        int_entry "regs_per_block" a.regs_per_block;
        int_entry "warp_size" a.warp_size;
        int_entry "max_threads_per_block" a.max_threads_per_block;
        triple_entry "max_threads_dim" a.max_threads_dim;
        triple_entry "max_grid_size" a.max_grid_size;
        int_entry "clock_rate" a.clock_rate;
        int_entry "total_const_mem" a.total_const_mem;
        int_entry "compute_capability_major" a.compute_capability_major;
        int_entry "compute_capability_minor" a.compute_capability_minor;
        int_entry "multiprocessor_count" a.multiprocessor_count;
        bool_entry "integrated" a.integrated;
        bool_entry "can_map_host_memory" a.can_map_host_memory;
        int_entry "compute_mode" a.compute_mode;
        bool_entry "concurrent_kernels" a.concurrent_kernels;
        int_entry "pci_bus_id" a.pci_bus_id;
        int_entry "pci_device_id" a.pci_device_id;
        int_entry "pci_domain_id" a.pci_domain_id;
        int_entry "async_engine_count" a.async_engine_count;
        bool_entry "unified_addressing" a.unified_addressing;
        int_entry "memory_clock_rate" a.memory_clock_rate;
        int_entry "memory_bus_width" a.memory_bus_width;
        int_entry "l2_cache_size" a.l2_cache_size;
        int_entry "max_threads_per_multiprocessor" a.max_threads_per_multiprocessor;
        int_entry "shared_mem_per_multiprocessor" a.shared_mem_per_multiprocessor;
        bool_entry "managed_memory" a.managed_memory;
        bool_entry "is_multi_gpu_board" a.is_multi_gpu_board;
        bool_entry "host_native_atomic_supported" a.host_native_atomic_supported;
        bool_entry "pageable_memory_access" a.pageable_memory_access;
        bool_entry "concurrent_managed_access" a.concurrent_managed_access;
        bool_entry "cooperative_launch" a.cooperative_launch;
        bool_entry "cooperative_multi_device_launch" a.cooperative_multi_device_launch;
        bool_entry "memory_pools_supported" a.memory_pools_supported;
        int_entry "max_shared_memory_per_multiprocessor" a.max_shared_memory_per_multiprocessor;
        int_entry "clock_instruction_rate" a.clock_instruction_rate;
        bool_entry "is_large_bar" a.is_large_bar;
        int_entry "asic_revision" a.asic_revision;
      ]

  let get_attributes (Hip_device ordinal) =
    let open Ctypes in
    let module E = Hip_ffi.Types_generated in
    let props = make E.hip_device_prop in
    check "hip_get_device_properties" @@ Hip.hip_get_device_properties (addr props) ordinal;
    let geti field = getf props field in
    let getb field = getf props field <> 0 in
    let getsz field = Unsigned.Size_t.to_int @@ getf props field in
    let get3 field =
      let arr = getf props field in
      (CArray.get arr 0, CArray.get arr 1, CArray.get arr 2)
    in
    {
      name = string_from_carray (getf props E.prop_name);
      gcn_arch_name = string_from_carray (getf props E.prop_gcn_arch_name);
      total_global_mem = getsz E.prop_total_global_mem;
      shared_mem_per_block = getsz E.prop_shared_mem_per_block;
      regs_per_block = geti E.prop_regs_per_block;
      warp_size = geti E.prop_warp_size;
      max_threads_per_block = geti E.prop_max_threads_per_block;
      max_threads_dim = get3 E.prop_max_threads_dim;
      max_grid_size = get3 E.prop_max_grid_size;
      clock_rate = geti E.prop_clock_rate;
      total_const_mem = getsz E.prop_total_const_mem;
      compute_capability_major = geti E.prop_major;
      compute_capability_minor = geti E.prop_minor;
      multiprocessor_count = geti E.prop_multi_processor_count;
      integrated = getb E.prop_integrated;
      can_map_host_memory = getb E.prop_can_map_host_memory;
      compute_mode = geti E.prop_compute_mode;
      concurrent_kernels = getb E.prop_concurrent_kernels;
      pci_bus_id = geti E.prop_pci_bus_id;
      pci_device_id = geti E.prop_pci_device_id;
      pci_domain_id = geti E.prop_pci_domain_id;
      async_engine_count = geti E.prop_async_engine_count;
      unified_addressing = getb E.prop_unified_addressing;
      memory_clock_rate = geti E.prop_memory_clock_rate;
      memory_bus_width = geti E.prop_memory_bus_width;
      l2_cache_size = geti E.prop_l2_cache_size;
      max_threads_per_multiprocessor = geti E.prop_max_threads_per_multi_processor;
      shared_mem_per_multiprocessor = getsz E.prop_shared_mem_per_multiprocessor;
      managed_memory = getb E.prop_managed_memory;
      is_multi_gpu_board = getb E.prop_is_multi_gpu_board;
      host_native_atomic_supported = getb E.prop_host_native_atomic_supported;
      pageable_memory_access = getb E.prop_pageable_memory_access;
      concurrent_managed_access = getb E.prop_concurrent_managed_access;
      cooperative_launch = getb E.prop_cooperative_launch;
      cooperative_multi_device_launch = getb E.prop_cooperative_multi_device_launch;
      memory_pools_supported = getb E.prop_memory_pools_supported;
      max_shared_memory_per_multiprocessor =
        getsz E.prop_max_shared_memory_per_multi_processor;
      clock_instruction_rate = geti E.prop_clock_instruction_rate;
      is_large_bar = getb E.prop_is_large_bar;
      asic_revision = geti E.prop_asic_revision;
    }
end

module Provenance = struct
  external all_loaded_libraries : unit -> string list = "hipjit_loaded_modules"
  external windows_display_drivers : unit -> string list = "hipjit_windows_display_drivers"

  type library = { component : string; path : string }

  let sexp_of_library { component; path } =
    Sexplib0.Sexp.List
      [
        Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "component"; Sexplib0.Sexp.Atom component ];
        Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "path"; Sexplib0.Sexp.Atom path ];
      ]

  (* Basename prefixes (lowercased, without a leading "lib") of the shared objects that make up the
     HIP stack, in matching order: a more specific prefix must precede a prefix of it. *)
  let components =
    [
      ("amdhip64", "amdhip64");
      ("hiprtc-builtins", "hiprtc-builtins");
      ("hiprtc", "hiprtc");
      ("amd_comgr", "amd_comgr");
      ("llvm", "llvm");
      ("clang-cpp", "clang-cpp");
      ("hsa-runtime64", "hsa-runtime64");
      ("hsakmt", "hsakmt");
      ("drm_amdgpu", "drm_amdgpu");
      ("rocprofiler-register", "rocprofiler-register");
    ]

  let starts_with ~prefix s =
    String.length s >= String.length prefix && String.sub s 0 (String.length prefix) = prefix

  let component_of_path path =
    let base = String.lowercase_ascii (Filename.basename path) in
    let base =
      if starts_with ~prefix:"lib" base then String.sub base 3 (String.length base - 3) else base
    in
    List.find_map
      (fun (prefix, component) ->
        if starts_with ~prefix base then
          (* Require a separator after the prefix, so e.g. "llvm" does not match "llvmfoo". *)
          let n = String.length prefix in
          if String.length base = n then Some component
          else match base.[n] with '.' | '-' | '_' | '0' .. '9' -> Some component | _ -> None
        else None)
      components

  let loaded_libraries () =
    ignore (Hipjit_loader.available Hip_ffi.C.library : bool);
    ignore (Hipjit_loader.available Hiprtc_ffi.C.library : bool);
    let seen = Hashtbl.create 16 in
    List.rev (all_loaded_libraries ())
    |> List.filter_map (fun path ->
           match component_of_path path with
           | Some component when not (Hashtbl.mem seen path) ->
               Hashtbl.add seen path ();
               Some { component; path }
           | _ -> None)
    |> List.sort (fun a b -> compare (a.component, a.path) (b.component, b.path))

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

  let read_trimmed file =
    match read_file file with
    | None -> None
    | Some s -> ( match String.trim s with "" -> None | s -> Some s)

  let entry key file = Option.map (fun v -> (key, v)) (read_trimmed file)

  let driver () =
    if Sys.win32 then
      let rec group acc = function
        | value :: field :: subkey :: rest ->
            group (("display/" ^ subkey ^ "/" ^ field, value) :: acc) rest
        | _ -> acc
      in
      (* The stub returns triples in reverse order: value, field, subkey. *)
      List.sort compare (group [] (windows_display_drivers ()))
    else
      List.filter_map Fun.id
        [
          entry "kernel_release" "/proc/sys/kernel/osrelease";
          entry "kernel_version" "/proc/sys/kernel/version";
          entry "amdgpu_version" "/sys/module/amdgpu/version";
          entry "amdgpu_srcversion" "/sys/module/amdgpu/srcversion";
        ]

  let pci_sysfs_dir device =
    match Device.get_attributes device with
    | exception Hip_error _ -> None
    | a ->
        Some
          (Printf.sprintf "/sys/bus/pci/devices/%04x:%02x:%02x.0" a.pci_domain_id a.pci_bus_id
             a.pci_device_id)

  let device_firmware device =
    match if Sys.win32 then None else pci_sysfs_dir device with
    | None -> []
    | Some dir ->
      let fw_dir = Filename.concat dir "fw_version" in
      let fw_entries =
        match Sys.readdir fw_dir with
        | exception Sys_error _ -> []
        | names ->
            Array.sort compare names;
            Array.to_list names
            |> List.filter_map (fun name -> entry ("fw_version/" ^ name) (Filename.concat fw_dir name))
      in
      List.filter_map Fun.id [ entry "vbios_version" (Filename.concat dir "vbios_version") ]
      @ fw_entries
end

let sexp_of_voidp ptr =
  Sexplib0.Sexp.Atom
    ("@" ^ Unsigned.UInt64.to_hexstring @@ Unsigned.UInt64.of_int64 @@ Int64.of_nativeint
   @@ Ctypes.raw_address_of_ptr ptr)

let sexp_of_hip_event (event : hip_event) = sexp_of_voidp @@ Ctypes.to_voidp event

type lifetime = Remember : 'a -> lifetime

type delimited_event = {
  event : hip_event;
  mutable is_released : bool;
  mutable owner : lifetime option;
      (* The stream the event was recorded on, until the event is released: that stream's finalizer
         destroys [event], which must not happen during a HIP call on an event the user kept. *)
}

let sexp_of_delimited_event { event; is_released; owner = _ } =
  Sexplib0.Sexp.List
    [
      Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "event"; sexp_of_hip_event event ];
      Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "is_released"; sexp_of_bool is_released ];
    ]

let destroy_event event = check "hip_event_destroy" @@ Hip.hip_event_destroy event
let sexp_of_hip_stream (hip_stream : hip_stream) = sexp_of_voidp @@ Ctypes.to_voidp hip_stream

(* Who may still pass a stream's handle to HIP: the stream itself until it is destroyed, plus each
   free on it right now, explicit or by a finalizer. The last one out destroys the handle, so nobody
   waits: a finalizer can run inside [Stream.destroy], or on another domain at the same time. *)
type stream_gate = {
  users : int Atomic.t;
  mutable drained : bool;
      (* The stream's work completed before its handle was given up. Written before the stream's
         own exit from [users], so whoever finds no users left reads the final value. *)
  captures : int Atomic.t;
      (* How many of [open_captures] end with the stream: the begins that HIP accepted on it, less
         the ends. A stream that joined another one's capture through an event has none. *)
}

type stream = {
  args_lifetimes : (lifetime list ref[@sexp.opaque]);
  mutable owned_events : delimited_event list;
  stream : hip_stream;
  destroyed : atomic_bool;
  gate : stream_gate;
  mutable capture_baseline : (lifetime list[@sexp.opaque]) option;
      (* The [args_lifetimes] value snapshotted by [Graph.begin_capture]: records consed on since
         then are the operations captured into the graph, and [Graph.end_capture] moves their
         retention onto the graph value (a stream synchronize must not release resources a graph
         replay still needs). *)
  recovering : bool Atomic.t;
      (* [Graph.end_capture] has an empty capture of its own on the stream, which would swallow
         whatever a finalizer submits meanwhile. *)
}

let sexp_of_stream
    {
      args_lifetimes = _;
      owned_events;
      stream;
      destroyed;
      gate = _;
      capture_baseline = _;
      recovering = _;
    } =
  Sexplib0.Sexp.List
    [
      Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "args_lifetimes"; Sexplib0.Sexp.Atom "<opaque>" ];
      Sexplib0.Sexp.List
        [ Sexplib0.Sexp.Atom "owned_events"; sexp_of_list sexp_of_delimited_event owned_events ];
      Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "stream"; sexp_of_hip_stream stream ];
      Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "destroyed"; sexp_of_atomic_bool destroyed ];
    ]

(* Follows a HIP call that is the last use of [value], a stream or a device pointer: otherwise its
   finalizer could destroy the handle or free the memory while the call's arguments are being
   prepared. A live allocation of a stream does not keep the stream (see [Stream.mem_alloc]).

   Every operation on a device pointer ends with this, except for the frees, which mark the pointer
   first and keep it in [Deviceptr.check_free], and [Stream.launch_kernel], which retains its
   arguments for longer. *)
let keep_alive value = ignore (Sys.opaque_identity value)

(* Answers as HIP does for a stream whose capture was invalidated, which this one still is. *)
let check_not_recovering ~func stream =
  if Atomic.get stream.recovering then
    raise @@ Hip_error { status = HIP_ERROR_STREAM_CAPTURE_INVALIDATED; message = func }

(* The handle of a stream that is not destroyed. Every HIP call on behalf of a caller takes the
   handle from here, except a free, which goes through the stream's gate. *)
let live_stream ~func stream =
  check_freed ~func [ ("stream", stream.destroyed) ];
  check_not_recovering ~func stream;
  stream.stream

let query_event event =
  match Hip.hip_event_query event with
  | HIP_SUCCESS ->
      check "hip_event_query" HIP_SUCCESS;
      true
  | HIP_ERROR_NOT_READY ->
      check "hip_event_query" HIP_SUCCESS;
      false
  | error ->
      check "hip_event_query" error;
      false

let release_event event =
  if not event.is_released then (
    (* Claim before the FFI can run a finalizer. Publish a refusal before the hook, which
       can re-enter or raise even on success. *)
    event.is_released <- true;
    match Hip.hip_event_destroy event.event with
    | status ->
        event.is_released <- is_success status;
        if event.is_released then event.owner <- None;
        check "hip_event_destroy" status
    | exception exn ->
        event.is_released <- false;
        raise exn)

(* Unlike CUDA, HIP does not require switching to the event's context before destroying it: the
   runtime tracks the owning device internally. *)
let release_events ~attempt ~synchronized stream =
  let release event =
    if event.is_released then ()
    else if synchronized then release_event event
    else (
      (* Released events count as complete to query and wait. If the stream fence failed,
         establish completion separately, even if the event's own hook then raises. *)
      let complete = ref false in
      attempt (fun () ->
          let status = Hip.hip_event_synchronize event.event in
          complete := is_success status;
          check "hip_event_synchronize" status);
      if !complete then release_event event else Gc.finalise (finalize release_event) event)
  in
  List.iter (fun event -> attempt (fun () -> release event)) stream.owned_events;
  stream.owned_events <- []

let release_stream stream =
  stream.args_lifetimes := [];
  release_events ~attempt:(fun f -> f ()) ~synchronized:true stream

let no_stream =
  {
    args_lifetimes = ref [];
    owned_events = [];
    stream = Ctypes.(coerce (ptr void) hip_stream null);
    destroyed = Atomic.make false;
    gate = { users = Atomic.make 1; drained = false; captures = Atomic.make 0 };
    capture_baseline = None;
    recovering = Atomic.make false;
  }

module Context = struct
  type t = hip_context

  let sexp_of_t (ctx : t) = sexp_of_voidp @@ Ctypes.to_voidp ctx

  type flag =
    | SCHED_AUTO
    | SCHED_SPIN
    | SCHED_YIELD
    | SCHED_BLOCKING_SYNC
    | SCHED_MASK
    | MAP_HOST
    | LMEM_RESIZE_TO_MAX

  let sexp_of_flag = function
    | SCHED_AUTO -> Sexplib0.Sexp.Atom "SCHED_AUTO"
    | SCHED_SPIN -> Sexplib0.Sexp.Atom "SCHED_SPIN"
    | SCHED_YIELD -> Sexplib0.Sexp.Atom "SCHED_YIELD"
    | SCHED_BLOCKING_SYNC -> Sexplib0.Sexp.Atom "SCHED_BLOCKING_SYNC"
    | SCHED_MASK -> Sexplib0.Sexp.Atom "SCHED_MASK"
    | MAP_HOST -> Sexplib0.Sexp.Atom "MAP_HOST"
    | LMEM_RESIZE_TO_MAX -> Sexplib0.Sexp.Atom "LMEM_RESIZE_TO_MAX"

  type flags = flag list

  let sexp_of_flags = sexp_of_list sexp_of_flag

  let uint_of_flag f =
    let open Hip_ffi.Types_generated in
    match f with
    | SCHED_AUTO -> Unsigned.UInt.of_int64 hip_device_schedule_auto
    | SCHED_SPIN -> Unsigned.UInt.of_int64 hip_device_schedule_spin
    | SCHED_YIELD -> Unsigned.UInt.of_int64 hip_device_schedule_yield
    | SCHED_BLOCKING_SYNC -> Unsigned.UInt.of_int64 hip_device_schedule_blocking_sync
    | SCHED_MASK -> Unsigned.UInt.of_int64 hip_device_schedule_mask
    | MAP_HOST -> Unsigned.UInt.of_int64 hip_device_map_host
    | LMEM_RESIZE_TO_MAX -> Unsigned.UInt.of_int64 hip_device_lmem_resize_to_max

  let destroy ctx = check "hip_ctx_destroy" @@ Hip.hip_ctx_destroy ctx

  let create (flags : flags) device =
    let open Ctypes in
    let ctx = allocate_n hip_context ~count:1 in
    let open Unsigned.UInt in
    let flags = List.fold_left (fun flags flag -> Infix.(flags lor uint_of_flag flag)) zero flags in
    let status = Hip.hip_ctx_create ctx flags device in
    own_created "hip_ctx_create" status
      ~release:(fun () -> destroy !@ctx)
      (fun () ->
        let ctx = !@ctx in
        (* Not held during a capture: HIP allows it then, and it can pop the context stack of the
           thread that runs it. *)
        Stdlib.Gc.finalise (quietly destroy) ctx;
        ctx)

  let get_device () =
    let open Ctypes in
    let device = allocate Hip_ffi.Types_generated.hip_device (Hip_device 0) in
    check "hip_ctx_get_device" @@ Hip.hip_ctx_get_device device;
    !@device

  let pop_current () =
    let open Ctypes in
    let ctx = allocate_n hip_context ~count:1 in
    check "hip_ctx_pop_current" @@ Hip.hip_ctx_pop_current ctx;
    !@ctx

  let get_current () =
    let open Ctypes in
    let ctx = allocate_n hip_context ~count:1 in
    check "hip_ctx_get_current" @@ Hip.hip_ctx_get_current ctx;
    !@ctx

  let push_current ctx = check "hip_ctx_push_current" @@ Hip.hip_ctx_push_current ctx
  let set_current ctx = check "hip_ctx_set_current" @@ Hip.hip_ctx_set_current ctx

  let get_primary device =
    let open Ctypes in
    let ctx = allocate_n hip_context ~count:1 in
    let status = Hip.hip_device_primary_ctx_retain ctx device in
    own_created "hip_device_primary_ctx_retain" status
      ~release:(fun () -> Device.primary_ctx_release device)
      (fun () ->
        let ctx = !@ctx in
        Stdlib.Gc.finalise (quietly (fun _ -> Device.primary_ctx_release device)) ctx;
        ctx)

  (* Synchronizes the current device (HIP deprecates [hipCtxSynchronize]; for primary-context usage
     the semantics coincide). *)
  let synchronize () =
    check "hip_device_synchronize" @@ Hip.hip_device_synchronize ();
    release_stream no_stream

  type limit = STACK_SIZE | PRINTF_FIFO_SIZE | MALLOC_HEAP_SIZE

  let sexp_of_limit = function
    | STACK_SIZE -> Sexplib0.Sexp.Atom "STACK_SIZE"
    | PRINTF_FIFO_SIZE -> Sexplib0.Sexp.Atom "PRINTF_FIFO_SIZE"
    | MALLOC_HEAP_SIZE -> Sexplib0.Sexp.Atom "MALLOC_HEAP_SIZE"

  let hip_of_limit = function
    | STACK_SIZE -> HIP_LIMIT_STACK_SIZE
    | PRINTF_FIFO_SIZE -> HIP_LIMIT_PRINTF_FIFO_SIZE
    | MALLOC_HEAP_SIZE -> HIP_LIMIT_MALLOC_HEAP_SIZE

  (* Note: HIP limits are scoped to the current device rather than a context. *)
  let set_limit limit value =
    check "hip_device_set_limit"
    @@ Hip.hip_device_set_limit (hip_of_limit limit)
    @@ Unsigned.Size_t.of_int value

  let get_limit limit =
    let open Ctypes in
    let value = allocate size_t Unsigned.Size_t.zero in
    check "hip_device_get_limit" @@ Hip.hip_device_get_limit value (hip_of_limit limit);
    Unsigned.Size_t.to_int !@value
end

let bigarray_start_not_managed arr = Ctypes_bigarray.unsafe_address arr

let get_ptr_not_managed ~reftyp arr =
  (* Work around because Ctypes.bigarray_start doesn't support half precision. *)
  Ctypes_static.CPointer (Ctypes_memory.make_unmanaged ~reftyp @@ bigarray_start_not_managed arr)

(* Advance a device pointer by a byte [offset] for use at a single copy operation. For a zero
   [offset] the original [Deviceptr.t] is returned unchanged, so its finalizer-bearing block stays
   reachable through the copy. For a non-zero [offset] the result shares the original allocation's
   [freed] flag -- so [check_freed] still observes frees -- but carries no finalizer and is never
   returned to callers: the offset is applied at the copy and does not escape as a public,
   separately-freeable [Deviceptr.t]. Callers must keep the original value alive across the HIP
   call; the [memcpy_*_impl] helpers do so via [Sys.opaque_identity]. *)
let offset_deviceptr dp offset =
  if offset = 0 then dp
  else
    let (Deviceptr { ptr; freed }) = dp in
    Deviceptr { ptr = Unsigned.UInt64.add ptr (Unsigned.UInt64.of_int offset); freed }

(* [memcpy] must make the driver call before it returns, not when it is given a further argument:
   what the copy uses is kept alive only until then. *)
let memcpy_H_to_D_impl ?host_offset ?length ?(dst_offset = 0) ~dst ~src memcpy =
  let full_size = Bigarray.Genarray.size_in_bytes src in
  let elem_bytes = Bigarray.kind_size_in_bytes @@ Bigarray.Genarray.kind src in
  let size_in_bytes =
    match (host_offset, length) with
    (* When the size is derived from the full bigarray, a non-zero device [dst_offset] reduces it
       so the copy does not write past the end of a same-sized device allocation. *)
    | None, None -> full_size - dst_offset
    | Some _, None -> invalid_arg "Hipjit.memcpy_H_to_D: providing offset requires providing length"
    | _, Some length -> elem_bytes * length
  in
  let open Ctypes in
  let host =
    match host_offset with
    | None -> get_ptr_not_managed ~reftyp:void src
    | Some offset ->
        let host = get_ptr_not_managed ~reftyp:uint8_t src in
        coerce (ptr uint8_t) (ptr void) @@ (host +@ (offset * elem_bytes))
  in
  let () = memcpy ~dst:(offset_deviceptr dst dst_offset) ~src:host ~size_in_bytes in
  (* Keep the owning [dst] reachable across the driver call: a non-zero [dst_offset] hands the
     callback a finalizer-less wrapper that shares only [dst]'s [freed] flag, so without this the
     GC could finalize and [hipFree] the original allocation before the call returns. *)
  ignore (Sys.opaque_identity dst : deviceptr);
  (* [host] is a bare address, which does not keep the bigarray's memory. *)
  ignore (Sys.opaque_identity src : _ Bigarray.Genarray.t)

let memcpy_D_to_H_impl ?host_offset ?length ?(src_offset = 0) ~dst ~src memcpy =
  let full_size = Bigarray.Genarray.size_in_bytes dst in
  let elem_bytes = Bigarray.kind_size_in_bytes @@ Bigarray.Genarray.kind dst in
  let size_in_bytes =
    match (host_offset, length) with
    | None, None -> full_size - src_offset
    | Some offset, None -> full_size - (elem_bytes * offset) - src_offset
    (* [length] is a count of elements to copy -- not an end index. The copy fills
       [dst.(host_offset .. host_offset + length)] from the device. *)
    | None, Some length | Some _, Some length -> elem_bytes * length
  in
  let open Ctypes in
  let host =
    match host_offset with
    | None -> get_ptr_not_managed ~reftyp:void dst
    | Some offset ->
        let host = get_ptr_not_managed ~reftyp:uint8_t dst in
        let host = host +@ (offset * elem_bytes) in
        coerce (ptr uint8_t) (ptr void) host
  in
  let () = memcpy ~dst:host ~src:(offset_deviceptr src src_offset) ~size_in_bytes in
  (* Keep both ends reachable across the driver call; see [memcpy_H_to_D_impl]. *)
  ignore (Sys.opaque_identity src : deviceptr);
  ignore (Sys.opaque_identity dst : _ Bigarray.Genarray.t)

let get_size_in_bytes ?kind ?length ?size_in_bytes provenance =
  match (size_in_bytes, kind, length) with
  | Some size, None, None -> size
  | None, Some kind, Some length ->
      let elem_bytes = Bigarray.kind_size_in_bytes kind in
      elem_bytes * length
  | Some _, Some _, Some _ ->
      invalid_arg @@ provenance
      ^ ": Too many arguments, provide either both [kind] and [length], or just [size_in_bytes]."
  | _ ->
      invalid_arg @@ provenance
      ^ ": Too few arguments, provide either both [kind] and [length], or just [size_in_bytes]."

module Deviceptr = struct
  type t = deviceptr
  type region = { base : t; offset_bytes : int }

  let offset ptr ~bytes = { base = ptr; offset_bytes = bytes }
  let region_of ptr = { base = ptr; offset_bytes = 0 }
  let sexp_of_t = sexp_of_deviceptr

  let equal (Deviceptr { ptr = ptr1; freed = _ }) (Deviceptr { ptr = ptr2; freed = _ }) =
    Unsigned.UInt64.equal ptr1 ptr2

  let hash (Deviceptr { ptr; freed = _ }) = Unsigned.UInt64.to_int ptr

  let string_of (Deviceptr { ptr; freed }) =
    let addr = string_of_memptr ptr in
    if Atomic.get freed then addr ^ "/FREED" else addr

  let is_freed (Deviceptr { freed; _ }) = Atomic.get freed

  let check_free (Deviceptr { freed; _ } as handle) message status =
    (* Publish the driver's decision before the hook, which can raise even on success. *)
    if not (is_success status) then Atomic.set freed false;
    (* On the caller's last use the finalizer must neither consume its retry while the
       flag is claimed nor race the hook that observes the refusal. *)
    Fun.protect
      ~finally:(fun () -> ignore (Sys.opaque_identity handle))
      (fun () -> check message status)

  let mem_free (Deviceptr { ptr; freed } as handle) =
    if Atomic.compare_and_set freed false true then
      check_free handle "hip_free" @@ Hip.hip_free @@ voidp_of_memptr ptr

  (* [own_created] for memory that its finalizer frees with [free]. A rollback frees it with
     [rollback], through a wrapper whose finalizer retries a free that the driver refuses. [report]
     runs the hook of an earlier call, before the memory is returned or rolled back. *)
  let own_allocation ?(report = ignore) message status deviceptr ~rollback free =
    let own free () =
      let ptr = memptr_of_voidp Ctypes.(!@deviceptr) in
      let result = Deviceptr { ptr; freed = Atomic.make false } in
      Gc.finalise (finalize free) result;
      result
    in
    own_created message status
      ~release:(fun () ->
        quietly report ();
        rollback (own rollback ()))
      (fun () ->
        report ();
        own free ())

  let mem_alloc ~size_in_bytes =
    let deviceptr = Ctypes.allocate_n hip_deviceptr ~count:1 in
    let status = Hip.hip_malloc deviceptr @@ Unsigned.Size_t.of_int size_in_bytes in
    own_allocation "hip_malloc" status deviceptr ~rollback:mem_free mem_free

  let memcpy_H_to_D_unsafe ~dst:(Deviceptr { ptr = dst; freed } as allocation)
      ~(src : unit Ctypes.ptr) ~size_in_bytes =
    check_freed ~func:"Deviceptr.memcpy_H_to_D" [ ("dst", freed) ];
    check "hip_memcpy_H_to_D"
    @@ Hip.hip_memcpy_H_to_D (voidp_of_memptr dst) src
    @@ Unsigned.Size_t.of_int size_in_bytes;
    keep_alive allocation

  let memcpy_H_to_D ?host_offset ?length ?dst_offset ~dst ~src () =
    memcpy_H_to_D_impl ?host_offset ?length ?dst_offset ~dst ~src memcpy_H_to_D_unsafe

  let alloc_and_memcpy src =
    let size_in_bytes = Bigarray.Genarray.size_in_bytes src in
    let dst = mem_alloc ~size_in_bytes in
    memcpy_H_to_D ~dst ~src ();
    dst

  let memcpy_D_to_H_unsafe ~(dst : unit Ctypes.ptr)
      ~src:(Deviceptr { ptr = src; freed } as allocation) ~size_in_bytes =
    check_freed ~func:"Deviceptr.memcpy_D_to_H" [ ("src", freed) ];
    check "hip_memcpy_D_to_H"
    @@ Hip.hip_memcpy_D_to_H dst (voidp_of_memptr src)
    @@ Unsigned.Size_t.of_int size_in_bytes;
    keep_alive allocation

  let memcpy_D_to_H ?host_offset ?length ?src_offset ~dst ~src () =
    memcpy_D_to_H_impl ?host_offset ?length ?src_offset ~dst ~src memcpy_D_to_H_unsafe

  let memcpy_D_to_D ?kind ?length ?size_in_bytes ?(dst_offset = 0) ?(src_offset = 0)
      ~dst:(Deviceptr { ptr = dst; freed = dst_freed } as dst_allocation)
      ~src:(Deviceptr { ptr = src; freed = src_freed } as src_allocation) () =
    check_freed ~func:"Deviceptr.memcpy_D_to_D" [ ("dst", dst_freed); ("src", src_freed) ];
    let size_in_bytes = get_size_in_bytes ?kind ?length ?size_in_bytes "memcpy_D_to_D" in
    let dst = Unsigned.UInt64.add dst (Unsigned.UInt64.of_int dst_offset) in
    let src = Unsigned.UInt64.add src (Unsigned.UInt64.of_int src_offset) in
    check "hip_memcpy_D_to_D"
    @@ Hip.hip_memcpy_D_to_D (voidp_of_memptr dst) (voidp_of_memptr src)
    @@ Unsigned.Size_t.of_int size_in_bytes;
    keep_alive dst_allocation;
    keep_alive src_allocation

  (** Provide either both [kind] and [length], or just [size_in_bytes]. *)
  let memcpy_peer ?kind ?length ?size_in_bytes ?(dst_offset = 0) ?(src_offset = 0)
      ~dst:(Deviceptr { ptr = dst; freed = dst_freed } as dst_allocation) ~dst_device
      ~src:(Deviceptr { ptr = src; freed = src_freed } as src_allocation) ~src_device () =
    check_freed ~func:"Deviceptr.memcpy_peer" [ ("dst", dst_freed); ("src", src_freed) ];
    let size_in_bytes = get_size_in_bytes ?kind ?length ?size_in_bytes "memcpy_peer" in
    let dst = Unsigned.UInt64.add dst (Unsigned.UInt64.of_int dst_offset) in
    let src = Unsigned.UInt64.add src (Unsigned.UInt64.of_int src_offset) in
    check "hip_memcpy_peer"
    @@ Hip.hip_memcpy_peer (voidp_of_memptr dst) (Device.get_ordinal dst_device)
         (voidp_of_memptr src) (Device.get_ordinal src_device)
    @@ Unsigned.Size_t.of_int size_in_bytes;
    keep_alive dst_allocation;
    keep_alive src_allocation

  let memset_d8 ?(offset = 0) (Deviceptr { ptr; freed } as allocation) v ~length =
    check_freed ~func:"Deviceptr.memset_d8" [ ("ptr", freed) ];
    let ptr = Unsigned.UInt64.add ptr (Unsigned.UInt64.of_int offset) in
    check "hip_memset_d8"
    @@ Hip.hip_memset_d8 (voidp_of_memptr ptr) v
    @@ Unsigned.Size_t.of_int length;
    keep_alive allocation

  let memset_d16 ?(offset = 0) (Deviceptr { ptr; freed } as allocation) v ~length =
    check_freed ~func:"Deviceptr.memset_d16" [ ("ptr", freed) ];
    let ptr = Unsigned.UInt64.add ptr (Unsigned.UInt64.of_int offset) in
    check "hip_memset_d16"
    @@ Hip.hip_memset_d16 (voidp_of_memptr ptr) v
    @@ Unsigned.Size_t.of_int length;
    keep_alive allocation

  let memset_d32 ?(offset = 0) (Deviceptr { ptr; freed } as allocation) v ~length =
    check_freed ~func:"Deviceptr.memset_d32" [ ("ptr", freed) ];
    let ptr = Unsigned.UInt64.add ptr (Unsigned.UInt64.of_int offset) in
    check "hip_memset_d32"
    @@ Hip.hip_memset_d32 (voidp_of_memptr ptr) v
    @@ Unsigned.Size_t.of_int length;
    keep_alive allocation
end

module Module = struct
  type t = hip_module

  (* The function retains its module, so that the module's unload-on-GC finalizer cannot fire
     while a kernel extracted from it is still reachable. *)
  type func = { func : hip_function; owning_module : t }

  let sexp_of_t (module_ : t) = sexp_of_voidp @@ Ctypes.to_voidp module_

  let sexp_of_func { func; owning_module } =
    Sexplib0.Sexp.List
      [
        Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "func"; sexp_of_voidp @@ Ctypes.to_voidp func ];
        Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom "owning_module"; sexp_of_t owning_module ];
      ]

  (* Note: on the AMD platform, [hipModuleLoadDataEx] ignores most JIT options; they are accepted
     for CUDA-driver-API compatibility. *)
  type jit_option =
    | MAX_REGISTERS of int
    | THREADS_PER_BLOCK of int
    | OPTIMIZATION_LEVEL of int
    | GENERATE_DEBUG_INFO of bool
    | LOG_VERBOSE of bool
    | GENERATE_LINE_INFO of bool
    | FAST_COMPILE of bool
    | POSITION_INDEPENDENT_CODE of bool
    | MIN_CTA_PER_SM of int
    | MAX_THREADS_PER_BLOCK of int

  let sexp_of_jit_option =
    let open Sexplib0.Sexp in
    function
    | MAX_REGISTERS i -> List [ Atom "MAX_REGISTERS"; Atom (Int.to_string i) ]
    | THREADS_PER_BLOCK i -> List [ Atom "THREADS_PER_BLOCK"; Atom (Int.to_string i) ]
    | OPTIMIZATION_LEVEL i -> List [ Atom "OPTIMIZATION_LEVEL"; Atom (Int.to_string i) ]
    | GENERATE_DEBUG_INFO b -> List [ Atom "GENERATE_DEBUG_INFO"; sexp_of_bool b ]
    | LOG_VERBOSE b -> List [ Atom "LOG_VERBOSE"; sexp_of_bool b ]
    | GENERATE_LINE_INFO b -> List [ Atom "GENERATE_LINE_INFO"; sexp_of_bool b ]
    | FAST_COMPILE b -> List [ Atom "FAST_COMPILE"; sexp_of_bool b ]
    | POSITION_INDEPENDENT_CODE b -> List [ Atom "POSITION_INDEPENDENT_CODE"; sexp_of_bool b ]
    | MIN_CTA_PER_SM i -> List [ Atom "MIN_CTA_PER_SM"; Atom (Int.to_string i) ]
    | MAX_THREADS_PER_BLOCK i -> List [ Atom "MAX_THREADS_PER_BLOCK"; Atom (Int.to_string i) ]

  let unload module_ = check "hip_module_unload" @@ Hip.hip_module_unload module_

  let load_data_ex code options =
    let open Ctypes in
    let hip_mod = allocate_n hip_module ~count:1 in
    let n_opts = List.length options in
    let c_options =
      CArray.of_list Hip_ffi.Types_generated.hip_jit_option
      @@ List.map
           (function
             | MAX_REGISTERS _ -> HIP_JIT_OPTION_MAX_REGISTERS
             | THREADS_PER_BLOCK _ -> HIP_JIT_OPTION_THREADS_PER_BLOCK
             | OPTIMIZATION_LEVEL _ -> HIP_JIT_OPTION_OPTIMIZATION_LEVEL
             | GENERATE_DEBUG_INFO _ -> HIP_JIT_OPTION_GENERATE_DEBUG_INFO
             | LOG_VERBOSE _ -> HIP_JIT_OPTION_LOG_VERBOSE
             | GENERATE_LINE_INFO _ -> HIP_JIT_OPTION_GENERATE_LINE_INFO
             | FAST_COMPILE _ -> HIP_JIT_OPTION_FAST_COMPILE
             | POSITION_INDEPENDENT_CODE _ -> HIP_JIT_OPTION_POSITION_INDEPENDENT_CODE
             | MIN_CTA_PER_SM _ -> HIP_JIT_OPTION_MIN_CTA_PER_SM
             | MAX_THREADS_PER_BLOCK _ -> HIP_JIT_OPTION_MAX_THREADS_PER_BLOCK)
           options
    in
    (* Per the CUDA driver API convention, scalar option values are cast to [void*] directly. *)
    let i2vp i = ptr_of_raw_address @@ Nativeint.of_int i in
    let b2vp b = i2vp (if b then 1 else 0) in
    let c_opts_args =
      CArray.of_list (ptr void)
      @@ List.map
           (function
             | MAX_REGISTERS v | THREADS_PER_BLOCK v | OPTIMIZATION_LEVEL v | MIN_CTA_PER_SM v
             | MAX_THREADS_PER_BLOCK v ->
                 i2vp v
             | GENERATE_DEBUG_INFO b | LOG_VERBOSE b | GENERATE_LINE_INFO b | FAST_COMPILE b
             | POSITION_INDEPENDENT_CODE b ->
                 b2vp b)
           options
    in
    let status =
      Hip.hip_module_load_data_ex hip_mod
        (coerce (ptr char) (ptr void) code.Hiprtc.code)
        (Unsigned.UInt.of_int n_opts) (CArray.start c_options)
      @@ CArray.start c_opts_args
    in
    own_created "hip_module_load_data_ex" status
      ~release:(fun () -> unload !@hip_mod)
      (fun () ->
        let result = !@hip_mod in
        Gc.finalise (finalize unload) result;
        result)

  let load_data code = load_data_ex code []

  let get_function module_ ~name =
    let open Ctypes in
    let func = allocate_n hip_function ~count:1 in
    check "hip_module_get_function" @@ Hip.hip_module_get_function func module_ name;
    { func = !@func; owning_module = module_ }

  type function_attribute = Hip_ffi.Bindings_types.hip_function_attribute =
    | HIP_FUNC_ATTRIBUTE_MAX_THREADS_PER_BLOCK
    | HIP_FUNC_ATTRIBUTE_SHARED_SIZE_BYTES
    | HIP_FUNC_ATTRIBUTE_CONST_SIZE_BYTES
    | HIP_FUNC_ATTRIBUTE_LOCAL_SIZE_BYTES
    | HIP_FUNC_ATTRIBUTE_NUM_REGS
    | HIP_FUNC_ATTRIBUTE_PTX_VERSION
    | HIP_FUNC_ATTRIBUTE_BINARY_VERSION
    | HIP_FUNC_ATTRIBUTE_CACHE_MODE_CA
    | HIP_FUNC_ATTRIBUTE_MAX_DYNAMIC_SHARED_SIZE_BYTES
    | HIP_FUNC_ATTRIBUTE_PREFERRED_SHARED_MEMORY_CARVEOUT
    | HIP_FUNC_ATTRIBUTE_UNCATEGORIZED of int64

  let sexp_of_function_attribute = sexp_of_hip_function_attribute

  (* These queries pass [func.func] to HIP, so the enclosing record -- and through it the
     [owning_module] whose finalizer unloads the module -- must stay reachable until the call
     returns; [Sys.opaque_identity] pins it, as the [memcpy_*_impl] helpers do for device
     pointers. [launch_kernel] gets the same guarantee from its [args_lifetimes] retention. *)
  let keep_func_alive (func : func) = ignore (Sys.opaque_identity func : func)

  let get_function_attribute func attribute =
    let open Ctypes in
    let value = allocate int 0 in
    check "hip_func_get_attribute" @@ Hip.hip_func_get_attribute value attribute func.func;
    keep_func_alive func;
    !@value

  let occupancy_max_active_blocks_per_multiprocessor ?(shared_mem_bytes = 0)
      ?(disable_caching_override = false) func ~block_size =
    let open Ctypes in
    let num_blocks = allocate int 0 in
    let shared_mem_bytes = Unsigned.Size_t.of_int shared_mem_bytes in
    (* Only reach for the flags variant when a non-default flag is actually requested, so the
       common path stays on the entry point AMD documents as fully supported. *)
    (if disable_caching_override then
       check "hip_module_occupancy_max_active_blocks_per_multiprocessor_with_flags"
       @@ Hip.hip_module_occupancy_max_active_blocks_per_multiprocessor_with_flags num_blocks
            func.func block_size shared_mem_bytes
       @@ Unsigned.UInt.of_int64 Hip_ffi.Types_generated.hip_occupancy_disable_caching_override
     else
       check "hip_module_occupancy_max_active_blocks_per_multiprocessor"
       @@ Hip.hip_module_occupancy_max_active_blocks_per_multiprocessor num_blocks func.func
            block_size shared_mem_bytes);
    keep_func_alive func;
    !@num_blocks

  let occupancy_max_potential_block_size ?(shared_mem_bytes = 0) ?(block_size_limit = 0) func =
    let open Ctypes in
    let min_grid_size = allocate int 0 in
    let block_size = allocate int 0 in
    check "hip_module_occupancy_max_potential_block_size"
    @@ Hip.hip_module_occupancy_max_potential_block_size min_grid_size block_size func.func
         (Unsigned.Size_t.of_int shared_mem_bytes)
         block_size_limit;
    keep_func_alive func;
    (!@min_grid_size, !@block_size)

  let get_global module_ ~name =
    let open Ctypes in
    let devptr = allocate_n hip_deviceptr ~count:1 in
    let size_in_bytes = allocate size_t Unsigned.Size_t.zero in
    check "hip_module_get_global" @@ Hip.hip_module_get_global devptr size_in_bytes module_ name;
    let result = Deviceptr { ptr = memptr_of_voidp !@devptr; freed = Atomic.make false } in
    (* The memory is the module's. The closure is a GC root until it runs, so the module cannot be
       unloaded while the pointer is reachable, also when a finalizer of the caller's makes it
       reachable again. *)
    Gc.finalise_last (fun () -> keep_alive module_) result;
    (result, !@size_in_bytes)
end

module Stream = struct
  type t = stream

  let sexp_of_t = sexp_of_stream

  let free_async (Deviceptr { ptr; freed } as handle) hip_stream =
    if Atomic.compare_and_set freed false true then
      Deviceptr.check_free handle "hip_free_async"
      @@ Hip.hip_free_async (voidp_of_memptr ptr) hip_stream

  let rec enter gate =
    let users = Atomic.get gate.users in
    users > 0 && (Atomic.compare_and_set gate.users users (users + 1) || enter gate)

  let leave gate hip_stream =
    if Atomic.fetch_and_add gate.users (-1) = 1 then (
      let status = Hip.hip_stream_destroy hip_stream in
      (* Also after a refusal: nobody can end the capture of a stream that is marked destroyed. *)
      retire_captures (Atomic.exchange gate.captures 0);
      check "hip_stream_destroy" status)

  (* Frees memory that was used on a stream, by an explicit [mem_free] or by the allocation's
     finalizer. The stream may be destroyed already (OCaml promises no order between the two
     finalizers), and the device may still be using the memory. The rule:
     - While the handle exists, [hipFreeAsync] "inserts a free operation into" the stream, so the
       memory is released after the work queued there before.
     - Afterwards the handle must not reach HIP (ROCm 7.1 dereferences it unchecked), so this is
       [hipFree]. Its documented "implicit hipDeviceSynchronize()" cannot be relied on: ROCm 7.1
       skips it for memory from a pool, which [hipMallocAsync] returns. What makes it safe is that
       [destroy] saw [hipStreamSynchronize] succeed before giving up the handle.
     - If that synchronization failed, nothing tells when the memory is idle: it is never freed,
       like the arguments [destroy] then retains. Memory that is [unused], because no caller has
       seen it, is idle anyway. *)
  let free_through ?(unused = false) hip_stream gate ptr =
    if enter gate then (
      match free_async ptr hip_stream with
      | () -> leave gate hip_stream
      | exception exn ->
          let bt = Printexc.get_raw_backtrace () in
          (* Not held: destroying the stream can be what ends the capture. *)
          quietly (leave gate) hip_stream;
          Printexc.raise_with_backtrace exn bt)
    else if unused || gate.drained then Deviceptr.mem_free ptr

  let mem_free stream ptr =
    check_not_recovering ~func:"Stream.mem_free" stream;
    free_through stream.stream stream.gate ptr;
    keep_alive stream

  (* Runs a finalizer's [free] with device [ordinal] current, then makes the previous device current
     again. The hook can change the current device, so it hears of the other calls only after the
     free. A hook that runs in another finalizer meanwhile must leave the device as it found it. *)
  let on_device ordinal free =
    let open Ctypes in
    let report message status = quietly (check message) status in
    let previous = allocate int 0 in
    let queried = Hip.hip_get_device previous in
    if not (is_success queried) then report "hip_get_device" queried
    else
      let switched = Hip.hip_set_device ordinal in
      Fun.protect
        ~finally:(fun () ->
          let restored = Hip.hip_set_device !@previous in
          report "hip_get_device" queried;
          report "hip_set_device" switched;
          report "hip_set_device" restored)
        (fun () -> if is_success switched then free ())

  let mem_alloc stream ~size_in_bytes =
    let deviceptr = Ctypes.allocate_n hip_deviceptr ~count:1 in
    (* The default stream is the current device's. The hook hears of the query only after the
       allocation, since it can change the device. *)
    let device = Ctypes.(allocate int 0) in
    let unreported = ref None in
    let report () =
      let query = !unreported in
      unreported := None;
      Option.iter (check "hip_get_device") query
    in
    if stream == no_stream then (
      let queried = Hip.hip_get_device device in
      unreported := Some queried;
      if not (is_success queried) then report ());
    let status =
      Hip.hip_malloc_async deviceptr (Unsigned.Size_t.of_int size_in_bytes)
        (live_stream ~func:"Stream.mem_alloc" stream)
    in
    (* The finalizer must not hold [stream]: a launch makes the stream hold the allocation, and
       neither would ever be collected. *)
    let free = free_through stream.stream stream.gate in
    let free =
      if stream == no_stream then (
        let ordinal = Ctypes.(!@device) in
        (* After an explicit free there is nothing to switch the device for. This is no claim: [free]
           still decides who frees. *)
        fun ptr -> if not (Deviceptr.is_freed ptr) then on_device ordinal (fun () -> free ptr))
      else free
    in
    (* The hook can have destroyed [stream]. [no_stream] is the default stream of whichever device
       is current, which the hook can change, so there [hipFree] finds the device from the
       pointer. *)
    let rollback =
      if stream == no_stream then Deviceptr.mem_free
      else free_through ~unused:true stream.stream stream.gate
    in
    if not (is_success status) then quietly report ();
    Deviceptr.own_allocation ~report "hip_malloc_async" status deviceptr ~rollback free

  let memcpy_H_to_D_unsafe ~dst:(Deviceptr { ptr = dst; freed } as allocation)
      ~(src : unit Ctypes.ptr) ~size_in_bytes stream =
    check_freed ~func:"Stream.memcpy_H_to_D" [ ("dst", freed) ];
    check "hip_memcpy_H_to_D_async"
    @@ Hip.hip_memcpy_H_to_D_async (voidp_of_memptr dst) src
         (Unsigned.Size_t.of_int size_in_bytes)
         (live_stream ~func:"Stream.memcpy_H_to_D" stream);
    keep_alive allocation;
    keep_alive stream

  let memcpy_H_to_D ?host_offset ?length ?dst_offset ~dst ~src stream =
    memcpy_H_to_D_impl ?host_offset ?length ?dst_offset ~dst ~src (fun ~dst ~src ~size_in_bytes ->
        memcpy_H_to_D_unsafe ~dst ~src ~size_in_bytes stream)

  type size_t = Unsigned.size_t

  let sexp_of_size_t i = Sexplib0.Sexp.Atom (Unsigned.Size_t.to_string i)

  type kernel_param =
    | Tensor of Deviceptr.t
    | Tensor_at of Deviceptr.region
    | Int of int
    | Size_t of size_t
    | Single of float
    | Double of float

  let sexp_of_kernel_param =
    let open Sexplib0.Sexp in
    function
    | Tensor t -> List [ Atom "Tensor"; Deviceptr.sexp_of_t t ]
    | Tensor_at { Deviceptr.base; offset_bytes } ->
        List
          [
            Atom "Tensor_at";
            List
              [
                Deviceptr.sexp_of_t base;
                List [ Atom "offset_bytes"; Atom (Int.to_string offset_bytes) ];
              ];
          ]
    | Int i -> List [ Atom "Int"; Atom (Int.to_string i) ]
    | Size_t s -> List [ Atom "Size_t"; sexp_of_size_t s ]
    | Single f -> List [ Atom "Single"; Atom (Float.to_string f) ]
    | Double f -> List [ Atom "Double"; Atom (Float.to_string f) ]

  let no_stream = no_stream

  let total_unreleased_unfinished_delimited_events stream =
    let totals =
      List.fold_left
        (fun (tot, unr, unf) e ->
          ( tot + 1,
            (if not e.is_released then unr + 1 else unr),
            if (not e.is_released) && not (query_event e.event) then unf + 1 else unf ))
        (0, 0, 0) stream.owned_events
    in
    keep_alive stream;
    totals

  let max_launch_size = if Sys.int_size < 33 then max_int else Int64.to_int 0xffff_ffffL

  let check_size name value =
    if value < 0 || value > max_launch_size then
      invalid_arg (Printf.sprintf "Stream.launch_kernel: %s=%d is outside 0..4294967295" name value)

  let launch_kernel func ~grid_dim_x ?(grid_dim_y = 1) ?(grid_dim_z = 1) ~block_dim_x
      ?(block_dim_y = 1) ?(block_dim_z = 1) ~shared_mem_bytes stream kernel_params =
    check_size "grid_dim_x" grid_dim_x;
    check_size "grid_dim_y" grid_dim_y;
    check_size "grid_dim_z" grid_dim_z;
    check_size "block_dim_x" block_dim_x;
    check_size "block_dim_y" block_dim_y;
    check_size "block_dim_z" block_dim_z;
    check_size "shared_mem_bytes" shared_mem_bytes;
    let orig_params = kernel_params in
    let i2u = Unsigned.UInt.of_int in
    let open Ctypes in
    let p = ptr in
    let c_params =
      List.mapi
        (fun i -> function
          | Tensor (Deviceptr { ptr; freed }) ->
              check_freed ~func:"Stream.launch_kernel"
                [ ("kernel (from 0) parameter " ^ Int.to_string i, freed) ];
              coerce (p (p void)) (p void) @@ allocate (p void) (voidp_of_memptr ptr)
          | Tensor_at { Deviceptr.base = Deviceptr { ptr; freed }; offset_bytes } ->
              check_freed ~func:"Stream.launch_kernel"
                [ ("kernel (from 0) parameter " ^ Int.to_string i ^ " (base)", freed) ];
              let ptr = Unsigned.UInt64.add ptr (Unsigned.UInt64.of_int offset_bytes) in
              coerce (p (p void)) (p void) @@ allocate (p void) (voidp_of_memptr ptr)
          | Int i -> coerce (p int) (p void) @@ allocate int i
          | Size_t u -> coerce (p size_t) (p void) @@ allocate size_t u
          | Single u -> coerce (p float) (p void) @@ allocate float u
          | Double u -> coerce (p double) (p void) @@ allocate double u)
        kernel_params
    in
    let c_kernel_params = c_params |> CArray.of_list (p void) in
    check "hip_module_launch_kernel"
    @@ Hip.hip_module_launch_kernel func.Module.func (i2u grid_dim_x) (i2u grid_dim_y)
         (i2u grid_dim_z) (i2u block_dim_x) (i2u block_dim_y) (i2u block_dim_z)
         (i2u shared_mem_bytes) (live_stream ~func:"Stream.launch_kernel" stream)
         (CArray.start c_kernel_params)
    @@ coerce (p void) (p @@ ptr void) null;
    (* [func] is retained so the kernel's module is not unloaded while the launch is queued. *)
    stream.args_lifetimes :=
      Remember (func, orig_params, c_params, c_kernel_params) :: !(stream.args_lifetimes)

  let uint_of_hip_stream_flags ~non_blocking =
    let open Hip_ffi.Types_generated in
    match non_blocking with
    | false -> Unsigned.UInt.of_int64 hip_stream_default
    | true -> Unsigned.UInt.of_int64 hip_stream_non_blocking

  let total_live_streams = Atomic.make 0
  let get_total_live_streams () = Atomic.get total_live_streams

  (* hipStreamDestroy can return with work still pending. After a failed synchronization
     we have no completion fence, and the stream itself may already be in its finalizer. *)
  let unsynchronized = Atomic.make []

  (* Idempotent, because it is both part of the public API and a GC finalizer: only the first
     call destroys the stream. The NULL stream was never created, and must stay usable. *)
  let destroy stream =
    if stream != no_stream && Atomic.compare_and_set stream.destroyed false true then (
      let first_error = ref None in
      let attempt f =
        try f ()
        with exn ->
          if !first_error = None then first_error := Some (exn, Printexc.get_raw_backtrace ())
      in
      let synchronized = ref false in
      attempt (fun () ->
          let status = Hip.hip_stream_synchronize stream.stream in
          synchronized := is_success status;
          if !synchronized then (
            stream.gate.drained <- true;
            stream.args_lifetimes := []);
          check "hip_stream_synchronize" status);
      release_events ~attempt ~synchronized:!synchronized stream;
      if !(stream.args_lifetimes) <> [] then
        prepend unsynchronized !(stream.args_lifetimes);
      Atomic.decr total_live_streams;
      attempt (fun () -> leave stream.gate stream.stream);
      match !first_error with None -> () | Some (exn, bt) -> Printexc.raise_with_backtrace exn bt)

  let create ?(non_blocking = false) ?(lower_priority = 0) () =
    let open Ctypes in
    let stream = allocate_n hip_stream ~count:1 in
    let status =
      Hip.hip_stream_create_with_priority stream
        (uint_of_hip_stream_flags ~non_blocking)
        lower_priority
    in
    let message = "hip_stream_create_with_priority" in
    if not (is_success status) then check message status;
    let args_lifetimes = ref [] in
    let stream =
      {
        args_lifetimes;
        owned_events = [];
        stream = !@stream;
        destroyed = Atomic.make false;
        gate = { users = Atomic.make 1; drained = false; captures = Atomic.make 0 };
        capture_baseline = None;
        recovering = Atomic.make false;
      }
    in
    Atomic.incr total_live_streams;
    own_created message status
      ~release:(fun () -> destroy stream)
      (fun () ->
        (* Root the arguments independently of the stream. Otherwise a later-registered
           graph or allocation finalizer can run first when both become unreachable together. *)
        Stdlib.Gc.finalise
          (fun stream ->
            (* Nobody can end the capture of an unreachable stream, so waiting for it would never
               finish. ROCm 7.1 lets the destruction end it, and spares other captures. *)
            if Atomic.get stream.gate.captures > 0 then quietly destroy stream
            else finalize destroy stream;
            ignore (Sys.opaque_identity args_lifetimes))
          stream;
        stream)

  let get_device stream =
    let open Ctypes in
    let device = allocate Hip_ffi.Types_generated.hip_device (Hip_device 0) in
    check "hip_stream_get_device"
    @@ Hip.hip_stream_get_device (live_stream ~func:"Stream.get_device" stream) device;
    keep_alive stream;
    !@device

  let get_device_id stream =
    let id = Hip.hip_get_stream_device_id (live_stream ~func:"Stream.get_device_id" stream) in
    (* The call returns no status. *)
    check "hip_get_stream_device_id" HIP_SUCCESS;
    keep_alive stream;
    id

  let is_ready stream =
    match Hip.hip_stream_query (live_stream ~func:"Stream.is_ready" stream) with
    | HIP_ERROR_NOT_READY ->
        check "hip_stream_query" HIP_SUCCESS;
        false
    | e ->
        check "hip_stream_query" e;
        (* We do not destroy delimited events, but any kernel arguments no longer needed. *)
        stream.args_lifetimes := [];
        true

  let synchronize stream =
    check "hip_stream_synchronize"
    @@ Hip.hip_stream_synchronize (live_stream ~func:"Stream.synchronize" stream);
    release_stream stream

  let memcpy_D_to_H_unsafe ~(dst : unit Ctypes.ptr)
      ~src:(Deviceptr { ptr = src; freed } as allocation) ~size_in_bytes stream =
    check_freed ~func:"Stream.memcpy_D_to_H" [ ("src", freed) ];
    check "hip_memcpy_D_to_H_async"
    @@ Hip.hip_memcpy_D_to_H_async dst (voidp_of_memptr src)
         (Unsigned.Size_t.of_int size_in_bytes)
         (live_stream ~func:"Stream.memcpy_D_to_H" stream);
    keep_alive allocation;
    keep_alive stream

  let memcpy_D_to_H ?host_offset ?length ?src_offset ~dst ~src stream =
    memcpy_D_to_H_impl ?host_offset ?length ?src_offset ~dst ~src (fun ~dst ~src ~size_in_bytes ->
        memcpy_D_to_H_unsafe ~dst ~src ~size_in_bytes stream)

  let memcpy_D_to_D ?kind ?length ?size_in_bytes ?(dst_offset = 0) ?(src_offset = 0)
      ~dst:(Deviceptr { ptr = dst; freed = dst_freed } as dst_allocation)
      ~src:(Deviceptr { ptr = src; freed = src_freed } as src_allocation) stream =
    check_freed ~func:"Stream.memcpy_D_to_D" [ ("dst", dst_freed); ("src", src_freed) ];
    let size_in_bytes = get_size_in_bytes ?kind ?length ?size_in_bytes "memcpy_D_to_D_async" in
    let dst = Unsigned.UInt64.add dst (Unsigned.UInt64.of_int dst_offset) in
    let src = Unsigned.UInt64.add src (Unsigned.UInt64.of_int src_offset) in
    check "hip_memcpy_D_to_D_async"
    @@ Hip.hip_memcpy_D_to_D_async (voidp_of_memptr dst) (voidp_of_memptr src)
         (Unsigned.Size_t.of_int size_in_bytes)
         (live_stream ~func:"Stream.memcpy_D_to_D" stream);
    keep_alive dst_allocation;
    keep_alive src_allocation;
    keep_alive stream

  (** Provide either both [kind] and [length], or just [size_in_bytes]. *)
  let memcpy_peer ?kind ?length ?size_in_bytes ?(dst_offset = 0) ?(src_offset = 0)
      ~dst:(Deviceptr { ptr = dst; freed = dst_freed } as dst_allocation) ~dst_device
      ~src:(Deviceptr { ptr = src; freed = src_freed } as src_allocation) ~src_device stream =
    check_freed ~func:"Stream.memcpy_peer" [ ("dst", dst_freed); ("src", src_freed) ];
    let size_in_bytes = get_size_in_bytes ?kind ?length ?size_in_bytes "memcpy_peer_async" in
    let dst = Unsigned.UInt64.add dst (Unsigned.UInt64.of_int dst_offset) in
    let src = Unsigned.UInt64.add src (Unsigned.UInt64.of_int src_offset) in
    check "hip_memcpy_peer_async"
    @@ Hip.hip_memcpy_peer_async (voidp_of_memptr dst)
         (Device.get_ordinal dst_device)
         (voidp_of_memptr src)
         (Device.get_ordinal src_device)
         (Unsigned.Size_t.of_int size_in_bytes)
         (live_stream ~func:"Stream.memcpy_peer" stream);
    keep_alive dst_allocation;
    keep_alive src_allocation;
    keep_alive stream

  let memset_d8 ?(offset = 0) (Deviceptr { ptr; freed } as allocation) v ~length stream =
    check_freed ~func:"Stream.memset_d8" [ ("ptr", freed) ];
    let ptr = Unsigned.UInt64.add ptr (Unsigned.UInt64.of_int offset) in
    check "hip_memset_d8_async"
    @@ Hip.hip_memset_d8_async (voidp_of_memptr ptr) v (Unsigned.Size_t.of_int length)
         (live_stream ~func:"Stream.memset_d8" stream);
    keep_alive allocation;
    keep_alive stream

  let memset_d16 ?(offset = 0) (Deviceptr { ptr; freed } as allocation) v ~length stream =
    check_freed ~func:"Stream.memset_d16" [ ("ptr", freed) ];
    let ptr = Unsigned.UInt64.add ptr (Unsigned.UInt64.of_int offset) in
    check "hip_memset_d16_async"
    @@ Hip.hip_memset_d16_async (voidp_of_memptr ptr) v (Unsigned.Size_t.of_int length)
         (live_stream ~func:"Stream.memset_d16" stream);
    keep_alive allocation;
    keep_alive stream

  let memset_d32 ?(offset = 0) (Deviceptr { ptr; freed } as allocation) v ~length stream =
    check_freed ~func:"Stream.memset_d32" [ ("ptr", freed) ];
    let ptr = Unsigned.UInt64.add ptr (Unsigned.UInt64.of_int offset) in
    check "hip_memset_d32_async"
    @@ Hip.hip_memset_d32_async (voidp_of_memptr ptr) v (Unsigned.Size_t.of_int length)
         (live_stream ~func:"Stream.memset_d32" stream);
    keep_alive allocation;
    keep_alive stream
end

module Event = struct
  type t = hip_event

  let sexp_of_t = sexp_of_hip_event

  let uint_of_hip_event_flags ~blocking_sync ~enable_timing ~interprocess =
    let open Hip_ffi.Types_generated in
    let open Unsigned.UInt in
    let default = of_int64 hip_event_default in
    let blocking_sync = if blocking_sync then of_int64 hip_event_blocking_sync else zero in
    let disable_timing = if enable_timing then zero else of_int64 hip_event_disable_timing in
    let interprocess = if interprocess then of_int64 hip_event_interprocess else zero in
    List.fold_left
      (fun flags flag -> Infix.(flags lor flag))
      default
      [ blocking_sync; disable_timing; interprocess ]

  let destroy event = destroy_event event

  (* [own] makes somebody responsible for destroying the event. The event is destroyed here if [own]
     raises. *)
  let create_event ?(blocking_sync = false) ?(enable_timing = false) ?(interprocess = false) own =
    let open Ctypes in
    let event = allocate_n hip_event ~count:1 in
    let status =
      Hip.hip_event_create_with_flags event
        (uint_of_hip_event_flags ~blocking_sync ~enable_timing ~interprocess)
    in
    own_created "hip_event_create_with_flags" status
      ~release:(fun () -> destroy !@event)
      (fun () -> own !@event)

  let create ?blocking_sync ?enable_timing ?interprocess () =
    create_event ?blocking_sync ?enable_timing ?interprocess (fun event ->
        Gc.finalise (finalize destroy) event;
        event)

  let elapsed_time ~start ~end_ =
    let open Ctypes in
    let result = allocate float 0.0 in
    check "hip_event_elapsed_time" @@ Hip.hip_event_elapsed_time result start end_;
    !@result

  let query = query_event

  let record event stream =
    check "hip_event_record"
    @@ Hip.hip_event_record event (live_stream ~func:"Event.record" stream);
    keep_alive stream

  let synchronize event = check "hip_event_synchronize" @@ Hip.hip_event_synchronize event

  let wait stream event =
    check "hip_stream_wait_event"
    @@ Hip.hip_stream_wait_event (live_stream ~func:"Event.wait" stream) event Unsigned.UInt.zero;
    keep_alive stream
end

module Delimited_event = struct
  type t = delimited_event

  let sexp_of_t = sexp_of_delimited_event

  (* A failed stream and event wait can leave the wrapper with its own finalizer. Keep
     that wrapper alive while HIP is using its handle, even on the caller's last use. *)
  let query event =
    let ready = event.is_released || Event.query event.event in
    ignore (Sys.opaque_identity event);
    ready

  let record ?blocking_sync ?interprocess stream =
    check_freed ~func:"Delimited_event.record" [ ("stream", stream.destroyed) ];
    Event.create_event ?blocking_sync ~enable_timing:false ?interprocess (fun event ->
        Event.record event stream;
        (* The recording hook can destroy the stream, which then no longer releases its events. *)
        check_freed ~func:"Delimited_event.record" [ ("stream", stream.destroyed) ];
        let result = { event; is_released = false; owner = Some (Remember stream) } in
        stream.owned_events <- result :: stream.owned_events;
        result)

  let synchronize event =
    if not event.is_released then (
      Event.synchronize event.event;
      release_event event)

  let wait stream event =
    if not event.is_released then (
      check_freed ~func:"Delimited_event.wait" [ ("stream", stream.destroyed) ];
      Event.wait stream event.event);
    ignore (Sys.opaque_identity event)

  let is_released event = event.is_released
end

module Graph = struct
  type t =
    | Graph of {
        graph : hip_graph;
        destroyed : atomic_bool;
        captured_lifetimes : lifetime list;
            (* The [args_lifetimes] records of the operations captured into this graph (kernels
               retaining their modules, kernel parameters, device pointers): graph nodes reference
               them on every replay, so their retention moves from the capture stream — where a
               synchronize would release them — onto the graph and, via [instantiate], onto the
               executable graph. *)
      }

  type exec = Exec of { exec : hip_graph_exec; destroyed : atomic_bool; captured_lifetimes : lifetime list }

  let sexp_of_hip_graph (graph : hip_graph) = sexp_of_voidp @@ Ctypes.to_voidp graph
  let sexp_of_hip_graph_exec (exec : hip_graph_exec) = sexp_of_voidp @@ Ctypes.to_voidp exec

  let sexp_of_t (Graph { graph; destroyed; captured_lifetimes = _ }) =
    Sexplib0.Sexp.List
      [
        Sexplib0.Sexp.List [ str_atom "graph"; sexp_of_hip_graph graph ];
        Sexplib0.Sexp.List [ str_atom "destroyed"; sexp_of_atomic_bool destroyed ];
      ]

  let sexp_of_exec (Exec { exec; destroyed; captured_lifetimes = _ }) =
    Sexplib0.Sexp.List
      [
        Sexplib0.Sexp.List [ str_atom "exec"; sexp_of_hip_graph_exec exec ];
        Sexplib0.Sexp.List [ str_atom "destroyed"; sexp_of_atomic_bool destroyed ];
      ]

  type capture_mode = GLOBAL | THREAD_LOCAL | RELAXED

  let sexp_of_capture_mode = function
    | GLOBAL -> str_atom "GLOBAL"
    | THREAD_LOCAL -> str_atom "THREAD_LOCAL"
    | RELAXED -> str_atom "RELAXED"

  let hip_of_capture_mode = function
    | GLOBAL -> HIP_STREAM_CAPTURE_MODE_GLOBAL
    | THREAD_LOCAL -> HIP_STREAM_CAPTURE_MODE_THREAD_LOCAL
    | RELAXED -> HIP_STREAM_CAPTURE_MODE_RELAXED

  let begin_capture ?(mode = GLOBAL) stream =
    let hip_stream = live_stream ~func:"Graph.begin_capture" stream in
    (* Each attempt counts by itself, and before the driver call, after which a finalizer can already
       do harm. So overlapping calls on one stream add up in any order. *)
    Atomic.incr open_captures;
    let began = ref false in
    Fun.protect
      ~finally:(fun () -> if not !began then retire_captures 1)
      (fun () ->
        let status = Hip.hip_stream_begin_capture hip_stream (hip_of_capture_mode mode) in
        began := is_success status;
        if !began then Atomic.incr stream.gate.captures;
        check "hip_stream_begin_capture" status);
    stream.capture_baseline <- Some !(stream.args_lifetimes)

  (* Idempotent, because destroys are both part of the public API and GC finalizers. *)
  let destroy (Graph { graph; destroyed; captured_lifetimes = _ }) =
    if Atomic.compare_and_set destroyed false true then
      check "hip_graph_destroy" @@ Hip.hip_graph_destroy graph

  (* The records consed onto [args_lifetimes] since the [baseline] snapshot: the operations
     captured between [begin_capture] and [end_capture]. *)
  let rec lifetimes_since baseline l =
    if l == baseline then [] else match l with [] -> [] | r :: tl -> r :: lifetimes_since baseline tl

  (* Makes a stream usable after its capture ended as invalidated, and returns the HIP calls with
     their statuses, in order. ROCm 7.1 leaves the stream marked as invalidated, and the streams
     that joined the capture as capturing, and refuses work on them: only a capture that ends well
     clears the marks. So this makes an empty one, in the mode that disturbs other threads least.
     Another thread's synchronous copy can still invalidate it, hence the further [attempts]. *)
  let rec clear_invalidated ?(attempts = 10) hip_stream =
    let open Ctypes in
    let graph = allocate_n hip_graph ~count:1 in
    let began = Hip.hip_stream_begin_capture hip_stream HIP_STREAM_CAPTURE_MODE_RELAXED in
    ("hip_stream_begin_capture", began)
    ::
    (if not (is_success began) then []
    else
      let ended = Hip.hip_stream_end_capture hip_stream graph in
      ("hip_stream_end_capture", ended)
      ::
      (match ended with
      | HIP_SUCCESS -> [ ("hip_graph_destroy", Hip.hip_graph_destroy !@graph) ]
      | HIP_ERROR_STREAM_CAPTURE_INVALIDATED when attempts > 1 ->
          clear_invalidated ~attempts:(attempts - 1) hip_stream
      | _ -> []))

  let end_capture stream =
    let open Ctypes in
    let func = "Graph.end_capture" in
    let baseline = match stream.capture_baseline with Some b -> b | None -> [] in
    stream.capture_baseline <- None;
    let graph = allocate_n hip_graph ~count:1 in
    let hip_stream = live_stream ~func stream in
    (* A finalizer can destroy the stream during this call: the handle must outlast the calls. *)
    if not (Stream.enter stream.gate) then ignore (live_stream ~func stream);
    let status, records, clearing =
      let status = ref None in
      Fun.protect
        ~finally:(fun () ->
          Atomic.set stream.recovering false;
          (match !status with
          | Some
              ( HIP_SUCCESS | HIP_ERROR_STREAM_CAPTURE_INVALIDATED
              | HIP_ERROR_STREAM_CAPTURE_UNJOINED ) ->
              Atomic.decr stream.gate.captures;
              (* The held releases can be frees on this stream, which must be usable by now. *)
              retire_captures 1
          | _ ->
              (* No capture ended: the stream has none, joined another stream's, or began it on
                 another thread. *)
              ());
          quietly (Stream.leave stream.gate) hip_stream)
        (fun () ->
          let ended = Hip.hip_stream_end_capture hip_stream graph in
          if ended = HIP_ERROR_STREAM_CAPTURE_INVALIDATED then Atomic.set stream.recovering true;
          status := Some ended;
          (* Read before the hook runs: it can synchronize the stream, which drops these records. *)
          let records = !(stream.args_lifetimes) in
          let clearing =
            if Atomic.get stream.recovering then clear_invalidated hip_stream else []
          in
          (ended, records, clearing))
    in
    Fun.protect ~finally:(fun () ->
        List.iter (fun (message, status) -> quietly (check message) status) clearing)
    @@ fun () ->
    own_created "hip_stream_end_capture" status
      ~release:(fun () -> check "hip_graph_destroy" @@ Hip.hip_graph_destroy !@graph)
      (fun () ->
        (* This can overflow the stack on a long capture, so it runs where the graph is released. *)
        let captured_lifetimes = lifetimes_since baseline records in
        let result = Graph { graph = !@graph; destroyed = Atomic.make false; captured_lifetimes } in
        Gc.finalise (finalize destroy) result;
        result)

  let exec_destroy (Exec { exec; destroyed; captured_lifetimes = _ }) =
    if Atomic.compare_and_set destroyed false true then
      check "hip_graph_exec_destroy" @@ Hip.hip_graph_exec_destroy exec

  let instantiate (Graph { graph; destroyed; captured_lifetimes }) =
    check_freed ~func:"Graph.instantiate" [ ("graph", destroyed) ];
    let open Ctypes in
    let exec = allocate_n hip_graph_exec ~count:1 in
    let status = Hip.hip_graph_instantiate_with_flags exec graph Unsigned.ULLong.zero in
    own_created "hip_graph_instantiate_with_flags" status
      ~release:(fun () -> check "hip_graph_exec_destroy" @@ Hip.hip_graph_exec_destroy !@exec)
      (fun () ->
        let result = Exec { exec = !@exec; destroyed = Atomic.make false; captured_lifetimes } in
        Gc.finalise (finalize exec_destroy) result;
        result)

  let launch (Exec { exec; destroyed; captured_lifetimes = _ } as exec_value) stream =
    check_freed ~func:"Graph.launch" [ ("exec", destroyed) ];
    check "hip_graph_launch" @@ Hip.hip_graph_launch exec (live_stream ~func:"Graph.launch" stream);
    (* Retaining [exec_value] until the stream synchronizes (mirroring [Stream.launch_kernel]'s
       argument retention) keeps the GC finalizer from destroying the executable graph — and,
       through it, the captured operations' resources — while the launch is still pending. *)
    stream.args_lifetimes := Remember exec_value :: !(stream.args_lifetimes)
end
