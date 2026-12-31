# Changelog

## [Unreleased]

### Changed

- The documentation says that `Stream.is_ready`, `Stream.synchronize`, and the `query` and
  `synchronize` of `Event` and `Delimited_event` can invalidate an open graph capture, also one that
  the stream or the event is no part of. `Graph.begin_capture` says when. The behavior is HIP's and
  has not changed (#54).

- The documentation says that `Context.synchronize` raises during a graph capture and invalidates
  every open capture of the process, in any mode and on any thread. The behavior is HIP's and has
  not changed (#73).

- The documentation of `Context` says that `Context.create` and `Context.pop_current` do not change
  the current device, unlike in CUDA, and that `Device.set_current` does. The behavior is HIP's and
  has not changed (#39).

- The documentation of `Graph.begin_capture` and `Stream.destroy` says that a capture in
  `GLOBAL` or `THREAD_LOCAL` mode must be ended before its stream is destroyed or dropped. If HIP
  destroys the stream on another thread than the one that began the capture, that thread can no
  longer allocate or free device memory, and each attempt writes to memory that HIP has freed. The
  other thread can be that of the finalizer, or of a free that was running when `Stream.destroy` was
  called. The behavior is HIP's and has not changed (#64).

### Fixed

- A `Delimited_event` can be released at any time during another call on it, by a finalizer of the
  program, by another thread or by another domain. HIP could use an event that it had just
  destroyed, or destroy it twice, and crash. A finalizer that raises during a release no longer hides
  that the event is destroyed. If HIP refuses to destroy an event, the event stays unreleased and is
  not forgotten. `Stream.synchronize` and `Context.synchronize` no longer release an event that was
  recorded after they had begun, whose work can still be pending (#67).

- `Stream.total_unreleased_unfinished_delimited_events` counts an event that `hip_call_hook` releases
  during its query as unreleased, and as unfinished if its work was pending. Such a pending event
  counted as unfinished but not as unreleased (#66).

- A finalizer of the program that raises during `Graph.begin_capture` or `Graph.end_capture` no longer
  leaves a capture counted as open after its end. From then on, finalizers released nothing for the
  rest of the process. This is fixed for native code only: bytecode can run a finalizer at any
  function call (#70).

- `Stream.destroy` destroys the stream also when a finalizer of the program raises during it. The
  exception could keep HIP from ever destroying the stream: if it was capturing, its capture stayed
  open, and HIP then refused allocations and frees. Or it could leave that capture counted as open,
  so that finalizers released nothing for the rest of the process. This is fixed for native code
  only: bytecode can run a finalizer at any function call (#57).

- HIP no longer receives the handle of a stream that a finalizer destroyed during the operation. An
  operation checked its stream first and allocated the arguments of the HIP call after that, where
  a finalizer of the program could call `Stream.destroy`. HIP then used a destroyed handle: it
  refused the call, crashed, or began a capture that nobody could end. The stream is now destroyed
  after the operation, which waits for the work it queued. The arguments of a launch are now retained
  also when `hip_call_hook` raises after it (#56).

- A module stays loaded as long as it, or one of its functions, can be reached. If another finalizer
  stored a `Module.t` or a `Module.func`, the module was unloaded all the same, and HIP then used a
  function that was gone (#52).

- What a finalizer cannot release during a graph capture is left to a later garbage collection, when
  no capture is open. The end of the last capture used to release it at once, also when another
  finalizer had made it reachable again, so memory could be freed while the program or the captured
  graph used it. A stream made reachable again and captured on kept all later releases waiting for
  good. `Graph.end_capture` and `Stream.destroy` no longer release what waited: the next collection
  that finds it does (#60).

- A finalizer that runs during `Graph.end_capture` or `Graph.begin_capture`, and that destroys the
  stream, ends its capture or raises, no longer upsets the count of open captures. When it came right
  after HIP had ended or begun the capture, what the garbage collector finalized during later
  captures could be released at once, which HIP refuses and which can invalidate the capture, or
  could never be released (#47).

- A stream can be used, or captured again, after `Graph.end_capture` raises
  `HIP_ERROR_STREAM_CAPTURE_UNJOINED`, and so can the other streams of the capture. HIP refused work
  on them, and stream-ordered allocations on every other stream of the device. A stream-ordered
  allocation or free on the stream itself crashed the process, also when a finalizer made it (#48).

- `Stream.mem_free Stream.no_stream` frees on the default stream of the device that the memory
  belongs to, and leaves the current device as it was. It used the current device's default stream:
  if that was another device, the memory could be reused while its own device still wrote to it. The
  finalizer of memory allocated on `Stream.no_stream` now finds the device in the same way, so
  `Stream.mem_alloc` no longer queries it. `hip_call_hook` hears of the calls after the last one
  (#36).

- A stream can be used, or captured again, after `Graph.end_capture` raises
  `HIP_ERROR_STREAM_CAPTURE_INVALIDATED`. HIP refused all further work on it, and the finalizers of
  memory allocated on it did not free that memory. `Graph.end_capture` now begins and ends an empty
  capture before it raises, and `hip_call_hook` hears of these calls (#35).

- A memset or a copy on the last use of a `Deviceptr` keeps the pointer alive until the HIP call
  returns, in `Deviceptr` and in `Stream`. A collection during the call could free the memory first,
  and HIP then used an address that was free or belonged to another allocation. A pointer from
  `Module.get_global` now retains its module, whose finalizer would unload the memory (#43).

- The third count of `Stream.total_unreleased_unfinished_delimited_events` is of the events whose work
  is still pending. It used to be of the unreleased events whose work had finished. The documentation
  of `hip_call_hook` now says that a query answered with `HIP_ERROR_NOT_READY` is reported as a
  success (#34).

- The host copies `memcpy_H_to_D` and `memcpy_D_to_H` of `Deviceptr` and `Stream` keep the bigarray
  alive until the HIP call returns. On its last use, a collection before the call could free the host
  memory, and a copy to the host then wrote into it. The documentation of the `Stream` copies now says
  how long the caller must keep the bigarray, also for a copy captured into a graph (#33).

- `Stream.get_device_id` reports its HIP call to `hip_call_hook`, as a success,
  since the call returns no status. The hook's documentation now says that the calls behind
  `error_name` and `error_string` are not reported (#27).

- What the garbage collector finalizes during a graph capture is not released before the last open
  capture has ended; #60 above says when it is. HIP refused such a release, which leaked the
  resource and could make `Graph.end_capture` fail with `HIP_ERROR_STREAM_CAPTURE_INVALIDATED`;
  memory allocated on `Stream.no_stream` crashed ROCm 7.1. This covers captures begun by
  `Graph.begin_capture`, on any thread and in any mode. Explicit releases are unchanged (#26).

- The finalizer of memory allocated on `Stream.no_stream` frees it on the default stream of the device
  that was current at the allocation. It used the device current at the collection (#26). After an
  explicit free it makes no HIP call (#25).

- The documentation now says that `Stream.mem_free` and `Stream.mem_alloc` on `Stream.no_stream` must
  not be called during a graph capture. HIP then crashes the process instead of returning an error,
  with every ROCm version tried, from 6.4.0 to 7.2.4 (#12).

- The documentation of `Context.create` now says that the garbage collector, too, can remove an entry
  of the caller's from the context stack when it destroys such a context, on whichever thread it
  runs. `Context.get_primary` does not have this problem (#24).

- The documentation of `Device.primary_ctx_reset` and `Device.primary_ctx_release` now says that they
  have no effect on the AMD platform. It said that the reset and the last release destroy what the
  primary context holds (#28).

- If `hip_call_hook` raises after a constructor's driver call succeeds, the new resource is
  released before the exception reaches the caller. It used to leak in `Context.create`,
  `Context.get_primary`, `Module.load_data_ex`, `Deviceptr.mem_alloc`, `Stream.mem_alloc`,
  `Event.create`, `Delimited_event.record`, `Graph.end_capture` and `Graph.instantiate`.
  `Delimited_event.record` also destroys its event when recording fails or the hook destroys the
  stream, and `Graph.end_capture` keeps the captured resources when its hook synchronizes the
  stream (#21).

- An operation on a destroyed stream raises `Use_after_free` instead of passing the dead handle to
  HIP, which ROCm 7.1 uses unchecked. This covers the functions of `Stream`, `Event`,
  `Delimited_event` and `Graph` that take a stream. `Stream.mem_free` still works: once
  the driver has destroyed the stream it uses `hipFree`, or keeps the memory if `Stream.destroy`
  could not synchronize the stream. `Stream.destroy` of `Stream.no_stream` is now a no-op (#20).

- A stream dropped after a launch without synchronizing is now collected, and so are its own
  allocations among the launch's arguments. They kept each other alive until the process ended.
  An allocation no longer keeps its stream alive, but an unreleased `Delimited_event` now does.
  Collecting an allocation after its stream was
  destroyed frees it with `hipFree` instead of passing the destroyed stream to HIP (#17).

- `Stream.destroy` attempts all cleanup before raising the first error, including
  synchronization errors. If HIP cannot confirm completion, outstanding arguments and
  graph executables stay alive for the rest of the process. A raising `hip_call_hook`
  after successful `Stream.create` now triggers immediate cleanup and restores the live count.

- Delimited events count as released before the `hip_event_destroy` hook runs, so a
  raising or reentrant hook can no longer cause a second destruction after success.

- `Stream.launch_kernel` raises `Invalid_argument` for grid and block dimensions
  or shared memory sizes outside the unsigned 32-bit range, before they can wrap.

- Stream, context, module, event and graph finalizers suppress all exceptions,
  including those from `hip_call_hook`.

- `Deviceptr.mem_free` and `Stream.mem_free` allow a retry when HIP returns an error.
  Under exclusive access, the new `Deviceptr.is_freed` distinguishes a refusal from a hook
  raising after success. Both allocation finalizers can retry a refused free and now
  contain driver errors and hook exceptions.

## [0.3.0] 2026-12-01

opam's `hipjit.0.3.0` is built from the tag `0.3.0.3` (2026-12-03). The tag `0.3.0.1` added the
first five entries under Changed below: the HIP libraries are loaded at first use rather than
linked, so that a program linking hipjit starts without them (#6). `0.3.0.2` adds the first entry
under Fixed, for a heap corruption at exit that this loading caused. `0.3.0.3` adds the second, for
building against AMD's Windows HIP SDK 6.4.

### Added

- `Hip.Provenance`: identity of the stack the process actually runs on, for keying caches of
  measurements (e.g. kernel timings) that independent component updates invalidate
  (ahrefs/ocannl#1026). None of these raise; unavailable metadata yields no entries.
  - `loaded_libraries` / `all_loaded_libraries`: the HIP-stack shared objects the process loader
    actually selected (`dl_iterate_phdr` on Linux, `EnumProcessModules` on Windows), with
    symlinks resolved -- `amdhip64`, `hiprtc`, `hiprtc-builtins`, `amd_comgr`, `llvm` (which a
    distribution's comgr may link dynamically), `hsa-runtime64`, `hsakmt`, `drm_amdgpu`, ...
  - `driver`: kernel / display driver identity. Linux: kernel release and build string, `amdgpu`
    module version (DKMS) and source checksum. Windows: the AMD display driver's registry entries
    (`DriverVersion`, `RadeonSoftwareVersion`, ...).
  - `device_firmware`: per-device VBIOS and firmware block versions (Linux sysfs).
- `Hiprtc.compile_to_code_with_includes` and `Hiprtc.included_files`: the header files a
  compilation actually read, as resolved by the compiler itself (through a clang dependency file
  forwarded via comgr), for fingerprinting headers such as rocWMMA's whose contents can change
  without any version number changing. `compile_to_code_result` gains the `included_files` field.
  With comgr's compilation cache on (the default from ROCm 7.2) the compiler cannot report the
  list, and `included_files` is `None`: set `AMD_COMGR_CACHE=0` for it.

### Changed

- `amdhip64` and `hiprtc` are no longer linked: they are loaded on the first call that needs them
  (new library `hipjit.loader`, module `Hipjit_loader`), so an executable linking hipjit starts
  whether or not they can be found -- e.g. a CPU-only OCANNL executable on Windows with a stale
  `PATH` (#6, ahrefs/ocannl#1349). A missing library raises `Hip.Library_not_found` (=
  `Hiprtc.Library_not_found`, with a printer listing every location tried) from that call;
  `Hip.library_available` / `Hiprtc.library_available` check without raising. Search order: on
  Windows the system's DLL search first for the HIP runtime (the driver's `System32` copy); then
  `HIP_PATH` at run time, the SDK hipjit was built against, on Windows every
  `%ProgramFiles%\AMD\ROCm\<version>`, and the system's default search. No `PATH` /
  `LD_LIBRARY_PATH` setup is needed at run time any more, and on Unix no run path is embedded.
- Only libraries of the HIP major version hipjit was built against are accepted. On Windows any
  hiprtc of that major version is (`hiprtc<MM><mm>.dll`), preferring the build's minor version and
  then the newest, so an SDK update no longer breaks an installed hipjit; a linked import library
  named one exact DLL.
- The function bindings go through libffi (`ctypes-foreign`, already a dependency) instead of
  generated C stubs; the types are still generated from the headers. Functions the headers rename
  by macro (from HIP 6, `hipGetDeviceProperties` is `hipGetDevicePropertiesR0600`) are looked up
  under their renamed symbol, recovered at build time by stringifying the names through the
  headers.
- `Hip.Provenance.loaded_libraries` loads the HIP runtime and hiprtc first (when found), so that
  they are reported whatever was called before.
- `Hipjit_loader.missing_symbols` checks that a library exports the symbols of given bindings
  without calling them; the device-free test `test_no_device/bound_symbols` uses it on every
  function bound for the HIP runtime and hiprtc, restoring the guarantee linking used to give.
- SDK discovery and the run-time `PATH` setup moved out of the build into the new opam packages
  `conf-hip-config` (discovery: `HIP_PATH`, `ROCM_PATH`, `/opt/rocm`, the distribution layout
  under `/usr`; on Windows also the registry and `C:\Program Files\AMD\ROCm`, via the space-free
  `%LOCALAPPDATA%\hip_path_link` junction, now re-pointed when the SDK changes) and `conf-hip`
  (verifies the headers; exports `HIP_PATH`, prepends its `bin` to `PATH`), mirroring
  `conf-cuda-config` / `conf-cuda`. `hipjit` depends on `conf-hip`; building from a clone needs
  the opam environment loaded so that `HIP_PATH` is set.
- `Hip.driver_get_version` documents that on AMD it returns `HIP_VERSION` (the runtime's version),
  not the kernel driver's; see `Hip.Provenance.driver`.

### Fixed

- (tag `0.3.0.2`) Heap corruption at exit, usually reported by glibc as `corrupted double-linked
  list`, in programs that assign the C `stderr` before their first HIP call and again after it
  (OCANNL does both). The HIP runtime copies `stderr` into its log stream when it loads, and once
  initialized its exit handler `fclose`s that copy if `stderr` has changed since. Loaded at first
  use, it copied the program's stream and freed it at exit while the program still used it. The
  HIP libraries now load while `stdout` / `stderr` are glibc's own streams, as they were when the
  libraries were linked and initialized before `main` (Linux with glibc). New GPU test
  `test/std_streams`.
- (tag `0.3.0.3`) hipjit builds against AMD's Windows HIP SDK 6.4, the newest Windows SDK for
  RDNA2 GPUs and for Windows 10 (SDK 7.x dropped both). Its headers lack five `hipJitOption`
  enumerators that Linux ROCm 6.4 and every 7.x SDK have (`PositionIndependentCode`,
  `MinCTAPerSM`, `MaxThreadsPerBlock`, `IRtoISAOptExt`, `IRtoISAOptCountExt`), and the bindings
  read every enumerator at build time. A build-time probe (`hip_ffi/config/discover.ml`) now
  defines each missing one with the value newer SDKs give it, and checks that value against the
  headers of every SDK that has it. With such an SDK, the corresponding `Hip.Module.jit_option`s
  are passed to a runtime that predates them, and the Windows 6.4 runtime ignores them, as it does
  most JIT options. The same holds for Linux ROCm 6.3 and older, whose headers have the same
  short enum (the enumerators arrived with Linux ROCm 6.4). Verified on the Windows HIP SDK 6.4
  (Radeon RX 7700S) and Linux ROCm 7.1 (Radeon 8060S), GPU tests included. New test
  `test_no_device/compat_old_sdk`.
- `test_no_device` now passes an explicit `--offload-arch`: without it hiprtc targets the current
  device and fails when none is visible (opam's build sandbox, CI). GPU tests are skipped under
  opam builds (`HIPJIT_NO_GPU=true` via `build-env`), since the sandbox hides `/dev/kfd`.
- Builds against a distribution-packaged ROCm under `/usr` (e.g. Ubuntu's `libamdhip64-dev`) are
  discovered without setting `HIP_PATH`.

## [0.2.0] 2026-08-06

### Added

- `Hip.Graph`: HIP graph capture and replay, mirroring cudajit's `Cuda.Graph`.
  Capture a stream's work with `Graph.begin_capture` / `Graph.end_capture`,
  instantiate the result with `Graph.instantiate`, and replay it with
  `Graph.launch`. Both the captured template and the executable graph retain the
  OCaml-side resources of the captured operations (kernels, and through them
  their modules, kernel parameters, device pointers), and a stream retains a
  launched exec until synchronized, so a replay cannot outlive the memory it
  reads.
- `Hip.Module.occupancy_max_active_blocks_per_multiprocessor`
  (`hipModuleOccupancyMaxActiveBlocksPerMultiprocessor`, the counterpart of
  CUDA's `cuOccupancyMaxActiveBlocksPerMultiprocessor`): the number of blocks of
  a given block size that can be resident on one compute unit, given the
  kernel's register and shared-memory demands. Takes the intended dynamic
  `?shared_mem_bytes` and an optional `?disable_caching_override` flag (which
  routes to the `...WithFlags` entry point).
- `Hip.Module.occupancy_max_potential_block_size`
  (`hipModuleOccupancyMaxPotentialBlockSize` = `cuOccupancyMaxPotentialBlockSize`):
  the `(min_grid_size, block_size)` pair maximizing potential occupancy for a
  kernel, with optional `?shared_mem_bytes` and `?block_size_limit`.
- `Hip.Module.get_function_attribute` (`hipFuncGetAttribute`) on linked kernels.
  The attribute of most interest to a code generator is
  `HIP_FUNC_ATTRIBUTE_LOCAL_SIZE_BYTES`, the kernel's private (scratch) segment
  per work-item: the runtime only validates the scratch budget at dispatch,
  where an over-budget kernel aborts the queue, so querying it after linking
  lets a caller decline the kernel before it is ever launched.

## [0.1.0] 2026-07-15

Initial release. Bindings to `libamdhip64` and `libhiprtc`, mirroring the API of
the `cudajit` package (module `Hip` for `Cuda`, `Hiprtc` for `Nvrtc`) so that
code written against cudajit ports nearly 1:1.

- `Hiprtc`: runtime compilation of HIP C++ to a binary code object
  (`compile_to_code`; hiprtc emits ELF rather than textual PTX, and ships its own
  built-in headers so no include path needs prepending).
- `Hip`: devices and their properties (from a single `hipGetDeviceProperties`
  call, including `gcn_arch_name` for hiprtc's `--offload-arch=`), primary
  contexts, device memory with synchronous and asynchronous copies and memsets
  (with byte offsets), module loading and kernel launches, streams with
  kernel-argument lifetime bookkeeping, and events including `Delimited_event`.
- Error handling by exception with a `hip_call_hook` for logging,
  `Gc.finalise`-based resource management, and use-after-free guards on freed
  device pointers.
- Build-time HIP SDK discovery on Unix (`HIP_PATH`, default `/opt/rocm`) and on
  Windows (environment, registry, then `C:\Program Files\AMD\ROCm`, via an NTFS
  junction to dodge spaces in paths). The opam package puts the SDK's `bin`
  directory on `PATH` through `setenv`, so the `amdhip64` / `hiprtc` DLLs are
  found once the opam environment is loaded.
