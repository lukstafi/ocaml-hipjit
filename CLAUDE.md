# ocaml-hipjit architecture notes

Bindings to AMD HIP (`amdhip64`) and hiprtc, deliberately mirroring
[ocaml-cudajit](https://github.com/lukstafi/ocaml-cudajit) so that code written against `cudajit`
(e.g. OCANNL's CUDA backend) ports nearly 1:1.

## Layout

- `hip_ffi/`, `hiprtc_ffi/`: low-level FFI. Types via the dune `ctypes` stanza
  (`type_description` only: generated from the headers, nothing linked, no pkg-config);
  `bindings_types.ml` is a `Types (T : Ctypes.TYPE)` functor (enums via `T.constant` + `T.enum`
  with an `*_UNCATEGORIZED of int64` catch-all, a partial binding of `hipDeviceProp_t`, and
  `HIP_VERSION_MAJOR/MINOR`). Functions: `bindings.ml` is a `Functions (F : Ctypes.FOREIGN)`
  functor, instantiated by the hand-written `c.ml` with `Hipjit_loader.Foreign`, which resolves
  each symbol at its first call through libffi. Consumers use `Hip_ffi.C.Functions` and
  `Hip_ffi.Types_generated`.
- `loader/` (`hipjit.loader`, `Hipjit_loader`): loads `amdhip64` / `hiprtc` at first use (never
  linked: an executable linking hipjit must start without them -- OCANNL links hipjit for an
  optional backend, ahrefs/ocannl#1349). Search: Windows system DLL search first for the runtime
  only (driver's System32 copy), then runtime `HIP_PATH`, the build-time `HIP_PATH` (baked into
  `Build_config`; on Windows the conf-hip-config junction), on Windows every
  `%ProgramFiles%\AMD\ROCm\<ver>\bin` newest first, then the system's default search. Accepts only
  the build's HIP major (struct layouts); on Windows any `hiprtc<MM><mm>.dll` minor. Loads by full
  path with `LOAD_WITH_ALTERED_SEARCH_PATH` (sibling imports: hiprtc-builtins, rocm_kpack) and
  preloads sibling `amd_comgr*.dll` (the stack loads comgr by bare name, which matches an
  already-loaded module). Failure: `Library_not_found` (re-exported by `Hip`/`Hiprtc`), not cached.
  On glibc, `dlopen` runs with `stdout`/`stderr` temporarily set to glibc's own streams
  (`_IO_2_1_stderr_`, under a C mutex): ROCclr copies `stderr` at static init and its exit handler
  `fclose`s the copy if `stderr` changed since, so a stream the program installed before the first
  HIP call (OCANNL redirects the C stderr) would be freed at exit while in use -> heap corruption
  (0.3.0.2). Loading at first use runs static initializers in the program's current state, not
  the startup state they were written for: suspect that first for any new 0.2.0-vs-0.3 difference.
- `gen_symbols/`: build-time tool writing each ffi library's `symbols.c`, mapping every
  `F.foreign "name"` in `bindings.ml` to the symbol the headers declare (`#name` after macro
  expansion): HIP 6+ `#define hipGetDeviceProperties hipGetDevicePropertiesR0600`, and a `dlsym`
  of the plain name returns the old-layout function. Any new binding is covered automatically
  (`C.symbol`), and listed by `C.symbol_table` for `test_no_device/bound_symbols`.
- `src/`: the public API. `Hiprtc` mirrors `Nvrtc` (difference: hiprtc emits a binary code object,
  so `compile_to_code`; hiprtc's built-in headers cover only the runtime basics, so headers such
  as `hip/hip_fp16.h` need `-I<HIP_PATH>/include` except under a `/usr` install).
  `Hip` mirrors `Cuda`: same `check`/exception error model with `hip_call_hook`, `Gc.finalise`
  resource management, `freed` atomic-bool use-after-free guards, `Delimited_event` + per-stream
  `args_lifetimes`/`owned_events` bookkeeping.

## HIP vs CUDA differences encoded here

- `hipDeviceptr_t` is `void*` on AMD; the OCaml-side representation stays `Unsigned.uint64`
  (`memptr`) for offset arithmetic, converted at the FFI boundary
  (`voidp_of_memptr`/`memptr_of_voidp`).
- Device attributes come from one `hipGetDeviceProperties` call (partial struct binding) instead
  of many `cuDeviceGetAttribute` calls. `gcn_arch_name` (e.g. "gfx1151") is what hiprtc's
  `--offload-arch=` expects.
- Peer memcpy takes device ordinals, not contexts.
- `hipCtx*` APIs are deprecated on AMD (bound anyway; `-Wno-deprecated-declarations`);
  `Context.synchronize` uses `hipDeviceSynchronize`, `Context.set_limit` uses `hipDeviceSetLimit`.
- Events have no CUDA "external" flags; `release_stream` needs no context switching (HIP tracks
  the event's device internally).
- A stream's allocation must not hold the stream (a launch makes the stream hold the allocation):
  its finalizer holds only the stream's `Gate`. It calls `hipFreeAsync` while the handle exists and
  `hipFree` once `Stream.destroy` has drained the stream; `Stream.mem_free` does the same.
  ROCm 7.1's `hipFree` does not wait for pool memory, whatever its documentation says, and its
  `hipFreeAsync` dereferences a destroyed stream. An unreleased `Delimited_event` does hold its
  stream, whose finalizer destroys the event; that plain cycle is collected, as no finalizer closure
  is part of it.
- A finalizer of the program can destroy a stream at any allocation, also of a HIP call's arguments.
  So the handle is private to `Gate`, which lends it for one call (`Gate.hold`) and has HIP destroy
  the stream only when nobody holds it. Every operation goes through `with_live_stream`, which raises
  once destruction starts, or through `enqueue` if it queues work: a destruction during the call can
  have synchronized the stream before the work was queued, so `enqueue` then does it again, and
  `Gate.is_drained`, which lets `hipFree` run, asks for a synchronization after the last work. An
  exception can come at any call, not only at an allocation, so this bookkeeping is made to be
  repeated: do not count what has to balance. Check the status after
  the hold, not in it, so that a hook which destroys the stream has HIP do it at once.
  Between HIP's answer to a constructor and its `own_created`, add no allocation: a finalizer that
  raises there loses the resource.
- A delimited event has a reader-writer lock in C (`hip_ffi/event_stubs.c`): a call on the event
  holds it shared over the test of the released mark and the HIP call, a release holds it exclusively
  and sets the mark right after HIP's answer. It is only held without the runtime lock and with no
  OCaml code running, so no finalizer can wait for its own thread, and `Gate` and the capture stubs
  never wait for it. Every HIP call on a delimited event goes through `on_event`, and a rollback of
  `record` through the same release. Not a use count: with one (#56) a destruction that HIP refused
  could lose the event. Here the event is just unreleased. A synchronization releases the events its
  stream had before it, so read the list first; the list changes only by compare-and-set.
- A finalizer's release goes through `finalize`. While `open_captures` is not zero, it attaches
  itself to the value again with `Gc.finalise` and leaves it to a later collection: HIP refuses most
  releases during a graph capture, and ROCm 7.1 refuses `hipFreeAsync` whichever thread captures in
  whichever mode. Never queue the releases for the end of the capture: another finalizer can make a
  waiting value reachable again, and a release outside a finalizer can be interrupted by one that
  begins a capture. (Not covered, with or without captures: the program's `Gc.finalise` function
  that saves a value in the very collection that releases it. `hip.mli` warns of it. Modules are
  covered: they are unloaded from `Gc.finalise_last`, whose closure must hold only a copy of the
  handle.) Every way out of a capture must reach `retire_captures` (`Graph.end_capture`, or
  `Gate.leave` once the driver destroyed the stream), and only one may count a capture off. So
  nothing that allocates comes
  between HIP's answer to a begin or an end and its counting, or a finalizer could raise, end the
  capture or destroy the stream there: both are C stubs, and `Hip_ffi.C` runs `count_capture` and
  `uncount_capture` next to them. The same goes for `Gate.leave`, from the exit of the last user of
  the handle to `retire_captures`, hence the stub `hip_ffi/destroy_stream_stubs.c`, whose arguments
  `Stream.create` prepares. `Atomic.incr` and `Atomic.decr` allocate in OCaml 5.5: use
  `Atomic.fetch_and_add` in such places. A capturing stream's own finalizer never waits, since only it can
  still end that capture; `exempt` asks for that at each finalization, as a waiting stream can be
  captured on. A release can run on another thread than the one that dropped the value, so it must
  not depend on the current device (default stream memory uses `Stream.free_on_default_stream`) or
  context stack (context finalizers use `quietly`, which never waits, as does any clean-up that is
  not a finalizer's).
- After `hipStreamEndCapture` returns `hipErrorStreamCaptureInvalidated`, ROCm 7.1 keeps the stream
  marked as invalidated, and streams that joined the capture as capturing: all work and frees on them
  are refused. An empty capture clears the marks, before a release that waited can run. The C stub
  `hip_ffi/end_capture_stubs.c` makes all the calls under the runtime lock, so that no finalizer or
  thread of the domain can reach the empty capture. (`hip_ffi/begin_capture_stubs.c` keeps it too; every other HIP call releases it.) A
  binding of a function that registers a host callback would need its no-deadlock argument checked.
- After `hipErrorStreamCaptureUnjoined` the stream stays marked as capturing, so that the empty
  capture is refused too, until a refused `hipStreamQuery` marks it as invalidated. The same stub
  makes that call first. `hipStreamSynchronize` marks it too, but would wait, under the runtime lock,
  on a HIP that does not refuse it. Until the repair, `hipMallocAsync` and `hipFreeAsync` on the
  stream crash (the capture's graph is gone), so it must come before any release that waited.
- `hipStreamDestroy` forgets a `GLOBAL` or `THREAD_LOCAL` capture for the whole process and the
  calling thread, but not in the thread-local list of the thread that began it (ROCm 7.1). That list
  keeps the dangling stream, and each call that checks it there is refused and writes the stream's
  capture status through it. No HIP call reaches another thread's list, or removes the entry once the handle
  is gone, so this is documented (`Graph.begin_capture`), not repaired. A finalizer that waited for
  the capturing thread would keep the capture open for every thread, and for good if that thread has
  ended or never runs a finalizer again.
- `hipFreeAsync` takes the NULL stream as the current device's, whatever the memory's device is, so
  `Stream.free_on_default_stream` (explicit frees and finalizers) makes current the device that
  `hipPointerGetAttribute` names: the one `hipFreeAsync` itself uses to find the memory's pool.
  The C stub `hip_ffi/free_on_own_device_stubs.c` makes all the calls, so that no OCaml exception (a
  finalizer's, at an allocation) can leave the wrong device current or the `freed` flag wrong.
- `hipFreeAsync` and `hipMallocAsync` on the NULL stream crash during any graph capture (NULL
  dereference; ROCm 6.4.0 to 7.2.4, gfx1102). An explicit call is documented (`Stream.mem_free` in the
  `.mli`), not guarded: the binding knows only the captures it started.
- A constructor hands its driver call's status to `own_created`, which runs the hook and releases the
  new resource if the hook raises. Unlike in cudajit, no such release needs a context: ROCm 7.1 finds
  the device from the handle or pointer. The exception would be `hipFreeAsync` on the default stream,
  which is the current device's, so `Stream.mem_alloc` rolls that back with `hipFree`.
  A context is the device, and `hipCtxDestroy` pops the thread's top context if it is the same
  device's, whoever pushed it, but leaves the current device alone: the `.mli` of `Context.create`
  says what that does to the caller's stack, also from the finalizer. HIP cannot list the stack
  without emptying it, which would expose it to finalizers.
- `hipDevicePrimaryCtxReset` and `hipDevicePrimaryCtxRelease` only return success on AMD, so
  clean-ups need no guard against a reset, unlike in cudajit (its #71). `hipDeviceReset` does destroy
  everything: binding it would need that guard.
- Most `hipModuleLoadDataEx` JIT options are ignored by the AMD runtime (kept for compatibility).

## SDK discovery (delegated to conf-hip)

SDK discovery lives in the `conf-hip` / `conf-hip-config` opam packages (mirroring `conf-cuda` /
`conf-cuda-config`), which `hipjit` depends on — not in this repo. Their opam files live in the
opam-repository submission (locally: `~/opam-repository`, branch `hipjit-0.3.0`); until merged
there they must be pinned from that checkout (see README). Their two-layer split:

- `conf-hip-config` (discovery): resolves the SDK prefix and writes `conf-hip-config.config`
  exposing `%{conf-hip-config:hip_path}%`. On Unix from `HIP_PATH`, then `ROCM_PATH`, then
  `/opt/rocm` or the distro layout `/usr` (whichever has `include/hip/hip_runtime_api.h`); on
  Windows a PowerShell `build:` resolves `HIP_PATH` from the environment, then the registry (HKLM
  Session Manager Environment), then the newest `C:\Program Files\AMD\ROCm\*`, and creates an NTFS
  junction `%LOCALAPPDATA%\hip_path_link` to dodge spaces in paths (ocaml/ocaml#13917) — `hip_path`
  is that junction (forward-slashed, usable by both clang `-I` and `PATH`), re-pointed if the
  resolved SDK changes.
- `conf-hip` (env + verify): compile-probes `hip/hip_runtime_api.h` + `hip/hiprtc.h`, then via
  `setenv` exports `HIP_PATH = %{conf-hip-config:hip_path}%` and prepends `%{...}%/bin` to `PATH`
  (the HIP-specific addition: AMD's Windows installer, unlike NVIDIA's, does not put the SDK bin on
  PATH, and the hiprtc DLLs live there).

So `HIP_PATH` (the junction) is present in the opam environment at build time; at run time the
loader no longer needs it (nor `PATH`). The ffi dune files read `%{env:HIP_PATH}/include` for `-I`;
nothing links the HIP libraries. `-D__HIP_PLATFORM_AMD__` is required.
GCC >= 14 needs `-Wno-incompatible-pointer-types` (ctypes cannot express `const`). Building from a
clone requires the opam environment loaded (`eval $(opam env)`) so `HIP_PATH` is set.

## Provenance (`Hip.Provenance`, `Hiprtc.compile_to_code_with_includes`)

For cache keys that must change when any input to kernel timing changes (ahrefs/ocannl#1026).
`hipDriverGetVersion` returns `HIP_VERSION` on AMD, so driver identity comes from elsewhere:
Linux `/proc/sys/kernel/{osrelease,version}`, `/sys/module/amdgpu/{version,srcversion}`, and per
device `/sys/bus/pci/devices/<domain:bus:dev>.0/{vbios_version,fw_version/*}`; Windows the display
device class registry key (C stub). Loaded libraries come from `dl_iterate_phdr` /
`EnumProcessModules` in `src/hipjit_provenance_stubs.c`; on Linux each object's path is the one
`/proc/self/maps` records for its first PT_LOAD address, reported only while `stat` of that path
matches the mapping's device+inode (a library replaced by an upgrade after loading is omitted, not
reported under the new file's path). Filtered by basename into components;
distro comgr links `libLLVM.so.N` dynamically, so `llvm` is a component. comgr is `dlopen`ed by
hiprtc on first compile. Included headers come from clang's dependency file
(`-Xclang -dependency-file <tmp> -Xclang -MT -Xclang <target> -Xclang -sys-header-deps`, forwarded
through comgr; plain `-MD -MF` is ignored by hiprtc); comgr's ephemeral copies (the source and
built-in headers in its temp dir) are dropped by an existence check. With comgr's cache on (default
from ROCm 7.2) clang compiles a preprocessed `.hipi` temporary, so the dep file names only that (a
cache hit writes nothing): the result is `None` unless the program's own input file is listed;
`AMD_COMGR_CACHE=0` restores it (the tests set it). hipjit never mutates the process environment
(other threads may be in comgr's `getenv`). Contract: never raise; missing
metadata contributes no entries. `compile_to_code` keeps its all-labeled signature (an optional
argument there would be unerasable), hence the separate `compile_to_code_with_includes`.

## Testing

CI (`.github/workflows/ci.yml`) has no GPU: every job runs with `HIPJIT_NO_GPU=true` (build +
`test_no_device`), with SDK discovery done by the pinned conf packages (no `HIP_PATH` set). Jobs:
AMD's apt packages under `/opt/rocm` (runtime via apt, `hip-dev` headers unpacked by hand to avoid
the multi-GB `rocm-llvm`; ROCm 6.4 on OCaml 4.13, 7.2 on 5.4); Ubuntu 26.04's distribution ROCm
under `/usr` in a container; Windows with a cached subset of TheRock's tarball unpacked under
`C:\Program Files\AMD\ROCm\7.14` (exercises the directory scan and the junction). The conf
packages are pinned from `lukstafi/opam-repository` branch `hipjit-0.3.0` until they are in
opam-repository. AMD's packages do not register `/opt/rocm/lib` with the loader, which is why the
loader searches the build-time SDK. `.github/scripts/sdk-probe.sh` (AMD-package and Windows jobs)
runs `test_no_device/sdk_probe` with `HIP_PATH` unset and the SDK off `PATH` (must still find and
compile), then with the SDK directory moved away (must start; hiprtc raises `Library_not_found`).

- `test_no_device/`: no GPU needed (pass in opam's sandbox and on CI). `saxpy_code`: hiprtc only,
  incl. header tracking through a fresh `-I` directory whose name contains a space; every compile
  passes an explicit `--offload-arch` (without one hiprtc targets the current device and fails
  when none is visible). `provenance_no_device`: loaded libraries and driver identity, never
  calling `hipInit`.
- Stay compatible with the declared minimum OCaml (4.13): no `In_channel`/`Out_channel`.
- `test_no_device/bound_symbols`: looks up (never calls; no `hipInit`) the exported symbol of
  every `F.foreign` in both `bindings.ml` files in the loaded library, via the `*_symbol_table`
  stubs `gen_symbols` emits and `Hipjit_loader.missing_symbols`, and prints any that are missing
  -- the link-time check lost with run-time loading. Also checks `hipGetDeviceProperties` maps to
  its `R0600` symbol on HIP 6+.
- `test_no_device/loader_search`: the loader's search order and failure on a fake library (empty
  files under a `HIP_PATH` the test sets). `sdk_probe`: both libraries found, a header-free compile.
- `test_no_device/two_devices` (Linux): frees on the default stream while another device than the
  memory's is current, on a stub HIP runtime with two devices (`two_devices_hip.c`), which the loader
  finds through `HIP_PATH`. No machine of ours has two AMD GPUs, so only this test shows that a free
  reaches the right device's stream. The stub has the functions that this test calls and is no
  general fake of HIP: do not grow it for other tests. A change to which HIP functions such a free or
  allocation calls has to be made in the stub too.
- `test_no_device/event_release` (Linux): a delimited event released at each allocation of each call
  on it, and while another thread is inside the HIP call, on a stub HIP runtime that counts misused
  events (`event_release_hip.c`): the real one may survive a misuse, and cannot be held in a call. A
  new call on a delimited event goes on its list. The rule on the other stub applies to this one.
- `test/`: GPU tests, skipped when `HIPJIT_NO_GPU=true`. Rules run each test with
  `filter_output.exe <test>`, which drops the `HIP Library Path:` banner that `amdhip64_*.dll`
  prints to stdout on load, and sends a failing test's stdout to stderr, because dune does not show
  what a failed action wrote to a file or a pipe. A new rule must do the same, naming the test with
  `%{exe:<test>.exe}`: dune does not build an argument `%{test}` first. The rules set no PATH (the
  loader finds the SDK).
- `.github/scripts/repeat-gpu-tests.sh [RUNS] [JOBS]` repeats every GPU test (20 runs, 4 at a time by
  default), for a change that a test depending on the collector must vouch for. It takes the list
  from `test/dune` and refuses a stanza form it does not know: teach it a new form there. It does not
  replace `dune runtest`.
- `test/test_provenance.ml` prints only machine-independent facts; run it with
  `HIPJIT_SHOW_PROVENANCE=true` to dump the actual libraries, driver and firmware values.
- `test/test_dropped_stream` (GPU): the clean-up calls HIP receives, in order, when a stream and
  its allocation are dropped, freed or destroyed in each combination. A case that launches a kernel
  checks that the kernel is running before it queues a free or an event after it, and that work is
  pending when the clean-up starts: a new such case must too.
- `test/test_destroyed_stream` (GPU): each operation that takes a stream raises on a destroyed one,
  with no HIP call, and completes before the destruction if the stream is destroyed during it, at each
  allocation in turn (`test_capture_releases` does that for the begin and end of a capture). A real
  finalizer cannot be made to run at each allocation, so only two operations are also tried with one,
  and the rest is done from `Gc.Memprof`'s callback. Its first pass destroys the
  stream inside a finalizer's free, which keeps the handle valid, so an unguarded operation is
  reported rather than crashing. A new operation taking a
  stream goes on its list. It sees calls through `hip_call_hook`, so a call that returns no status
  must be reported as `check "<name>" HIP_SUCCESS` (only `error_name`/`error_string` are exempt: the
  hook can call them).
- `test/test_unfinished_events` (GPU): the event counts of a stream while a kernel runs and after it
  ends. More events are pending than finished, so that counting the finished ones shows. Also when a
  hook of the count's query releases the event.
- `test/test_constructor_rollback` (GPU): the release calls HIP receives, in order, when the hook
  raises after each constructor's driver call. A new constructor goes on its list.
- `test/test_capture_releases` (GPU): the clean-up calls HIP receives for values collected during a
  graph capture, in each mode and for each way a capture ends, and that a value which another
  finalizer made reachable again meanwhile is as good as new. A new finalized type goes on its list.
  Also that the streams of an invalidated or unjoined capture are usable afterwards, that
  `Stream.destroy` is complete when an exception comes at any of its allocations, and that captures
  are counted right when one comes at any allocation of a begin or an end.
- `test/test_capture_queries` (GPU): what each call that asks about a stream or an event, or waits
  for it or for the device, does to an open capture, by mode, thread and stream. Its golden is HIP's
  behavior, not ours: if it differs on a new ROCm, change the list at `Graph.begin_capture` in
  `hip.mli` with it. A new such call goes on its list.
- `test/test_capture_threads` (GPU): what the thread that began a capture can do after the stream
  was destroyed, by mode, thread and way (explicit, handed over to a running free, or finalizer).
  Its golden is HIP's behavior too: if it differs on a new ROCm, change `Graph.begin_capture` and
  `Stream.destroy` in `hip.mli` with it. Each case makes one refused call on a thread that
  then ends: more calls there have crashed HIP.
- `test/test_primary_ctx_reset` (GPU): values of every kind survive `Device.primary_ctx_reset` and
  the last `Device.primary_ctx_release`, and their clean-ups reach HIP and spare newer memory: by
  finalizers, except for the delimited event and the stream, which are released explicitly. If it
  fails on a new ROCm, clean-ups need cudajit's guard.
- `test/test_dropped_bigarray` (GPU): each host copy, on the last use of its bigarray and with a
  collection at every allocation, keeps the bigarray until the HIP call has returned. OCaml 5.0 to
  5.2 lack `Gc.Memprof`: there it only runs the copies.
- `test/test_dropped_pointer` (GPU): the same for the device pointer of each operation that takes
  one (a new such operation goes on its list), and a module stays loaded while it, its function or
  its global's pointer is reachable, also when a finalizer made that value reachable again. Its
  pointers are to a global of a module that the test keeps, so a failing case touches no freed
  memory. `test/support` holds what the tests share.
- `test/test_event_domains` (GPU, OCaml 5): two domains use and release the same delimited events at
  once, also those of a stream that one of them destroys. Where they meet is left to chance.
- `test/std_streams` (GPU: the `fclose` needs `hipInit`): installs a `fopencookie` C stderr,
  initializes HIP, restores glibc's stream; an extra output line means the runtime closed the
  program's stream at exit.
- The GPU saxpy test verifies compile → load → launch → copy-back end to end; its device
  attributes check (`gcnArchName`) catches a wrong `hipGetDeviceProperties` symbol.
