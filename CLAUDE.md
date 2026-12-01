# ocaml-hipjit architecture notes

Bindings to AMD HIP (`amdhip64`) and hiprtc, deliberately mirroring
[ocaml-cudajit](https://github.com/lukstafi/ocaml-cudajit) so that code written against `cudajit`
(e.g. OCANNL's CUDA backend) ports nearly 1:1.

## Layout

- `hip_ffi/`, `hiprtc_ffi/`: low-level FFI via the dune `ctypes` stanza (build-time stub
  generation, no pkg-config). Each has `bindings_types.ml` (a `Types (T : Ctypes.TYPE)` functor:
  enums via `T.constant` + `T.enum` with an `*_UNCATEGORIZED of int64` catch-all, plus a partial
  binding of `hipDeviceProp_t`) and `bindings.ml` (a `Functions (F : Ctypes.FOREIGN)` functor).
  Consumers use `Hip_ffi.C.Functions` and `Hip_ffi.Types_generated`.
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

So `HIP_PATH` (the junction) is present in the opam environment at both build and run time. The ffi
dune files read `%{env:HIP_PATH}/include|lib|lib64` for `-I`/`-L`; Windows links
`amdhip64.lib`/`hiprtc.lib`, Unix `-lamdhip64`/`-lhiprtc`. `-D__HIP_PLATFORM_AMD__` is required.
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
opam-repository. AMD's packages do not register `/opt/rocm/lib` with the loader, so Unix links
embed `-Wl,-rpath,<HIP_PATH>/lib` (`hip-lib.txt` / `hiprtc-lib.txt`, read with `%{read-lines:}`).

- `test_no_device/`: no GPU needed (pass in opam's sandbox and on CI). `saxpy_code`: hiprtc only,
  incl. header tracking through a fresh `-I` directory whose name contains a space; every compile
  passes an explicit `--offload-arch` (without one hiprtc targets the current device and fails
  when none is visible). `provenance_no_device`: loaded libraries and driver identity, never
  calling `hipInit`.
- Stay compatible with the declared minimum OCaml (4.13): no `In_channel`/`Out_channel`.
- `test/`: GPU tests, skipped when `HIPJIT_NO_GPU=true`. On Windows the run rules prepend
  `<hip>/bin` to PATH (hiprtc DLLs live there; the HIP runtime itself loads from the driver's
  System32 copy) and pipe through `filter_output.exe` to drop the `HIP Library Path:` banner that
  `amdhip64_*.dll` prints to stdout on load.
- `test/test_provenance.ml` prints only machine-independent facts; run it with
  `HIPJIT_SHOW_PROVENANCE=true` to dump the actual libraries, driver and firmware values.
- `dune test` requires the hiprtc DLLs to be locatable; the GPU saxpy test verifies compile →
  load → launch → copy-back end to end.
