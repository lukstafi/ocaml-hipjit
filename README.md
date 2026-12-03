# ocaml-hipjit: bindings to AMD HIP and hiprtc

OCaml bindings for AMD's HIP API: the GPU runtime (`amdhip64`) and the runtime compiler
(`hiprtc`). The package `hipjit` mirrors the API of
[ocaml-cudajit](https://github.com/lukstafi/ocaml-cudajit) (package `cudajit`), so code written
against `Cuda` / `Nvrtc` ports nearly 1:1 to `Hip` / `Hiprtc`.

The bindings cover devices, (primary) contexts, streams, events and delimited events, device
memory with sync/async copies and memsets, module loading, kernel launches, per-kernel attribute
and occupancy queries, graph capture and replay, runtime compilation of HIP C++ to GPU code
objects, and provenance queries identifying the actual software / driver / firmware stack (see
below).

See [CHANGES.md](CHANGES.md) for the release history.

## Structure

- `hipjit.hiprtc` (module `Hiprtc`): runtime compilation, analogous to cudajit's `Nvrtc`. One
  difference: hiprtc produces a binary code object rather than textual PTX, hence
  `compile_to_code` instead of `compile_to_ptx`.
- `hipjit.hip` (module `Hip`): the runtime/driver functionality, analogous to cudajit's `Cuda`.
  Differences: device pointers are `void*` on AMD (still with byte-offset arithmetic), peer copies
  take devices instead of contexts, contexts are deprecated in HIP (prefer
  `Hip.Device.set_current`, though `Hip.Context.get_primary` etc. work), and events lack CUDA's
  "external" flags.
- `hipjit.hip_ffi`, `hipjit.hiprtc_ffi`: the low-level ctypes bindings (types generated at build
  time from the headers by the dune `ctypes` stanza; functions called through libffi).
- `hipjit.loader` (module `Hipjit_loader`): loads the HIP runtime and hiprtc at first use; see
  below.

## Installation

Requirements:

- **Linux**: install [ROCm](https://rocm.docs.amd.com/) (or at least the HIP runtime and hiprtc),
  either AMD's packages under `/opt/rocm` or the distribution's (e.g. Ubuntu's `libamdhip64-dev`,
  under `/usr`); set `HIP_PATH` if the installation prefix is elsewhere.
- **Windows**: install the [AMD HIP SDK](https://www.amd.com/en/developer/resources/rocm-hub/hip-sdk.html).
  The installer sets the `HIP_PATH` environment variable. Both the 6.4 SDK (the newest for RDNA2
  GPUs and for Windows 10) and the 7.x SDKs are supported; with 6.4, the `Hip.Module.jit_option`s
  it does not know are passed to the runtime as newer SDKs number them, and it ignores them.

SDK discovery is delegated to the `conf-hip` opam package (and its helper `conf-hip-config`), a
dependency of `hipjit`, mirroring `conf-cuda` / `conf-cuda-config`. It resolves the SDK prefix
(`HIP_PATH`, `ROCM_PATH`, `/opt/rocm`, then `/usr`; on Windows `HIP_PATH`, the registry, then a
scan of `C:\Program Files\AMD\ROCm`), exports `HIP_PATH`, and prepends the SDK's `bin` directory
to `PATH` through opam's environment. On Windows it exposes the SDK through a space-free NTFS
junction `%LOCALAPPDATA%\hip_path_link` (clang's `-I` rejects spaces, and the SDK installs under
`C:\Program Files`).

> **Note.** `conf-hip` and `conf-hip-config` are submitted to the opam repository together with
> `hipjit`. Until they are merged there, pin them from a checkout of the submission branch:
>
> ```sh
> opam pin add conf-hip-config.1 <opam-repository>/packages/conf-hip-config/conf-hip-config.1
> opam pin add conf-hip.1 <opam-repository>/packages/conf-hip/conf-hip.1
> ```

Then: `opam install hipjit`. Load the opam environment (`eval $(opam env)`, or its PowerShell
equivalent) so that `HIP_PATH`/`PATH` are set before building from a clone (`dune build && dune test`).

### Loading the HIP libraries

`hipjit` does not link `amdhip64` or `hiprtc`: it loads each on the first call that needs it. An
executable linking `hipjit` therefore starts whether or not the libraries can be found -- which
matters to programs that link it only to offer an optional HIP backend -- and a missing library
surfaces as `Hip.Library_not_found` (the same exception as `Hiprtc.Library_not_found`) from that
call; `Hip.library_available ()` / `Hiprtc.library_available ()` check without raising. The search
order is:

1. on Windows, for the HIP runtime only, the system's DLL search (the AMD display driver installs
   the runtime matching it in `System32`);
2. the SDK named by `HIP_PATH` at run time (`lib`, or `bin` on Windows);
3. the SDK `hipjit` was built against (on Windows, the `conf-hip-config` junction, which follows
   the resolved SDK);
4. on Windows, every `%ProgramFiles%\AMD\ROCm\<version>\bin`, newest first;
5. the system's default search (`LD_LIBRARY_PATH` and the loader cache; `PATH` on Windows).

So no `PATH` or `LD_LIBRARY_PATH` setup is needed at run time. Only libraries of the major HIP
version `hipjit` was built against are accepted (its types come from that version's headers). On
Windows, where hiprtc's file name carries the minor version too (`hiprtc0701.dll`), any minor
version is accepted, so an SDK update within a major version does not break an installed `hipjit`.
After a major-version upgrade, rebuild it: `opam reinstall conf-hip-config`.

Tests that require a GPU are skipped when the environment variable `HIPJIT_NO_GPU=true`;
`test_no_device` only needs the hiprtc library, not a GPU.

## Provenance

On AMD, `Hip.driver_get_version` returns the HIP runtime's own version, and the ROCm components
(runtime, hiprtc, comgr, LLVM, HSA runtime, kernel driver, firmware) are often updated
independently of each other and of the version numbers the APIs report. For keying caches of
measurements such as kernel timings, `hipjit` reports what is actually in use:

- `Hip.Provenance.loaded_libraries`: the HIP-stack shared objects the loader actually selected
  (e.g. `libamdhip64`, `libhiprtc`, `libamd_comgr`, and the `libLLVM` a distribution's comgr links).
- `Hip.Provenance.driver`: kernel / display driver identity (Linux: kernel release and build,
  `amdgpu` module version and source checksum; Windows: the AMD display driver registry entries).
- `Hip.Provenance.device_firmware`: per-device VBIOS and firmware versions (Linux sysfs).
- `Hiprtc.compile_to_code_with_includes` / `Hiprtc.included_files`: the header files a
  compilation actually read, as resolved by the compiler (e.g. rocWMMA or SDK headers selected by
  `-I`), for fingerprinting.

None of these raise: unavailable metadata yields no entries.

## Example

See `test/saxpy.ml` for an end-to-end example: compile a kernel with `Hiprtc.compile_to_code`,
load it with `Hip.Module.load_data_ex`, copy data with `Hip.Stream.memcpy_H_to_D`, launch with
`Hip.Stream.launch_kernel`, synchronize with `Hip.Delimited_event` / `Hip.Stream.synchronize`.
`bin/properties.ml` dumps all devices' attributes.
