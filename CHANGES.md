# Changelog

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
