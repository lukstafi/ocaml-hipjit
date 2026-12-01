let kernel =
  {|
extern "C" __global__ void saxpy(float a, float *x, float *y, float *out, size_t n) {
  size_t tid = blockIdx.x * blockDim.x + threadIdx.x;
  if (tid < n) {
    out[tid] = a * x[tid] + y[tid];
  }
}
|}

(* Without [--offload-arch], hiprtc targets the current default device -- and fails when no device
   is visible (e.g. inside opam's build sandbox, or on CI). Any architecture works here. *)
let arch = "--offload-arch=gfx1100"

(* hiprtc's built-in headers cover the HIP runtime basics only; other SDK headers such as
   hip/hip_fp16.h need the SDK's include directory, as every real user passes it (conf-hip exports
   HIP_PATH). A distribution install under /usr finds them on the default system path anyway. *)
let sdk_include =
  match Sys.getenv_opt "HIP_PATH" with
  | Some hip when Sys.file_exists (Filename.concat hip "include") ->
      [ "-I" ^ Filename.concat hip "include" ]
  | _ -> []

let () =
  let major, minor = Hiprtc.version () in
  assert (major >= 6 || (major = 0 && minor >= 0));
  Printf.printf "hiprtc version retrieved: %b\n%!" (major > 0);
  let code =
    Hiprtc.compile_to_code ~hip_src:kernel ~name:"saxpy.hip" ~options:[ arch; "-ffast-math" ]
      ~with_debug:true
  in
  let binary = Hiprtc.string_from_code code in
  Printf.printf "compiled code object: non-empty %b\n%!" (String.length binary > 0);
  (* Code objects are ELF files ("\x7fELF") on all HIP platforms. *)
  Printf.printf "code object is ELF: %b\n%!" (String.length binary > 4 && String.sub binary 1 3 = "ELF");
  (match Hiprtc.compilation_log code with
  | None -> Printf.printf "compilation log: none\n%!"
  | Some _ -> Printf.printf "compilation log: present\n%!");
  (* Check that compilation errors are reported as exceptions. *)
  (try
     ignore
     @@ Hiprtc.compile_to_code ~hip_src:"__global__ void bad() { syntax error; }" ~name:"bad.hip"
          ~options:[ arch ] ~with_debug:false
   with Hiprtc.Hiprtc_error { status; message = _ } ->
     Printf.printf "compilation error reported: %s\n%!"
       (Sexplib0.Sexp.to_string_hum @@ Hiprtc.sexp_of_result status));
  (* Include tracking: compile_to_code records nothing; compile_to_code_with_includes reports the
     headers the compiler actually read, resolved through the -I search path. The include
     directory has a space in its name to exercise the dependency-file unescaping. *)
  Printf.printf "plain compile tracks no includes: %b\n%!"
    (Hiprtc.included_files code = None);
  (* A fresh directory per run (concurrent runs must not share the header), whose name has a
     space; removed even if the compilation raises. *)
  let dir =
    let base = Filename.temp_file "hipjit include " "" in
    Sys.remove base;
    Sys.mkdir base 0o755;
    base
  in
  let header = Filename.concat dir "hipjit_test_header.h" in
  let cleanup () =
    (try Sys.remove header with Sys_error _ -> ());
    try Sys.rmdir dir with Sys_error _ -> ()
  in
  Fun.protect ~finally:cleanup (fun () ->
      let oc = open_out_bin header in
      output_string oc "#pragma once\n#define HIPJIT_TEST_SCALE 2.0f\n";
      close_out oc;
      let tracked =
        Hiprtc.compile_to_code_with_includes
          ~hip_src:
            ("#include <hip/hip_fp16.h>\n#include \"hipjit_test_header.h\"\n"
            ^ "extern \"C\" __global__ void scale(float *x) { x[threadIdx.x] *= HIPJIT_TEST_SCALE; }\n"
            )
          ~name:"scale.hip" ~options:((arch :: sdk_include) @ [ "-I" ^ dir ]) ~with_debug:false
      in
      (* Windows paths may come back with either separator and a different drive-letter case. *)
      let normalize f =
        if Sys.win32 then String.lowercase_ascii (String.map (function '\\' -> '/' | c -> c) f)
        else f
      in
      let ends_with ~suffix s =
        let n = String.length s and k = String.length suffix in
        n >= k && String.sub s (n - k) k = suffix
      in
      match Hiprtc.included_files tracked with
      | None -> Printf.printf "tracked includes: unavailable\n%!"
      | Some files ->
          Printf.printf "tracked includes: user header at its -I path: %b\n%!"
            (List.exists (fun f -> normalize f = normalize header) files);
          Printf.printf "tracked includes: HIP header hip_fp16.h: %b\n%!"
            (List.exists (ends_with ~suffix:"hip_fp16.h") files);
          Printf.printf "tracked includes: all exist, no duplicates: %b\n%!"
            (List.for_all Sys.file_exists files
            && List.length (List.sort_uniq compare files) = List.length files));
  Printf.printf "OK\n%!"
