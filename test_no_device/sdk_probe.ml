(* Whether hipjit finds the HIP runtime and hiprtc, without a device. In the test suite both are
   found. CI also runs it (.github/scripts/sdk-probe.sh) with the SDK's bin directory off PATH and
   HIP_PATH unset -- they must still be found, through the SDK hipjit was built against, and a
   compilation must find comgr -- and with the SDK hidden: the executable must still start, and
   the first hiprtc call must raise Library_not_found. *)

let () =
  (* The first call into hiprtc, before anything else has loaded it. *)
  let call =
    match Hiprtc.version () with
    | _ -> "ok"
    | exception (Hiprtc.Library_not_found _ as exn) ->
        prerr_endline (Printexc.to_string exn);
        "Library_not_found"
  in
  Printf.printf "hiprtc call: %s\n%!" call;
  if call = "ok" then (
    (* hiprtc loads comgr at the first compilation. No headers: HIP_PATH may be unset. *)
    let result =
      Hiprtc.compile_to_code ~hip_src:"extern \"C\" __global__ void k(float *x) { x[0] = 1.0f; }"
        ~name:"k.hip" ~options:[ "--offload-arch=gfx1100" ] ~with_debug:false
    in
    Printf.printf "hiprtc compile: %b\n%!" (result.Hiprtc.code_length > 0));
  Printf.printf "hiprtc available: %b\n%!" (Hiprtc.library_available ());
  Printf.printf "HIP runtime available: %b\n%!" (Hip.library_available ())
