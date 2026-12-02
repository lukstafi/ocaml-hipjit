#!/bin/sh
# Usage: sdk-probe.sh <SDK directory to hide> [sudo]   (run from the repository root, after
# `dune build`, inside the opam environment)
#
# hipjit loads the HIP runtime and hiprtc at first use instead of linking them. Checks that
# test_no_device/sdk_probe.exe:
# 1. finds them, and compiles, with HIP_PATH unset and the SDK off PATH: through the SDK hipjit
#    was built against (on Windows the conf-hip-config junction), as when an executable is started
#    outside the opam environment;
# 2. still starts with the SDK hidden, its first hiprtc call raising Library_not_found.
set -eu
sdk=$1
sudo=${2:-}
probe=_build/default/test_no_device/sdk_probe.exe
path=$(printf '%s' "$PATH" | tr ':' '\n' | grep -viE 'hip_path_link|/rocm' | paste -sd: -)
# Runs the probe into probe.out (carriage returns stripped), setting $status to its exit status.
run() {
  status=0
  env -u HIP_PATH -u ROCM_PATH -u LD_LIBRARY_PATH PATH="$path" "$probe" > probe.raw || status=$?
  tr -d '\r' < probe.raw > probe.out
  cat probe.out
}

echo "== HIP_PATH unset, SDK off PATH"
run
test "$status" = 0
grep -qx 'hiprtc call: ok' probe.out
grep -qx 'hiprtc compile: true' probe.out
grep -qx 'HIP runtime available: true' probe.out

echo "== SDK hidden"
$sudo mv "$sdk" "$sdk.hidden-by-ci"
run
$sudo mv "$sdk.hidden-by-ci" "$sdk"
test "$status" = 0
grep -qx 'hiprtc call: Library_not_found' probe.out
grep -qx 'hiprtc available: false' probe.out
grep -qx 'HIP runtime available: false' probe.out
rm -f probe.out probe.raw
