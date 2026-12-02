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
run() { env -u HIP_PATH -u ROCM_PATH -u LD_LIBRARY_PATH PATH="$path" "$probe" | tr -d '\r'; }

echo "== HIP_PATH unset, SDK off PATH"
run | tee probe.out
grep -qx 'hiprtc call: ok' probe.out
grep -qx 'hiprtc compile: true' probe.out
grep -qx 'HIP runtime available: true' probe.out

echo "== SDK hidden"
$sudo mv "$sdk" "$sdk.hidden-by-ci"
status=0
run > probe.out || status=$?
$sudo mv "$sdk.hidden-by-ci" "$sdk"
cat probe.out
test "$status" = 0
grep -qx 'hiprtc call: Library_not_found' probe.out
grep -qx 'hiprtc available: false' probe.out
grep -qx 'HIP runtime available: false' probe.out
rm -f probe.out
