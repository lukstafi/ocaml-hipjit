#!/usr/bin/env bash
# Usage: repeat-gpu-tests.sh [RUNS] [JOBS]   (default 20 and 4; inside the opam environment)
#
# Runs every GPU test RUNS times, JOBS at a time, because one pass of a test that depends on the
# garbage collector says little. It does not replace `dune runtest`.
#
# Covers every `executable` and `test` of test/dune but filter_output, each as dune runs it: in its
# build directory, its output through filter_output, then compared with test/<name>.expected. A test
# without that file has only its exit status for a verdict, and the summary says so.
#
# Fails when any run fails, differs from its golden, takes over 300 s, or leaves no verdict.
#
# Refuses, before it runs a test, what it would not repeat as dune does:
# - any system but Linux;
# - in test/dune, a word after a parenthesis that is not in `known` below (`tests`, `deps`,
#   `setenv`, ...), a string, or a `run` with arguments;
# - a golden that belongs to no test found;
# - a word other than `library`, `name` and `libraries` in a dune file below test/.
# It reads dune files only: a cram test would go unnoticed.
set -euo pipefail
cd "$(dirname "$0")/../.."

refuse() { echo "REFUSED: $*" >&2; exit 2; }

[ "$(uname)" = Linux ] || refuse "this is not Linux"
runs=${1:-20} jobs=${2:-4}
[[ $# -le 2 && $runs =~ ^[1-9][0-9]*$ && $jobs =~ ^[1-9][0-9]*$ ]] ||
  refuse "usage: repeat-gpu-tests.sh [RUNS] [JOBS], both at least 1"

known=' executable test name modules enabled_if <> libraries foreign_stubs language names'
known+=' rule alias action with-stdout-to pipe-stdout run diff '

# The stanzas of a dune file on one line, once each word after a parenthesis is one of those given.
read_dune() {
  local word stanzas
  ! grep -q '"\|#|' "$1" || refuse "$1 has a string or a block comment"
  stanzas=$(sed 's/;.*//' "$1" | tr -s '\n ' ' ' | sed 's/( /(/g')
  for word in $(grep -o '([^ ()]*' <<<"$stanzas" | tr -d '(' | sort -u); do
    [[ $2 == *" $word "* ]] || refuse "$1 has ($word ...)"
  done
  echo "$stanzas"
}

stanzas=$(read_dune test/dune "$known")
mapfile -t names < <(grep -oP '\(name \K[^ ()]+(?=\))' <<<"$stanzas")
[ "${#names[@]}" = "$(grep -oE '\((executable|test) ' <<<"$stanzas" | wc -l)" ] ||
  refuse "test/dune has an executable or a test without a plain name"
tests=() targets=() runnable='(run %{test})'
for name in "${names[@]}"; do
  [ "$name" = filter_output ] || tests+=("$name")
  targets+=("test/$name.exe") runnable+="(run ./$name.exe)"
done
while read -r run; do
  [[ $runnable == *"$run"* ]] || refuse "test/dune has $run"
done < <(grep -o '(run [^()]*)' <<<"$stanzas")
for golden in test/*.expected; do
  [[ " ${tests[*]} " == *" $(basename "$golden" .expected) "* ]] ||
    refuse "$golden belongs to no test"
done
while read -r dune; do
  read_dune "$dune" ' library name libraries ' >/dev/null
done < <(find test -mindepth 2 -name dune)

# By name, so that a test dune leaves out (HIPJIT_NO_GPU=true) is an error, not an old executable.
dune build --root . --build-dir _build -j "$jobs" "${targets[@]}"

out=$(mktemp -d)
bin=$PWD/_build/default/test
export out bin

run_one() {
  local test=$1 log=$out/$1.$2 verdict=ok
  (cd "$bin" && timeout -k 10 300 "./$test.exe") >"$log.out" 2>"$log.err" || verdict="exit status $?"
  "$bin/filter_output.exe" <"$log.out" >"$log.filtered" || verdict="filter_output failed"
  if [ "$verdict" = ok ] && [ -f "test/$test.expected" ]; then
    diff -u "test/$test.expected" "$log.filtered" >"$log.diff" || verdict="differs from its golden"
  fi
  echo "$verdict" >"$log.verdict"
}
export -f run_one

# The status is not read: the verdicts say more, and a run that left none counts as failed.
for i in $(seq "$runs"); do
  for test in "${tests[@]}"; do echo "$test $i"; done
done | xargs -P "$jobs" -L 1 bash -c 'run_one "$@"' run_one || true

failed=0
for test in "${tests[@]}"; do
  ok=0
  for i in $(seq "$runs"); do
    verdict=$(cat "$out/$test.$i.verdict" 2>/dev/null) || verdict="left no verdict"
    if [ "$verdict" = ok ]; then ok=$((ok + 1)); else echo "FAILED: $test, run $i: $verdict"; fi
  done
  [ -f "test/$test.expected" ] && by="golden" || by="exit status only"
  echo "$test: $ok of $runs ok ($by)"
  failed=$((failed + runs - ok))
done
echo "${#tests[@]} tests, $runs runs each: $failed failed"
if [ "$failed" != 0 ]; then
  echo "The outputs are in $out"
  exit 1
fi
rm -r "${out:?}"
