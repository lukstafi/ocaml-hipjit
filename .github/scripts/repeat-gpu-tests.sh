#!/usr/bin/env bash
# Usage: repeat-gpu-tests.sh [RUNS] [JOBS]   (default 20 and 4; inside the opam environment)
#
# Runs every GPU test RUNS times, JOBS at a time, because one pass of a test that depends on the
# garbage collector says little. It does not replace `dune runtest`.
#
# Covers every `executable` and `test` of test/dune but filter_output, each as dune runs it: in its
# build directory, by filter_output, its output then compared with test/<name>.expected. A test
# without that file has only its exit status for a verdict, and the summary says so.
#
# Fails when any run fails, differs from its golden, takes over 300 s, or leaves no verdict. Prints
# what each such run wrote, or how it differs, below the line that names it.
#
# Refuses, before it runs a test:
# - any system but Linux, and OCaml 4, for which dune does not build test_event_domains;
# - a stanza of test/dune that does not have, in full, one of the forms below: an executable, a
#   `test`, the rule that makes <name>.actual from <name>.exe, and the rule that compares
#   <name>.expected with it. Spacing and `;` comments are free; strings and block comments are not;
# - anything but such a `library` in a dune file below test/;
# - a golden that belongs to no test found.
#
# Does not check that an executable has both its rules, nor look for tests outside dune files (cram
# tests): that `dune runtest` runs a test at all is not this script's to say.
set -euo pipefail
cd "$(dirname "$0")/../.."

refuse() { echo "REFUSED: $*" >&2; exit 2; }

[ "$(uname)" = Linux ] || refuse "this is not Linux"
runs=${1:-20} jobs=${2:-4}
[[ $# -le 2 && $runs =~ ^[1-9][0-9]*$ && $jobs =~ ^[1-9][0-9]*$ ]] ||
  refuse "usage: repeat-gpu-tests.sh [RUNS] [JOBS], both at least 1"

# The forms of a stanza, as whole-line patterns over the text that `stanzas` prints. The
# back-references keep a rule from pairing one test with the executable or golden of another.
id='([a-z0-9_]+)'
no_gpu=' \(enabled_if \(<> %\{env:HIPJIT_NO_GPU=false\} true\)\)'
libraries='( \(libraries [^()]*\))?'
filter=' \(run \./filter_output\.exe %\{exe:\1\.exe\}\)'
library="\(library \(name $id\)$libraries\)"
executable="\(executable \(name $id\) \(modules \1\)($no_gpu)?"
executable+="( \(foreign_stubs \(language c\) \(names [^()]*\)\))?$libraries\)"
ocaml_5='( \(build_if \(>= %\{ocaml_version\} 5\.0\)\))?'
test="\(test \(name $id\) \(modules \1\)$ocaml_5$no_gpu$libraries"
test+=" \(action$filter\)\)"
output="\(rule$no_gpu \(action \(with-stdout-to $id\.actual"
output+="$filter\)\)\)"
compare="\(rule \(alias runtest\)$no_gpu \(action \(diff $id\.expected \1\.actual\)\)\)"

# The stanzas of dune file $1, one a line, with one space before each `(` and none by a `)`. All of
# its text is in some line, and each line must have one of the forms that follow, in full.
stanzas() {
  local file=$1 text form unknown
  shift
  ! grep -q '"\|#|' "$file" || refuse "$file has a string or a block comment"
  text=$(sed 's/;.*//' "$file" | tr -s '[:space:]' ' ' |
    sed 's/ *) */)/g; s/ *( */ (/g; s/ (\(library\|executable\|test\|rule\) /\n&/g' |
    sed 's/^ *//; /^$/d')
  unknown=$text
  for form in "$@"; do unknown=$(grep -vxE -- "$form" <<<"$unknown") || true; done
  [ -z "$unknown" ] || refuse "$file has a stanza of a form not known here: $unknown"
  echo "$text"
}

known=$(stanzas test/dune "$executable" "$test" "$output" "$compare")
mapfile -t names < <(sed -nE 's/^\((executable|test) \(name ([^()]*)\).*/\2/p' <<<"$known")
tests=() targets=()
for name in "${names[@]}"; do
  [ "$name" = filter_output ] || tests+=("$name")
  targets+=("test/$name.exe")
done
for golden in test/*.expected; do
  [[ " ${tests[*]} " == *" $(basename "$golden" .expected) "* ]] ||
    refuse "$golden belongs to no test"
done
while read -r dune; do
  stanzas "$dune" "$library" >/dev/null
done < <(find test -mindepth 2 -name dune)

# By name, so that a test dune leaves out (HIPJIT_NO_GPU=true) is an error, not an old executable.
dune build --root . --build-dir _build -j "$jobs" "${targets[@]}"

out=$(mktemp -d)
bin=$PWD/_build/default/test
export out bin

run_one() {
  local test=$1 log=$out/$1.$2 verdict=ok
  # filter_output is not under the timeout, so it still prints what a stopped test wrote.
  (cd "$bin" && ./filter_output.exe timeout -k 10 300 "./$test.exe") >"$log.out" 2>"$log.err" ||
    verdict="exit status $?"
  if [ "$verdict" = ok ] && [ -f "test/$test.expected" ]; then
    diff -u "test/$test.expected" "$log.out" >"$log.diff" || verdict="differs from its golden"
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
    if [ "$verdict" = ok ]; then ok=$((ok + 1)); continue; fi
    echo "FAILED: $test, run $i: $verdict"
    # A failed test's output is in .err (see filter_output).
    for part in err diff; do
      [ ! -f "$out/$test.$i.$part" ] || sed 's/^/    /' "$out/$test.$i.$part"
    done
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
