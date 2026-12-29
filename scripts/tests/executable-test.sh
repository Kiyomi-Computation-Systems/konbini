#!/bin/sh
# The process tests of a built executable (ADR 0002, "Standalone checks";
# ADR 0015, "Heap size"). `make check-executable` builds the spine
# executable and runs this file against it:
#
#   sh scripts/tests/executable-test.sh build/konbini-spine
#
# `make check-full` runs only the search of the binary for the YAML reader,
# against the full executable:
#
#   sh scripts/tests/executable-test.sh --reader-search build/konbini-full
#
# The executable is copied out of the repository and run from an empty
# directory, with an environment of its own that holds nothing but the
# loader's path to the native libraries, which are the packaging's part.
# Checks name themselves, and the exit status is non-zero if any failed.
set -u

make=${MAKE:-make}
root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
reader_search_only=
if [ "${1:-}" = --reader-search ]; then reader_search_only=yes; shift; fi
exe_in_tree=${1:-}
case $exe_in_tree in
  /*) ;;
  *) exe_in_tree=$root/$exe_in_tree ;;
esac
if [ ! -x "$exe_in_tree" ]; then
  echo "executable-test: no executable at $exe_in_tree (make build PROFILE=...)" >&2
  exit 1
fi

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM
cp "$exe_in_tree" "$tmp/konbini"
mkdir "$tmp/empty"
exe=$tmp/konbini
pass=0
fail=0

ok()  { pass=$((pass + 1)); printf 'ok   %s\n' "$1"; }
bad() { fail=$((fail + 1)); printf 'FAIL %s\n' "$1" >&2; }

# run NAME [VAR=VALUE...] -- ARGUMENT...: run the executable from the empty
# directory with only the loader path and the given variables; leave its
# output in $tmp/out and $tmp/err and its status in $status.
run() {
  (
    cd "$tmp/empty" || exit 99
    set -- env -i "LD_LIBRARY_PATH=${LD_LIBRARY_PATH:-}" "$@"
    # Put the executable where the first "--" stands; a later one is an
    # argument of its.
    n=$#
    placed=no
    while [ "$n" -gt 0 ]; do
      a=$1; shift; n=$((n - 1))
      if [ "$a" = -- ] && [ "$placed" = no ]; then placed=yes; set -- "$@" "$exe"
      else set -- "$@" "$a"; fi
    done
    "$@" >"$tmp/out" 2>"$tmp/err" </dev/null
  )
  status=$?
}

expect_status() {
  if [ "$status" -eq "$2" ]; then ok "$1: exit status $2"
  else bad "$1: exit status $status, expected $2"; cat "$tmp/err" >&2; fi
}
expect_line() { # NAME FILE LINE-NUMBER TEXT
  got=$(sed -n "$3p" "$tmp/$2")
  if [ "$got" = "$4" ]; then ok "$1: line $3 of $2 is '$4'"
  else bad "$1: line $3 of $2 is '$got', expected '$4'"; fi
}
expect_empty() { # NAME FILE
  if [ -s "$tmp/$2" ]; then bad "$1: $2 is not empty"; cat "$tmp/$2" >&2
  else ok "$1: nothing on $2"; fi
}

# The binary holds no source reader: neither cl-libyaml's packages nor
# libyaml among its foreign libraries (Phase 2 plan, decision 17). The
# executable takes no form to evaluate, so its bytes are searched. A saved
# image holds a string as one byte or as four for each character; without its
# NUL bytes both read as text. Each mark is one that only loaded code holds,
# in the case it is held: the reader's package, a package of cl-libyaml and a
# function of libyaml. A system's definition names "cl-libyaml" without any
# of them.

# reader_marks FILE: print, one a line, each of the marks of the reader that
# the saved image FILE holds.
reader_marks() {
  tr -d '\000' <"$1" >"$tmp/text"
  for name in KONBINI.LIB.OPENAPI.SOURCE LIBYAML.PARSER yaml_parser_parse; do
    if LC_ALL=C grep -a -F -q -- "$name" "$tmp/text"; then printf '%s\n' "$name"; fi
  done
  rm -f "$tmp/text"
}

# search_for_reader: the search of $exe_in_tree, shown to find what is there.
search_for_reader() {
  tr -d '\000' <"$exe_in_tree" >"$tmp/text"
  holds() { LC_ALL=C grep -a -F -q -- "$1" "$tmp/text"; }
  if holds 'KONBINI.LIB.SQLITE' && holds 'sqlite3_libversion' && holds 'libsqlite3.so'; then
    ok 'the search of the binary finds its packages and foreign libraries'
  else bad 'the search of the binary does not find the names of konbini.lib.sqlite'; fi
  found=$(reader_marks "$exe_in_tree" | tr '\n' ' ')
  if [ -z "$found" ]; then ok 'the binary holds no source reader'
  else bad "the binary holds the source reader: $found"; fi
}

if [ -n "$reader_search_only" ]; then
  search_for_reader
  printf 'executable-test: %d passed, %d failed\n' "$pass" "$fail"
  [ "$fail" -eq 0 ]
  exit
fi

# --version: the version, the profile and the heap, with no source at hand.
run -- --version
expect_status version 0
if sed -n 1p "$tmp/out" | grep -Eq '^konbini [0-9]+\.[0-9]+\.[0-9]+-dev$'; then ok "version: line 1 is 'konbini X.Y.Z-dev'"
else bad "version: line 1 is '$(sed -n 1p "$tmp/out")'"; fi
expect_line version out 2 'profile: spine'
expect_line version out 3 'heap-mib: 1024'
expect_empty version err
expect_line version out 4 'revision: unknown'
if [ "$(wc -l <"$tmp/out")" -eq 4 ]; then ok 'version: four lines'; else bad 'version: not four lines'; fi

# The heap is baked at 1024 MiB and the runtime still takes its own option,
# wherever it stands; the option does not reach Konbini's parser.
run -- --dynamic-space-size 512 --version
expect_status 'heap option first' 0
expect_line 'heap option first' out 3 'heap-mib: 512'
run -- --version --dynamic-space-size 2048
expect_status 'heap option last' 0
expect_line 'heap option last' out 3 'heap-mib: 2048'

# No variable replaces the profile, and none stops a diagnostic.
run KONBINI_PROFILE=full PROFILE=full SEALED_POLICY=development \
    CL_SOURCE_REGISTRY=/nonexistent// ASDF_OUTPUT_TRANSLATIONS=/nonexistent HOME=/nonexistent \
    SBCL_HOME=/nonexistent -- --version
expect_status 'environment' 0
expect_line 'environment' out 2 'profile: spine'
expect_empty 'environment' err

# --help is Konbini's, not SBCL's.
run -- --help
expect_status help 0
expect_line help out 1 'Usage: konbini COMMAND'
expect_empty help err
if grep -qi 'sbcl' "$tmp/out"; then bad 'help: names SBCL'; else ok 'help: does not name SBCL'; fi

# Nothing, an unknown command and SBCL's own options are usage errors: no
# caller reaches the core, the reader or the REPL.
check_usage() { # NAME ARGUMENT...
  name=$1; shift
  run -- "$@"
  expect_status "$name" 2
  expect_empty "$name" out
  if grep -q '^Usage: konbini COMMAND$' "$tmp/err"; then ok "$name: usage on standard error"
  else bad "$name: no usage on standard error"; cat "$tmp/err" >&2; fi
}
check_usage 'no argument'
check_usage 'unknown command' frobnicate
check_usage '--core' --core /nonexistent.core
check_usage '--eval' --eval '(progn (princ "EVALUATED") (terpri))'
check_usage '--load' --load /nonexistent.lisp
check_usage '--no-sysinit' --no-sysinit
check_usage '--end-runtime-options' --end-runtime-options --version
check_usage '--version with more' --version extra
run -- --eval '(with-open-file (s "made-by-eval" :direction :output))'
if [ -e "$tmp/empty/made-by-eval" ]; then bad '--eval: a form was evaluated'; else ok '--eval: no form is evaluated'; fi

check_usage 'a literal --' -- --version

# The runtime takes five options of its own, wherever they stand, and they
# do not reach Konbini's parser (ADR 0015 names two; SBCL 2.6.11 takes these).
# An SBCL that takes another would change the help text's list.
run -- --merge-core-pages --version --tls-limit 4096 --control-stack-size 4 --no-merge-core-pages
expect_status 'runtime options' 0
expect_line 'runtime options' out 2 'profile: spine'
for option in --dynamic-space-size --control-stack-size --tls-limit --merge-core-pages --no-merge-core-pages; do
  run -- --help
  if grep -q -- "^  $option" "$tmp/out"; then ok "help names $option"; else bad "help does not name $option"; fi
done

# A failure before Konbini's toplevel runs must end the process: no
# debugger prompt waits on an open standard input (ADR 0015: "a hung
# debugger prompt cannot occur"). Without the loader's path the native
# libraries are not found where they are the packaging's part, as in the
# Guix container; where the system supplies them the start succeeds. Either
# way the process must not wait.
mkfifo "$tmp/stdin"
sleep 30 >"$tmp/stdin" &
holder=$!
( cd "$tmp/empty" && exec env -i "$exe" --version <"$tmp/stdin" >"$tmp/out" 2>"$tmp/err" ) &
child=$!
waited=0
while kill -0 "$child" 2>/dev/null && [ "$waited" -lt 50 ]; do
  sleep 0.1; waited=$((waited + 1))
done
if kill -0 "$child" 2>/dev/null; then
  kill -9 "$child" 2>/dev/null
  bad 'a start with no library path waits on standard input'
else
  wait "$child"; status=$?
  if [ "$status" -eq 0 ] || [ "$status" -eq 1 ]; then ok "a start with no library path ends by itself (status $status)"
  else bad "a start with no library path ended with status $status"; fi
fi
kill "$holder" 2>/dev/null
wait "$holder" 2>/dev/null
rm -f "$tmp/stdin"

search_for_reader

# The search is sound both ways, shown on two scratch images. The library
# without its reader registers konbini.lib.openapi/source in ASDF, whose
# definition names cl-libyaml, and ASDF's registry is saved with an image:
# that is not the reader. With the reader loaded, the search finds it.
if [ -n "${SEALED:-}" ]; then
  for image in openapi openapi/source; do
    if ! (cd "$root" && "$SEALED" --non-interactive \
            --eval "(asdf:load-system \"konbini.lib.$image\")" \
            --eval "(sb-ext:save-lisp-and-die \"$tmp/scratch-image\")") \
         >"$tmp/out" 2>"$tmp/err" </dev/null || [ ! -s "$tmp/scratch-image" ]; then
      bad "the scratch image of konbini.lib.$image was not saved"; tail -5 "$tmp/err" >&2
      continue
    fi
    found=$(reader_marks "$tmp/scratch-image" | tr '\n' ' ')
    case $image:$found in
      openapi:) ok 'the search finds no reader in an image of konbini.lib.openapi' ;;
      openapi/source:'KONBINI.LIB.OPENAPI.SOURCE LIBYAML.PARSER yaml_parser_parse ')
        ok 'the search finds the reader in an image of konbini.lib.openapi/source' ;;
      *) bad "the search of an image of konbini.lib.$image found: ${found:-nothing}" ;;
    esac
    rm -f "$tmp/scratch-image"
  done
fi

# The build refuses test code in what it is about to save (ADR 0002,
# "Dependency-boundary checks": no Parachute in a profile's closure), and
# a refused build leaves no executable behind. It runs in a copy of the tree,
# as the executable was built (scripts/process-build.sh), whose cache holds the
# libraries compiled.
if [ -n "${SEALED:-}" ]; then
  if (cd "$root" && sh scripts/process-build.sh --run sh -c '
        "$0" --production --non-interactive --eval "(asdf:load-system \"parachute\")" \
          --load scripts/build.lisp --end-toplevel-options spine
        status=$?
        [ ! -e build/konbini-spine ] || echo "made an executable"
        exit $status' "$SEALED") >"$tmp/out" 2>"$tmp/err" </dev/null; then
    bad 'a build with Parachute loaded succeeded'
  elif ! grep -q 'holds test code: parachute' "$tmp/err"; then
    bad 'a build with Parachute loaded did not say why it stopped'; tail -5 "$tmp/err" >&2
  elif grep -qx 'made an executable' "$tmp/out"; then
    bad 'a refused build made an executable'
  else
    ok 'a build with Parachute loaded is refused and makes no executable'
  fi
fi

# A /fixture and a /conformance system are test code too, however they were
# loaded: the boundary checks read declarations, and this refusal is what
# catches a system that code loaded while the profile was built.
if [ -n "${SEALED:-}" ]; then
  for loaded in konbini.lib.identity/fixture konbini.lib.http/conformance; do
    if (cd "$root" && LOADED=$loaded sh scripts/process-build.sh --run sh -c '
          "$0" --production --non-interactive --eval "(asdf:load-system \"$LOADED\")" \
            --load scripts/build.lisp --end-toplevel-options spine
          status=$?
          [ ! -e build/konbini-spine ] || echo "made an executable"
          exit $status' "$SEALED") >"$tmp/out" 2>"$tmp/err" </dev/null; then
      bad "a build with $loaded loaded succeeded"
    elif ! grep 'holds test code:' "$tmp/err" | grep -q "$loaded"; then
      bad "a build with $loaded loaded did not name it"; tail -5 "$tmp/err" >&2
    elif grep -qx 'made an executable' "$tmp/out"; then
      bad "a build with $loaded loaded made an executable"
    else
      ok "a build with $loaded loaded is refused and makes no executable"
    fi
  done
fi

# Nothing was written beside it: no fasl, no cache, no core.
if [ -z "$(ls -A "$tmp/empty")" ]; then ok 'the working directory is still empty'
else bad "the working directory holds: $(ls -A "$tmp/empty")"; fi

# The executable is one file and carries its own runtime.
run -- --version
if [ "$status" -eq 0 ] && [ "$(ls -A "$tmp" | sort | tr '\n' ' ')" = 'empty err konbini out ' ]; then
  ok 'one file, copied alone, is enough'
else bad 'the copy needed more than itself'; fi

# An unknown profile fails before SBCL starts (ADR 0002: "Unknown profile
# names fail before compilation"). The stand-in for SBCL leaves a marker.
cat >"$tmp/fake-sbcl" <<FAKE
#!/bin/sh
touch "$tmp/sbcl-started"
exit 0
FAKE
chmod +x "$tmp/fake-sbcl"
for target in build repl; do
  for profile in Full nope '' 'spine"; touch '"$tmp"'/injected; echo "' 'konbini.app/spine' 'spine x' 'spine|full'; do
    rm -f "$tmp/sbcl-started"
    if (cd "$root" && SBCL=$tmp/fake-sbcl $make --no-print-directory "$target" PROFILE="$profile") \
         >"$tmp/out" 2>"$tmp/err" </dev/null; then
      bad "make $target PROFILE='$profile' exited 0"
    elif [ -e "$tmp/sbcl-started" ]; then
      bad "make $target PROFILE='$profile' started SBCL"
    elif [ -e "$tmp/injected" ]; then
      bad "make $target PROFILE='$profile' ran a command"
    elif ! grep -q 'PROFILE must be one of: spine' "$tmp/err"; then
      bad "make $target PROFILE='$profile' did not name the allowed profiles"
    else
      ok "make $target PROFILE='$profile' fails before SBCL starts"
    fi
  done
done
# The stand-in is what a known profile would have started.
rm -f "$tmp/sbcl-started"
(cd "$root" && SBCL=$tmp/fake-sbcl $make --no-print-directory build PROFILE=spine) >/dev/null 2>&1
if [ -e "$tmp/sbcl-started" ]; then ok 'make build PROFILE=spine starts the SBCL it is given'
else bad 'the stand-in for SBCL was not started for a known profile'; fi

printf 'executable-test: %d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
