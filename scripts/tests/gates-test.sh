#!/bin/sh
# The wiring of the gates. Every check-* target of the Makefile is reached from
# `check` through prerequisites, or is named below with its reason; and the
# two places that build an image take their profile as an image-profile
# (Phase 2 plan, decision 23). The gates that must cover every profile take
# their names from the table. The two halves of `check` share no gate but the
# doctor, and CI runs both. `make check-scripts` runs this; it needs no SBCL.
#
#   gates-test.sh [ROOT]     ROOT holds the Makefile, scripts/ and .github/
set -uf

root=${1:-$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)}
fail=0
bad() { fail=1; printf 'FAIL %s\n' "$1" >&2; }

# The check-* targets `check` does not reach, each with its reason.
#   check-guix         runs on the host and enters the container, which
#                      `check` itself already runs in
#   check-guix-inside  the half of check-guix that runs in the container
exceptions='check-guix check-guix-inside'

# prerequisites TARGET: what stands after `TARGET:` on its line.
prerequisites() {
  awk -v target="$1:" 'index($0, target) == 1 && substr($0, length(target) + 1, 1) != "=" {
    line = substr($0, length(target) + 1); sub(/##.*/, "", line); gsub(/\\/, "", line); print line; exit }' "$root/Makefile"
}

# reach TARGET...: these targets and all that make runs for them, one a line.
reach() {
  reached=' '
  pending="$*"
  while [ -n "$pending" ]; do
    set -- $pending
    target=$1; shift
    pending="$*"
    case $reached in *" $target "*) continue ;; esac
    reached="$reached$target "
    pending="$pending $(prerequisites "$target" | tr '\n' ' ')"
    pending=$(printf '%s' "$pending" | sed 's/^ *//; s/ *$//')
  done
  printf '%s\n' $reached
}

reached=" $(reach check | tr '\n' ' ') "
targets=$(sed -n 's/^\(check-[a-z0-9-]*\):.*/\1/p' "$root/Makefile")
[ -n "$targets" ] || bad "the Makefile has no check-* target"
for target in $targets; do
  case $reached in *" $target "*) continue ;; esac
  case " $exceptions " in *" $target "*) continue ;; esac
  bad "make check does not run $target"
done

# The two halves of `check`, which CI runs as jobs of their own. Each gate that
# `check` names is run by exactly one of them, also through a prerequisite, but
# for the doctor, which is the first gate of each; and CI runs the two and no
# other part of `check`.
halves='check-processes check-tests'
named=" $(prerequisites check | tr '\n' ' ') "
for half in $halves; do
  case $named in *" $half "*) ;; *) bad "make check does not name $half" ;; esac
  set -- $(prerequisites "$half")
  [ "${1:-}" = doctor ] || bad "$half does not start with the doctor"
  for gate in "$@"; do
    case $named in *" $gate "*) ;; *) bad "$half runs $gate, which make check does not name" ;; esac
  done
done
for gate in $named; do
  case " doctor $halves " in *" $gate "*) continue ;; esac
  runners=
  for half in $halves; do
    reach "$half" | grep -qxF -- "$gate" && runners="$runners $half"
  done
  case $runners in
    '')      bad "no half of make check runs $gate" ;;
    ' '*' '*) bad "both halves of make check run $gate" ;;
  esac
done
workflow=$root/.github/workflows/ci.yml
# The values of the matrix's `target:`, and every make of a check by name.
matrix=$(sed -n 's/^        target: \[\(.*\)\]$/\1/p' "$workflow" | tr -d ' ' | tr ',' '\n' | sort | tr '\n' ' ')
[ "$matrix" = "$halves " ] || bad "the workflow runs [${matrix% }] and not [$halves]"
[ "$(grep -cxF '        run: make ${{ matrix.target }}' "$workflow")" = 1 ] ||
  bad "the workflow does not run the target of its matrix once"
grep -v '^ *#' "$workflow" | grep -q 'make check' &&
  bad "the workflow runs a check by name, outside its matrix"

# image_profile NAME TEXT: TEXT checks its profile as an image-profile only.
image_profile() {
  printf '%s\n' "$2" | grep -q 'checked-name\.sh"* image-profile ' ||
    bad "$1 does not check its profile with image-profile"
  printf '%s\n' "$2" | grep -q 'checked-name\.sh"* profile ' &&
    bad "$1 checks its profile with the profile kind"
}
image_profile 'docker-smoke' \
  "$(awk '/^docker-smoke:/ { on = 1; next } on && !/^\t/ { exit } on' "$root/Makefile")"
image_profile 'docker-image.sh build' \
  "$(sed -n '/^  build)$/,/;;$/p' "$root/scripts/docker-image.sh")"

# recipe TARGET: the recipe lines of TARGET, without the leading tab.
recipe() {
  awk -v target="$1:" 'index($0, target) == 1 { on = 1; next }
    on && !/^\t/ { exit } on { sub(/^\t/, ""); print }' "$root/Makefile"
}
# recipe_is TARGET LINE ...: the recipe of TARGET is exactly these lines, so
# that nothing names fewer profiles, or passes whatever happens.
recipe_is() {
  target=$1; shift
  [ "$(recipe "$target")" = "$(printf '%s\n' "$@")" ] ||
    bad "the recipe of $target is not the one that covers every profile"
}
# script_has SCRIPT LINE: SCRIPT holds LINE, by which it takes the profiles
# from the table.
script_has() {
  grep -qxF -- "$2" "$root/scripts/$1" ||
    bad "scripts/$1 does not take its profiles from the table"
}
recipe_is check-repl '@MAKE="$(MAKE)" sh scripts/tests/repl-test.sh'
script_has tests/repl-test.sh 'profiles=$(sh scripts/profile-names.sh) || exit 1'
script_has tests/repl-test.sh 'for profile in $profiles; do'
recipe_is check-standalone '@SEALED="$(SEALED)" sh scripts/tests/standalone-test.sh'
script_has tests/standalone-test.sh 'profiles=${asked:-$(sh "$root/scripts/profile-names.sh")}'
script_has tests/standalone-test.sh 'for profile in $profiles; do'
recipe_is check-openapi '@$(LISP) --load scripts/check-openapi.lisp </dev/null'
script_has check-openapi.lisp "(let ((faults (reduce #'+ (mapcar #'check-profile (profile-names)))))"
# Every profile has its executable built where no source remains, and
# check-standalone asks for each.
profiles=$(sh "$root/scripts/profile-names.sh") || bad 'no profile names'
for profile in $profiles; do
  recipe_is "process-build-$profile" "@MAKE=\"\$(MAKE)\" sh scripts/process-build.sh $profile"
  case " $(prerequisites check-standalone | tr '\n' ' ') " in
    *" process-build-$profile "*) ;;
    *) bad "check-standalone does not build the profile $profile" ;;
  esac
done

# The conformance lint kills a probe after +probe-time-limit+, and a real service's closure
# takes long to compile: a step without a limit compiles it first (MD-LIF-92).
closures=$(recipe lint | grep -nF '$(LISP) --load scripts/lint-closures.lisp' | cut -d: -f1)
lints=$(recipe lint | grep -nF '$(LISP) --load scripts/lint.lisp' | cut -d: -f1)
[ -n "$closures" ] && [ -n "$lints" ] && [ "$closures" -lt "$lints" ] ||
  bad "make lint does not compile the services' closures before its probes load them"

[ "$fail" -eq 0 ] && echo 'ok   every gate is wired, each in one half of check, and both image builds take an image-profile'
exit "$fail"
