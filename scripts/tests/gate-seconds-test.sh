#!/bin/sh
# Tests for scripts/gate-seconds.sh and the line of the Makefile that puts it
# under the gates, both taken as they are into a small tree with gates of its
# own. Needs no SBCL. `make check-scripts` runs this.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
# The make that runs this hands its own flags down; the small tree's has none.
unset MAKEFLAGS MFLAGS MAKELEVEL
pass=0
fail=0
ok()    { pass=$((pass + 1)); printf 'ok   %s\n' "$1"; }
bad()   { fail=$((fail + 1)); printf 'FAIL %s\n' "$1" >&2; }
check() { said=$1; shift; if "$@"; then ok "$said"; else bad "$said"; fi; }

mkdir "$tmp/scripts"
cp "$root/scripts/gate-seconds.sh" "$tmp/scripts/" 2>/dev/null
{
  grep '^check check-tests check-processes: \.SHELLFLAGS = ' "$root/Makefile"
  cat <<'MAKEFILE'
.NOTPARALLEL:
.PHONY: doctor check check-tests check-processes built slow words fails status
doctor:
	@echo "doctor ran"
built:
	@sleep 1
slow: built
	@sleep 1
	@echo "slow: between"; sleep 1
words:
	@printf '<%s>\n' "a  b" 'c$$d' "it's" "$$SHELL"
	@$(MAKE) --no-print-directory nested
nested:
	@echo "nested ran"
status:
	@[ -z "$(FAILS)" ] || { echo "status: on its way out" >&2; exit 7; }
check-tests: doctor slow
	@echo "check-tests: ALL GATES PASSED"
check-processes: doctor words status
	@echo "check-processes: ALL GATES PASSED"
check: doctor check-tests check-processes slow words status
	@echo "check: ALL GATES PASSED"
MAKEFILE
} >"$tmp/Makefile"

# run ARGUMENT...: make in the small tree; $status, and $tmp/out with both streams.
run() {
  (cd "$tmp" && SHELL=/the/callers/shell "${MAKE:-make}" "$@") >"$tmp/out" 2>&1
  status=$?
}
has()  { grep -qxE -- "$1" "$tmp/out"; }
# count_is REGEXP N: N lines of the output are REGEXP.
count_is() { [ "$(grep -cxE -- "$1" "$tmp/out")" = "$2" ]; }
# before A B: the first line that is A comes before the first that is B.
before() {
  a=$(grep -nxE -- "$1" "$tmp/out" | head -n 1 | cut -d: -f1)
  b=$(grep -nxE -- "$2" "$tmp/out" | head -n 1 | cut -d: -f1)
  [ -n "$a" ] && [ -n "$b" ] && [ "$a" -lt "$b" ]
}
last_line() { [ "$(tail -n 1 "$tmp/out")" = "$1" ]; }

run check-tests
check "a half that passes exits 0" [ "$status" = 0 ]
check "a gate's output is kept" has 'slow: between'
check "a gate of two lines is one gate, timed over both" has 'gate slow: [2-4] s'
check "what a gate has built first is timed by itself" has 'gate built: [1-3] s'
check "a gate's seconds are printed when it ends" before 'gate doctor: [0-9]+ s' 'slow: between'
check "the table holds the gate" has '  slow +[2-4]'
check "the table ends with the total" has '  total +[3-9]'
check "the closing line comes last" last_line 'check-tests: ALL GATES PASSED'

run check-processes
check "words, quotes and dollars reach the gate" has "<a  b>"
check "a dollar sign reaches the gate" has '<c\$d>'
check "a quote reaches the gate" has "<it's>"
check "the gate sees the caller's SHELL" has '</the/callers/shell>'
check "a make inside a gate is not timed" eval 'has "nested ran" && ! grep -q "gate nested" "$tmp/out"'
check "a run does not show the gates of the one before" eval '! grep -q slow "$tmp/out"'

run check
check "check passes" [ "$status" = 0 ]
check "check runs the doctor once" count_is 'doctor ran' 1
check "check runs each gate once" count_is 'slow: between' 1
check "check shows each gate in its half's table and in its own" count_is '  slow +[0-9]+' 2
check "a half's table holds no gate of the other" \
  eval '[ "$(sed -n "/^check-tests: ALL/,/^check-processes: ALL/p" "$tmp/out" | grep -c slow)" = 0 ]'
check "check's closing line comes last" last_line 'check: ALL GATES PASSED'

run check FAILS=yes
check "a gate that fails fails make" [ "$status" = 2 ]
check "make is told the gate's own status" grep -qE 'status\] Error 7$' "$tmp/out"
check "what it said on the way out is kept" has 'status: on its way out'
check "its seconds are printed with the status" has 'gate status: [0-9]+ s, failed with status 7'
check "the table is printed all the same" has '  status +[0-9]+'
check "with the gates that had passed" has '  slow +[0-9]+'
check "nothing says that all passed" eval '! grep -q "^check: ALL" "$tmp/out"'

run words
check "a gate run by itself is not timed" eval '[ "$status" = 0 ] && ! grep -q "^gate " "$tmp/out"'

# A record that cannot be written costs the times and nothing else.
rm -rf "$tmp/build"
: >"$tmp/build"
run check-tests
check "a gate passes where no time can be kept" [ "$status" = 0 ]
run check FAILS=yes
check "and fails where none can be kept" [ "$status" = 2 ]

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
