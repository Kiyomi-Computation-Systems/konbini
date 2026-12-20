#!/bin/sh
# `make check-test-fails`: prove that the test commands can fail (ADR 0002:
# "printing a failing summary with exit status zero is not acceptable").
#
# konbini.lib.test-support/failing-fixture has one test that always fails.
# `make test-system` on it must exit non-zero and name that test. No value
# of SYSTEM may turn that failure into a success or run a command.
set -u

make=${MAKE:-make}
root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
cd "$root" || exit 2
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM

if $make --no-print-directory test-system SYSTEM=konbini.lib.test-support/failing-fixture \
     >"$tmp/out" 2>&1; then
  echo "check-test-fails: make test-system passed on the failing fixture" >&2
  exit 1
fi
if ! grep -q 'tests failed in .*PLANTED-FAILURE' "$tmp/out"; then
  echo "check-test-fails: make test-system failed on the fixture, but did not name its failing test:" >&2
  cat "$tmp/out" >&2
  exit 1
fi
if grep -q 'tests failed in .*PLANTED-PASS' "$tmp/out"; then
  echo "check-test-fails: the fixture's passing test was reported as failed" >&2
  exit 1
fi
echo "check-test-fails: make test-system fails on a failing test, and names it"

# A value that closes the recipe's quoting, then exits 0 or leaves a marker.
marker=$tmp/marker
for bad in \
    'konbini.lib.test-support/failing-fixture" </dev/null; exit 0; "' \
    "x\"; touch $marker; echo \"" \
    "konbini.lib.\$(touch $marker)" \
    'alexandria' \
    ''; do
  if $make --no-print-directory test-system SYSTEM="$bad" >"$tmp/out" 2>&1; then
    echo "check-test-fails: make test-system exited 0 for SYSTEM='$bad'" >&2
    exit 1
  fi
  if grep -q 'Summary' "$tmp/out"; then
    echo "check-test-fails: make test-system ran tests for SYSTEM='$bad'" >&2
    exit 1
  fi
done
for bad in "x\"; touch $marker; echo \"" '../scripts' ''; do
  if $make --no-print-directory spike NAME="$bad" >"$tmp/out" 2>&1; then
    echo "check-test-fails: make spike exited 0 for NAME='$bad'" >&2
    exit 1
  fi
done
if [ -e "$marker" ]; then
  echo "check-test-fails: a SYSTEM or NAME value ran a command" >&2
  exit 1
fi
echo "check-test-fails: no SYSTEM or NAME value passes, runs tests or runs a command"
