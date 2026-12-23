#!/bin/sh
# Tests for scripts/ci-gate.sh, the one check a merge to main requires.
# Needs no SBCL. Checks name themselves, and the exit status is non-zero if
# any failed.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
pass=0
fail=0

# gate EXPECTED-STATUS CHANGES RUN CHECK SMOKE
gate() {
  expected=$1; shift
  sh "$root/scripts/ci-gate.sh" "$@" >/dev/null 2>&1
  got=$?
  if [ "$got" -eq "$expected" ]; then
    pass=$((pass + 1)); printf 'ok   gate %s gives %s\n' "$*" "$expected"
  else
    fail=$((fail + 1)); printf 'FAIL gate %s: expected %s, got %s\n' "$*" "$expected" "$got" >&2
  fi
}

# The two ways to pass.
gate 0 success true success success
gate 0 success false skipped skipped

# A heavy job that did not pass, when the heavy jobs were to run.
for result in failure cancelled skipped ''; do
  gate 1 success true "$result" success
  gate 1 success true success "$result"
done

# A heavy job that ran or failed when none was to run is not a pass either.
gate 1 success false failure skipped
gate 1 success false skipped cancelled
gate 1 success false success success

# The decision itself must have been made.
for result in failure cancelled skipped ''; do
  gate 1 "$result" true success success
  gate 1 "$result" false skipped skipped
  gate 1 "$result" '' skipped skipped
done
gate 1 success '' success success
gate 1 success '' skipped skipped
gate 1 success yes success success

# Too few or too many arguments.
gate 1 success true success
gate 1 success true success success success
gate 1

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
