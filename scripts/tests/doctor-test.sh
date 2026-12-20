#!/bin/sh
# Tests for the SQLite version rule in scripts/doctor.sh (ADR 0005: the
# library must contain the WAL-reset fix). Needs no SBCL. Checks name
# themselves, and the exit status is non-zero if any failed.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
pass=0
fail=0

accepts() {
  if sh "$root/scripts/doctor.sh" sqlite-version-ok "$1"; then
    pass=$((pass + 1)); printf 'ok   accepts %s\n' "$1"
  else
    fail=$((fail + 1)); printf 'FAIL should accept %s\n' "$1" >&2
  fi
}
refuses() {
  if sh "$root/scripts/doctor.sh" sqlite-version-ok "$1"; then
    fail=$((fail + 1)); printf 'FAIL should refuse "%s"\n' "$1" >&2
  else
    pass=$((pass + 1)); printf 'ok   refuses "%s"\n' "$1"
  fi
}

# The fix, and everything after it.
accepts 3.51.3
accepts 3.51.4
accepts 3.52.0
accepts 3.53.1
accepts 3.100.0
accepts 4.0.0
# The two backport lines, from the release that carries the fix.
accepts 3.50.7
accepts 3.50.8
accepts 3.44.6
# The Phase 0 host's version, and the releases just short of each line.
refuses 3.51.0
refuses 3.51.2
refuses 3.50.6
refuses 3.44.5
# Between and before the lines: no backport exists.
refuses 3.49.9
refuses 3.45.0
refuses 3.39.3
refuses 2.8.17
# Not a version.
refuses ""
refuses 3.51
refuses 3.51.x
refuses "3.51.3; rm -rf /"
refuses .51.3
refuses 3..3

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
