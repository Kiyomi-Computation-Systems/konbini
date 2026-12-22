#!/bin/sh
# Tests for the SQLite checks in scripts/doctor.sh: the version rule (ADR
# 0005: the library must contain the WAL-reset fix), which needs no SBCL,
# and the comparison of the loaded library with the pin, which loads SQLite
# through the sealed SBCL. Checks name themselves, and the exit status is
# non-zero if any failed.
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

# The pin. Only the sqlite line of the full run is looked at: the other
# checks fail on the made-up versions given here, and that is not the point.
pinned=$(sed -n 's/^SQLITE_VERSION *:= *//p' "$root/Makefile")
pin_reports() {
  out=$(SBCL_VERSION=none SQLITE_VERSION=$1 OCICL_TAG=none sh "$root/scripts/doctor.sh" 2>&1 | grep 'sqlite')
  case $out in
    *"$2"*) pass=$((pass + 1)); printf 'ok   pin %s: %s\n' "$1" "$2" ;;
    *) fail=$((fail + 1)); printf 'FAIL pin %s should report "%s", got: %s\n' "$1" "$2" "$out" >&2 ;;
  esac
}
pin_reports "$pinned" "doctor: ok sqlite"
pin_reports 3.99.0 "doctor: FAILED sqlite: libsqlite3.so.0 is version '$pinned', pinned '3.99.0'"
pin_reports 3.51.0 "doctor: FAILED sqlite: the pinned version '3.51.0' is not one ADR 0005 accepts"

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
