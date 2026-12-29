#!/bin/sh
# Tests for scripts/doctor.sh. The SQLite checks: the version rule (ADR
# 0005: the library must contain the WAL-reset fix), which needs no SBCL,
# and the comparison of the loaded library with the pin, which loads SQLite
# through the sealed SBCL. The SBCL check: the comparison of the version an
# SBCL reports with the pin, on stub programs. The ASDF check: the
# comparison of the version the sealed SBCL's ASDF reports with the pin.
# Checks name themselves, and the exit status is non-zero if any failed.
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
  out=$(SBCL_VERSION=none ASDF_VERSION=none SQLITE_VERSION=$1 ARGON2_VERSION=none OCICL_TAG=none sh "$root/scripts/doctor.sh" 2>&1 | grep 'sqlite')
  case $out in
    *"$2"*) pass=$((pass + 1)); printf 'ok   pin %s: %s\n' "$1" "$2" ;;
    *) fail=$((fail + 1)); printf 'FAIL pin %s should report "%s", got: %s\n' "$1" "$2" "$out" >&2 ;;
  esac
}
pin_reports "$pinned" "doctor: ok sqlite"
pin_reports 3.99.0 "doctor: FAILED sqlite: libsqlite3.so.0 is version '$pinned', pinned '3.99.0'"
pin_reports 3.51.0 "doctor: FAILED sqlite: the pinned version '3.51.0' is not one ADR 0005 accepts"

# The SBCL pin (check 1): SBCL is a stub in a temporary directory that prints a
# chosen line, nothing, or fails. Only the sbcl-version line is looked at.
sbcl_pinned=$(sed -n 's/^SBCL_VERSION *:= *//p' "$root/Makefile")
stubs=$(mktemp -d)
trap 'rm -rf "$stubs"' EXIT
trap 'exit 130' INT TERM
sbcl_reports() {
  stub=$stubs/$1; shift
  out=$(SBCL=$stub SBCL_VERSION=$sbcl_pinned ASDF_VERSION=none SQLITE_VERSION=none ARGON2_VERSION=none OCICL_TAG=none sh "$root/scripts/doctor.sh" 2>&1 | grep 'sbcl-version')
  for want in "$@"; do
    case $out in
      *"$want"*) pass=$((pass + 1)); printf 'ok   sbcl stub %s: %s\n' "${stub##*/}" "$want" ;;
      *) fail=$((fail + 1)); printf 'FAIL sbcl stub %s should report "%s", got: %s\n' "${stub##*/}" "$want" "$out" >&2 ;;
    esac
  done
}
printf '#!/bin/sh\necho "SBCL %s"\n' "$sbcl_pinned" >"$stubs/pinned"
printf '#!/bin/sh\necho "SBCL 0.0.1"\n' >"$stubs/other"
printf '#!/bin/sh\necho "SBCL %s0"\n' "$sbcl_pinned" >"$stubs/longer"
printf '#!/bin/sh\nexit 0\n' >"$stubs/silent"
printf '#!/bin/sh\nexit 3\n' >"$stubs/failing"
chmod +x "$stubs/pinned" "$stubs/other" "$stubs/longer" "$stubs/silent" "$stubs/failing"
sbcl_reports pinned "doctor: ok sbcl-version (SBCL $sbcl_pinned)"
sbcl_reports other "doctor: FAILED sbcl-version: found 'SBCL 0.0.1', pinned 'SBCL $sbcl_pinned'"
sbcl_reports longer "doctor: FAILED sbcl-version: found 'SBCL ${sbcl_pinned}0', pinned 'SBCL $sbcl_pinned'"
sbcl_reports silent "doctor: FAILED sbcl-version: found 'no sbcl', pinned 'SBCL $sbcl_pinned'"
sbcl_reports failing "doctor: FAILED sbcl-version: found 'no sbcl', pinned 'SBCL $sbcl_pinned'"

# The ASDF pin (check 2). The sealed SBCL's own ASDF answers; the pin given
# varies. Only the asdf-version line is looked at.
asdf_pinned=$(sed -n 's/^ASDF_VERSION *:= *//p' "$root/Makefile")
asdf_reports() {
  out=$(SBCL_VERSION=none ASDF_VERSION=$1 SQLITE_VERSION=none ARGON2_VERSION=none OCICL_TAG=none sh "$root/scripts/doctor.sh" 2>&1 | grep 'asdf-version')
  case $out in
    *"$2"*) pass=$((pass + 1)); printf 'ok   asdf pin %s: %s\n' "$1" "$2" ;;
    *) fail=$((fail + 1)); printf 'FAIL asdf pin %s should report "%s", got: %s\n' "$1" "$2" "$out" >&2 ;;
  esac
}
asdf_reports "$asdf_pinned" "doctor: ok asdf-version ($asdf_pinned)"
asdf_reports 9.9.9 "doctor: FAILED asdf-version: SBCL's ASDF is '$asdf_pinned', pinned '9.9.9'"
asdf_reports "${asdf_pinned}0" "doctor: FAILED asdf-version: SBCL's ASDF is '$asdf_pinned', pinned '${asdf_pinned}0'"

# libyaml (check 6): the sealed SBCL, and the same behind a stub that cannot
# load it. Only the libyaml line is looked at.
libyaml_reports() {
  out=$(SBCL=$1 SBCL_VERSION=none ASDF_VERSION=none SQLITE_VERSION=none ARGON2_VERSION=none OCICL_TAG=none sh "$root/scripts/doctor.sh" 2>&1 | grep 'libyaml')
  case $out in
    *"$2"*) pass=$((pass + 1)); printf 'ok   libyaml: %s\n' "$2" ;;
    *) fail=$((fail + 1)); printf 'FAIL libyaml should report "%s", got: %s\n' "$2" "$out" >&2 ;;
  esac
}
real_sbcl=$(command -v "${SBCL:-sbcl}")
printf '#!/bin/sh\ncase ${DOCTOR_LIBRARY:-} in libyaml*) exit 1 ;; esac\nexec "%s" "$@"\n' "$real_sbcl" >"$stubs/no-libyaml"
chmod +x "$stubs/no-libyaml"
libyaml_reports "$real_sbcl" "doctor: ok libyaml (libyaml-0.so.2)"
libyaml_reports "$stubs/no-libyaml" "doctor: FAILED libyaml: SBCL cannot load libyaml-0.so.2 or libyaml.so"

# The libargon2 pin (check 5, decision 12). The library exports no release
# string, so the doctor judges the file SBCL loaded: the version in a Guix
# store item's name, or the stamp ci/install-argon2.sh wrote beside what it
# built. The rule needs no SBCL.
argon2_pinned=$(sed -n 's/^ARGON2_VERSION *:= *//p' "$root/Makefile")
argon2_judges() { # STATUS NAME PATH [VERSION [CHECKSUMS]]
  want=$1; said=$2; shift 2
  out=$(sh "$root/scripts/doctor.sh" argon2-library-ok "$1" "${2:-$argon2_pinned}" ${3:+"$3"} 2>&1)
  got=$?
  if [ "$got" = "$want" ]; then
    pass=$((pass + 1)); printf 'ok   argon2 %s\n' "$said"
  else
    fail=$((fail + 1)); printf 'FAIL argon2 %s: status %s, wanted %s: %s\n' "$said" "$got" "$want" "$out" >&2
  fi
}
hash32=nzzz9llxzjsw6ldik6j02lmjqp2i50k5
argon2_judges 0 'accepts the Guix package of the pin' \
  "/gnu/store/$hash32-argon2-$argon2_pinned/lib/libargon2.so.1"
argon2_judges 1 'refuses the Guix package of another version' \
  "/gnu/store/$hash32-argon2-20171227/lib/libargon2.so.1"
argon2_judges 1 'refuses a version that only begins with the pin' \
  "/gnu/store/$hash32-argon2-${argon2_pinned}1/lib/libargon2.so.1"
argon2_judges 1 'refuses another store item that ends in the pin' \
  "/gnu/store/$hash32-argon2-static-$argon2_pinned/lib/libargon2.so.1"
argon2_judges 1 'refuses the same names outside the store' \
  "$stubs/gnu/store/$hash32-argon2-$argon2_pinned/lib/libargon2.so.1"
argon2_judges 1 'refuses the distribution library, which has no stamp' \
  /usr/lib/x86_64-linux-gnu/libargon2.so.1
argon2_judges 1 'refuses no path' ''

# A prefix as ci/install-argon2.sh leaves it, its library a stand-in file.
source_sha=$(sed -n "s/  phc-winner-argon2-$argon2_pinned\\.tar\\.gz\$//p" "$root/ci/checksums.sha256")
prefix=$stubs/argon2
built=$prefix/lib/libargon2.so.1
mkdir -p "$prefix/lib"
printf 'a library\n' >"$built"
library_sha=$(sha256sum <"$built" | cut -d' ' -f1)
stamp() { # VERSION SOURCE LIBRARY
  printf 'version=%s\nsource-sha256=%s\nlibrary-sha256=%s\n' "$1" "$2" "$3" >"$prefix/VERSION"
}
stamp "$argon2_pinned" "$source_sha" "$library_sha"
argon2_judges 0 'accepts a build of the pin' "$built"
argon2_judges 1 'refuses that build when the pin alone moves' "$built" 20990101
printf '%064d  phc-winner-argon2-%s.tar.gz\n' 0 "$argon2_pinned" >"$stubs/other-sums"
argon2_judges 1 'refuses that build when the checksum line alone changes' \
  "$built" "$argon2_pinned" "$stubs/other-sums"
: >"$stubs/no-sums"
argon2_judges 1 'refuses a pin with no checksum line' "$built" "$argon2_pinned" "$stubs/no-sums"
stamp 20171227 "$source_sha" "$library_sha"
argon2_judges 1 'refuses a stamp of another version' "$built"
stamp "$argon2_pinned" "$source_sha" "$library_sha"
printf 'another library\n' >"$built"
argon2_judges 1 'refuses a library that is not the one stamped' "$built"

# The full run: only the argon2 line is looked at.
argon2_reports() {
  out=$(SBCL_VERSION=none ASDF_VERSION=none SQLITE_VERSION=none ARGON2_VERSION=$1 OCICL_TAG=none sh "$root/scripts/doctor.sh" 2>&1 | grep 'argon2')
  case $out in
    *"$2"*) pass=$((pass + 1)); printf 'ok   argon2 pin %s: %s\n' "$1" "$2" ;;
    *) fail=$((fail + 1)); printf 'FAIL argon2 pin %s should report "%s", got: %s\n' "$1" "$2" "$out" >&2 ;;
  esac
}
argon2_reports "$argon2_pinned" "doctor: ok argon2 (libargon2.so.1, $argon2_pinned"
argon2_reports 20990101 "doctor: FAILED argon2: "

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
