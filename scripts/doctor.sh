#!/bin/sh
# `make doctor`: verify the local tools before anything is built.
#
#   SBCL_VERSION=2.6.11 ASDF_VERSION=3.3.1 SQLITE_VERSION=3.53.1 ARGON2_VERSION=20190702 OCICL_TAG=v2.9.0 sh scripts/doctor.sh
#   sh scripts/doctor.sh sqlite-version-ok VERSION    (exit 0 or 1; for tests)
#   sh scripts/doctor.sh argon2-library-ok PATH VERSION [CHECKSUMS]    (the same)
#
# It checks that SBCL is the pinned version, that the ASDF it loads is the
# pinned version, that ocicl is the pinned release, that SBCL can load SQLite, libargon2 and libyaml by the names CFFI asks
# for, that SQLite is the pinned release and one ADR 0005 accepts, that libargon2 is the pinned release, and that every library in
# ocicl.csv has been restored. Every check runs; each failure names its
# check and what to do, and the exit status is non-zero if any failed.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)

# sqlite_version_ok VERSION: true when VERSION, as sqlite3_libversion
# reports it, contains the WAL-reset fix (ADR 0005): 3.51.3 or newer, or
# the backports 3.50.7 and later in 3.50, and 3.44.6 and later in 3.44.
sqlite_version_ok() {
  case $1 in
    *[!0-9.]*|''|.*|*.|*..*) return 1 ;;
  esac
  old_ifs=$IFS
  IFS=.
  # shellcheck disable=SC2086
  set -- $1
  IFS=$old_ifs
  [ $# -ge 3 ] || return 1
  major=$1 minor=$2 patch=$3
  [ "$major" -eq 3 ] || { [ "$major" -gt 3 ]; return; }
  if [ "$minor" -gt 51 ]; then return 0; fi
  case $minor in
    51) [ "$patch" -ge 3 ] ;;
    50) [ "$patch" -ge 7 ] ;;
    44) [ "$patch" -ge 6 ] ;;
    *)  return 1 ;;
  esac
}

# argon2_library_ok PATH VERSION CHECKSUMS: true when the libargon2 file at
# PATH, the one SBCL loaded with every link resolved, is release VERSION.
# The library exports no release string (ARGON2_VERSION_NUMBER is the
# algorithm's version), and a Guix build and a build from the tarball give
# different bytes, so no one digest fits both. Two things are believed:
#
#   - a Guix store item named argon2-VERSION. The store is read-only and
#     channels.scm fixes what it holds under that name.
#   - PREFIX/VERSION, which ci/install-argon2.sh writes beside what it
#     builds at PREFIX/lib: it must name VERSION, the tarball of that
#     release in CHECKSUMS, and the digest of the very file at PATH.
#
# Anything else, a distribution's package included, is refused. Prints what
# it found, or why it refused.
argon2_library_ok() {
  path=$1 pin=$2 sums=$3
  case $path in
    /gnu/store/*)
      item=${path#/gnu/store/}
      item=${item%%/*}
      if [ "${item#*-}" = "argon2-$pin" ]; then
        echo "Guix store item $item"
        return 0
      fi
      echo "it is in the Guix store item '$item', not argon2-$pin"
      return 1 ;;
  esac
  lib=${path%/*}
  stamp=${lib%/*}/VERSION
  if [ "${lib##*/}" != lib ] || [ ! -f "$stamp" ]; then
    echo "'$path' is neither Guix's package nor a build of ci/install-argon2.sh (no $stamp)"
    return 1
  fi
  built=$(sed -n 's/^version=//p' "$stamp")
  if [ "$built" != "$pin" ]; then
    echo "$stamp says version '${built:-none}'"
    return 1
  fi
  want=$(sed -n "s/  phc-winner-argon2-$pin\\.tar\\.gz\$//p" "$sums")
  got=$(sed -n 's/^source-sha256=//p' "$stamp")
  if [ -z "$want" ] || [ "$got" != "$want" ]; then
    echo "$stamp was built from a tarball that is not the one $sums names for $pin"
    return 1
  fi
  got=$(sha256sum <"$path" | cut -d' ' -f1)
  if [ "$got" != "$(sed -n 's/^library-sha256=//p' "$stamp")" ]; then
    echo "$path is not the file $stamp was written for"
    return 1
  fi
  echo "built from the pinned tarball, $stamp"
}

case ${1:-} in
  sqlite-version-ok)
    sqlite_version_ok "${2:-}"
    exit $? ;;
  argon2-library-ok)
    argon2_library_ok "${2:-}" "${3:-}" "${4:-$root/ci/checksums.sha256}"
    exit $? ;;
esac

: "${SBCL_VERSION:?SBCL_VERSION unset: run through make doctor}"
: "${ASDF_VERSION:?ASDF_VERSION unset: run through make doctor}"
: "${SQLITE_VERSION:?SQLITE_VERSION unset: run through make doctor}"
: "${ARGON2_VERSION:?ARGON2_VERSION unset: run through make doctor}"
: "${OCICL_TAG:?OCICL_TAG unset: run through make doctor}"

cd "$root" || exit 2
fail=0
ok()  { echo "doctor: ok $*"; }
bad() { echo "doctor: FAILED $*" >&2; fail=1; }

sealed() { scripts/sbcl-sealed.sh --non-interactive "$@" </dev/null 2>/dev/null; }

# load_library NAME...: print the first of the NAMEs that the sealed SBCL
# can load as a shared object; false when it can load none.
load_library() {
  for name in "$@"; do
    if DOCTOR_LIBRARY=$name sealed \
         --eval '(sb-alien:load-shared-object (posix-getenv "DOCTOR_LIBRARY"))' >/dev/null; then
      printf '%s\n' "$name"
      return 0
    fi
  done
  return 1
}

# 1. SBCL is the pinned version.
got=$("${SBCL:-sbcl}" --version 2>/dev/null)
if [ "$got" = "SBCL $SBCL_VERSION" ]; then
  ok "sbcl-version ($got)"
else
  bad "sbcl-version: found '${got:-no sbcl}', pinned 'SBCL $SBCL_VERSION' (on a Guix host: scripts/guix-env make doctor)"
fi

# 2. The ASDF the sealed SBCL loads is the pinned version: the one the SBCL
# release carries, which CI and the image build get from its source.
got=$(sealed --eval '(princ (asdf:asdf-version))')
if [ "$got" = "$ASDF_VERSION" ]; then
  ok "asdf-version ($got)"
else
  bad "asdf-version: SBCL's ASDF is '${got:-unknown}', pinned '$ASDF_VERSION' (manifest.scm must leave SBCL's own ASDF in place)"
fi

# 3. ocicl is the pinned release.
if command -v ocicl >/dev/null 2>&1; then
  got=$(ocicl version </dev/null 2>/dev/null | sed -n 's/^ocicl version: *//p')
  if [ "$got" = "$OCICL_TAG" ]; then
    ok "ocicl-version ($got)"
  else
    bad "ocicl-version: ocicl reports '${got:-nothing}', pinned $OCICL_TAG"
  fi
else
  bad "ocicl-version: no ocicl on PATH (in the container: make ocicl)"
fi

# 4. SQLite loads by a name cl-sqlite asks CFFI for, and is the pinned
# release, which must itself have the WAL-reset fix. The version comes from
# the loaded library, not from the sqlite3 executable.
if library=$(load_library libsqlite3.so.0 libsqlite3.so); then
  version=$(DOCTOR_LIBRARY=$library sealed \
    --eval '(sb-alien:load-shared-object (posix-getenv "DOCTOR_LIBRARY"))' \
    --eval '(princ (sb-alien:alien-funcall (sb-alien:extern-alien "sqlite3_libversion" (function sb-alien:c-string))))')
  if ! sqlite_version_ok "$SQLITE_VERSION"; then
    bad "sqlite: the pinned version '$SQLITE_VERSION' is not one ADR 0005 accepts (3.51.3 or newer, 3.50.7+ or 3.44.6+)"
  elif [ "$version" = "$SQLITE_VERSION" ]; then
    ok "sqlite ($library, $version)"
  else
    bad "sqlite: $library is version '${version:-unknown}', pinned '$SQLITE_VERSION' (on a Guix host: scripts/guix-env make doctor)"
  fi
else
  bad "sqlite: SBCL cannot load libsqlite3.so.0 or libsqlite3.so"
fi

# 5. libargon2 loads, has the two functions Koseki's binding wraps, and is
# the pinned release (ADR 0015). Which file was loaded is read from the
# process that loaded it.
if library=$(load_library libargon2.so.1 libargon2.so); then
  found=$(DOCTOR_LIBRARY=$library sealed \
    --eval '(sb-alien:load-shared-object (posix-getenv "DOCTOR_LIBRARY"))' \
    --eval '(princ (if (and (sb-sys:find-foreign-symbol-address "argon2id_hash_encoded") (sb-sys:find-foreign-symbol-address "argon2id_verify")) "both" "missing"))')
  path=$(DOCTOR_LIBRARY=$library sealed \
    --eval '(sb-alien:load-shared-object (posix-getenv "DOCTOR_LIBRARY"))' \
    --eval '(with-open-file (maps "/proc/self/maps") (do ((line (read-line maps nil) (read-line maps nil))) ((null line)) (when (search "/libargon2." line) (princ (subseq line (position #\/ line))) (return))))')
  if [ "$found" != both ]; then
    bad "argon2: $library lacks argon2id_hash_encoded or argon2id_verify"
  elif said=$(argon2_library_ok "$path" "$ARGON2_VERSION" "$root/ci/checksums.sha256"); then
    ok "argon2 ($library, $ARGON2_VERSION, $said)"
  else
    bad "argon2: $library is not release $ARGON2_VERSION: $said (on a Guix host: scripts/guix-env make doctor; elsewhere: sh ci/install-argon2.sh PREFIX and put PREFIX/lib on LD_LIBRARY_PATH)"
  fi
else
  bad "argon2: SBCL cannot load libargon2.so.1 or libargon2.so"
fi

# 6. libyaml loads, by a name cl-libyaml asks CFFI for. The OpenAPI source
# reader (ADR 0008) needs it to build and test; the runtime image does not.
if library=$(load_library libyaml-0.so.2 libyaml.so); then
  ok "libyaml ($library)"
else
  bad "libyaml: SBCL cannot load libyaml-0.so.2 or libyaml.so"
fi

# 7. Every library pinned in ocicl.csv has been restored into ocicl/.
if [ -f ocicl.csv ]; then
  missing=$(awk -F', *' 'NF >= 3 { print $3 }' ocicl.csv | while IFS= read -r asd; do
    [ -f "ocicl/$asd" ] || printf '%s\n' "$asd"
  done)
  total=$(awk -F', *' 'NF >= 3' ocicl.csv | wc -l | tr -d ' ')
  if [ "$total" -eq 0 ]; then
    bad "deps: ocicl.csv pins nothing"
  elif [ -z "$missing" ]; then
    ok "deps ($total systems restored from ocicl.csv)"
  else
    count=$(printf '%s\n' "$missing" | wc -l | tr -d ' ')
    bad "deps: $count of $total systems in ocicl.csv are not in ocicl/, first $(printf '%s\n' "$missing" | head -n 1) (run make deps)"
  fi
else
  bad "deps: no ocicl.csv"
fi

if [ "$fail" -eq 0 ]; then
  echo "doctor: ALL CHECKS PASSED"
fi
exit "$fail"
