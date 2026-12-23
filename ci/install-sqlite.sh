#!/bin/sh
# Build the pinned SQLite from source for CI and install it under PREFIX.
#
#   sh ci/install-sqlite.sh PREFIX
#
# ADR 0005 needs a SQLite release with the WAL-reset fix, and neither
# Ubuntu nor Debian packages one. So CI, and later the image build, use the
# release the Guix development container has, built here on the machine's
# own architecture. The caller puts PREFIX/lib on LD_LIBRARY_PATH; cl-sqlite
# then loads libsqlite3.so.0 from there.
#
# The version is the Makefile's SQLITE_VERSION and the download directory
# its SQLITE_YEAR. The tarball must match its line in ci/checksums.sha256,
# which is the hash of the tarball Guix builds the same release from; a
# version with no line there fails. If PREFIX already holds that version,
# restored from the CI cache, nothing is downloaded or built.
#
# The compile options are those of the Guix package the container uses.
set -eu

prefix=${1:?usage: sh ci/install-sqlite.sh PREFIX}
root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
# SQLITE_VERSION and SQLITE_YEAR in the environment (the image build) win
# over the Makefile.
version=${SQLITE_VERSION:-}
year=${SQLITE_YEAR:-}
if [ -z "$version" ]; then
  version=$(sed -n 's/^SQLITE_VERSION *:= *//p' "$root/Makefile" 2>/dev/null || true)
fi
if [ -z "$year" ]; then
  year=$(sed -n 's/^SQLITE_YEAR *:= *//p' "$root/Makefile" 2>/dev/null || true)
fi
[ -n "$version" ] || { echo "install-sqlite: no SQLITE_VERSION in the Makefile" >&2; exit 1; }
[ -n "$year" ] || { echo "install-sqlite: no SQLITE_YEAR in the Makefile" >&2; exit 1; }

case $version in
  *[!0-9.]*|''|.*|*.|*..*) echo "install-sqlite: SQLITE_VERSION '$version' is not X.Y.Z" >&2; exit 1 ;;
esac
old_ifs=$IFS
IFS=.
# shellcheck disable=SC2086
set -- $version
IFS=$old_ifs
[ $# -eq 3 ] || { echo "install-sqlite: SQLITE_VERSION '$version' is not X.Y.Z" >&2; exit 1; }
# SQLite names its tarballs X YY ZZ 00: 3.53.1 is 3530100.
number=$(printf '%d%02d%02d00' "$1" "$2" "$3")
tarball=sqlite-autoconf-$number.tar.gz

if [ -f "$prefix/lib/libsqlite3.so.0" ] && [ "$(cat "$prefix/VERSION" 2>/dev/null)" = "$version" ]; then
  echo "install-sqlite: SQLite $version is already in $prefix"
  exit 0
fi

grep -q "  $tarball\$" "$root/ci/checksums.sha256" || {
  echo "install-sqlite: ci/checksums.sha256 has no line for $tarball" >&2
  exit 1
}

if [ "$(id -u)" -eq 0 ]; then sudo=; else sudo=sudo; fi
export DEBIAN_FRONTEND=noninteractive
$sudo apt-get update -qq
$sudo apt-get install -y -qq --no-install-recommends build-essential curl ca-certificates make

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT INT TERM
cd "$work"
curl -fsSL --retry 3 -o "$tarball" "https://sqlite.org/$year/$tarball"
grep "  $tarball\$" "$root/ci/checksums.sha256" | sha256sum -c -
tar -xzf "$tarball"
cd "sqlite-autoconf-$number"
{
  ./configure --prefix="$prefix" --disable-readline --disable-static \
    "CFLAGS=-O2 -g -DSQLITE_SECURE_DELETE -DSQLITE_ENABLE_FTS3 -DSQLITE_ENABLE_UNLOCK_NOTIFY -DSQLITE_ENABLE_DBSTAT_VTAB -DSQLITE_ENABLE_COLUMN_METADATA -DSQLITE_ENABLE_FTS4 -DSQLITE_ENABLE_FTS5" \
    && make -j"$(nproc)" && make install
} >"$work/build.log" 2>&1 || { tail -n 60 "$work/build.log" >&2; exit 1; }

[ -f "$prefix/lib/libsqlite3.so.0" ] || {
  echo "install-sqlite: the build installed no $prefix/lib/libsqlite3.so.0" >&2
  ls -l "$prefix/lib" >&2
  exit 1
}
got=$("$prefix/bin/sqlite3" -version | cut -d' ' -f1)
[ "$got" = "$version" ] || { echo "install-sqlite: built '$got', wanted '$version'" >&2; exit 1; }
printf '%s\n' "$version" > "$prefix/VERSION"
echo "install-sqlite: installed SQLite $version in $prefix"
