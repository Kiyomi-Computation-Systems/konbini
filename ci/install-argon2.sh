#!/bin/sh
# Build the pinned libargon2 from source for CI and the image, and install it
# under PREFIX.
#
#   sh ci/install-argon2.sh PREFIX
#
# ADR 0015 needs the same release on every architecture and in every place
# the binary loads it, and Ubuntu and Debian each package their own. So CI
# and the image build use the release the Guix development container has,
# built here on the machine's own architecture. The caller puts PREFIX/lib on
# LD_LIBRARY_PATH.
#
# The version is the Makefile's ARGON2_VERSION, a tag of
# P-H-C/phc-winner-argon2. The tarball GitHub makes of that tag must match its
# line in ci/checksums.sha256; a version with no line there fails. Guix builds
# from a git checkout of the same tag: on 2026-12-29 the tarball differed from
# the checkout Guix's hash names only in files the repository leaves out of
# its archives, none of them compiled into the library.
#
# That tarball is the archive GitHub generates from the tag on request, so a
# change in how GitHub builds archives changes its digest. The install then
# fails closed; the line is updated after comparing the unpacked tree with the
# tag.
#
# PREFIX/VERSION records the version, the tarball's hash and the built
# library's, which is how `make doctor` knows the file it loads: the library
# reports no release of its own. If PREFIX already holds all three, restored
# from the CI cache, nothing is downloaded or built.
#
# The build is Guix's: OPTTEST=1 takes the reference code (src/ref.c) and no
# -march, so a library restored from a cache runs on any CPU of its
# architecture.
set -eu

prefix=${1:?usage: sh ci/install-argon2.sh PREFIX}
root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
# ARGON2_VERSION in the environment (the image build) wins over the Makefile.
version=${ARGON2_VERSION:-}
if [ -z "$version" ]; then
  version=$(sed -n 's/^ARGON2_VERSION *:= *//p' "$root/Makefile" 2>/dev/null || true)
fi
[ -n "$version" ] || { echo "install-argon2: no ARGON2_VERSION in the Makefile" >&2; exit 1; }
case $version in
  *[!0-9]*) echo "install-argon2: ARGON2_VERSION '$version' is not YYYYMMDD" >&2; exit 1 ;;
esac
tarball=phc-winner-argon2-$version.tar.gz
library=$prefix/lib/libargon2.so.1

source_sha=$(sed -n "s/  phc-winner-argon2-$version\\.tar\\.gz\$//p" "$root/ci/checksums.sha256")
[ -n "$source_sha" ] || {
  echo "install-argon2: ci/checksums.sha256 has no line for $tarball" >&2
  exit 1
}

# stamp: what PREFIX/VERSION must say of the library that is there.
stamp() {
  printf 'version=%s\nsource-sha256=%s\nlibrary-sha256=%s\n' \
    "$version" "$source_sha" "$(sha256sum <"$library" | cut -d' ' -f1)"
}

if [ -f "$library" ] && [ "$(cat "$prefix/VERSION" 2>/dev/null)" = "$(stamp)" ]; then
  echo "install-argon2: libargon2 $version is already in $prefix"
  exit 0
fi

if ! { command -v gcc && command -v make && command -v curl; } >/dev/null 2>&1; then
  if [ "$(id -u)" -eq 0 ]; then sudo=; else sudo=sudo; fi
  export DEBIAN_FRONTEND=noninteractive
  $sudo apt-get update -qq
  $sudo apt-get install -y -qq --no-install-recommends build-essential curl ca-certificates make
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT INT TERM
cd "$work"
curl -fsSL --retry 3 -o "$tarball" \
  "https://github.com/P-H-C/phc-winner-argon2/archive/refs/tags/$version.tar.gz"
printf '%s  %s\n' "$source_sha" "$tarball" | sha256sum -c -
tar -xzf "$tarball"
cd "phc-winner-argon2-$version"
make libargon2.so.1 CC=gcc OPTTEST=1 >"$work/build.log" 2>&1 \
  || { tail -n 60 "$work/build.log" >&2; exit 1; }
[ -f libargon2.so.1 ] || { echo "install-argon2: the build made no libargon2.so.1" >&2; exit 1; }

# Nothing of an older release stays: the stamp goes first and comes back last.
rm -f "$prefix/VERSION" "$prefix/lib/libargon2.so" "$library"
mkdir -p "$prefix/lib"
cp libargon2.so.1 "$library"
ln -s libargon2.so.1 "$prefix/lib/libargon2.so"
stamp >"$prefix/VERSION"
echo "install-argon2: installed libargon2 $version in $prefix"
