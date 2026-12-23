#!/bin/sh
# Build the pinned SBCL from source for CI and install it under PREFIX.
#
#   sh ci/install-sbcl.sh PREFIX
#
# CI runs on Ubuntu, whose packaged SBCL is not the version the project
# pins (ADR 0015: one SBCL version in the Guix container, in CI and in the
# image build). So this builds the pinned release, on the runner's own
# architecture, with Ubuntu's SBCL as the build host only.
#
# The version is the Makefile's SBCL_VERSION. The source tarball must match
# its line in ci/checksums.sha256, which is the hash Guix pins for the same
# release; a version with no line there fails. If PREFIX already holds that
# version, restored from the CI cache, nothing is downloaded or built.
#
# The build options are those of the Guix package the container uses.
set -eu

prefix=${1:?usage: sh ci/install-sbcl.sh PREFIX}
root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
# SBCL_VERSION in the environment (the image build) wins over the Makefile.
version=${SBCL_VERSION:-}
if [ -z "$version" ]; then
  version=$(sed -n 's/^SBCL_VERSION *:= *//p' "$root/Makefile" 2>/dev/null || true)
fi
[ -n "$version" ] || { echo "install-sbcl: no SBCL_VERSION in the Makefile" >&2; exit 1; }

if [ -x "$prefix/bin/sbcl" ] && [ "$("$prefix/bin/sbcl" --version)" = "SBCL $version" ]; then
  echo "install-sbcl: SBCL $version is already in $prefix"
  exit 0
fi

tarball=sbcl-$version-source.tar.bz2
grep -q "  $tarball\$" "$root/ci/checksums.sha256" || {
  echo "install-sbcl: ci/checksums.sha256 has no line for $tarball" >&2
  exit 1
}

if [ "$(id -u)" -eq 0 ]; then sudo=; else sudo=sudo; fi
export DEBIAN_FRONTEND=noninteractive
$sudo apt-get update -qq
$sudo apt-get install -y -qq --no-install-recommends \
  sbcl build-essential zlib1g-dev libzstd-dev curl bzip2 ca-certificates make

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT INT TERM
cd "$work"
curl -fsSL --retry 3 -o "$tarball" \
  "https://downloads.sourceforge.net/project/sbcl/sbcl/$version/$tarball"
grep "  $tarball\$" "$root/ci/checksums.sha256" | sha256sum -c -
tar -xjf "$tarball"
cd "sbcl-$version"
sh make.sh --prefix="$prefix" --dynamic-space-size=3072 \
  --with-sb-core-compression --with-sb-xref-for-internals >"$work/build.log" 2>&1 || {
  tail -n 60 "$work/build.log" >&2
  exit 1
}
sh install.sh >>"$work/build.log" 2>&1 || { tail -n 30 "$work/build.log" >&2; exit 1; }

got=$("$prefix/bin/sbcl" --version)
[ "$got" = "SBCL $version" ] || { echo "install-sbcl: built '$got', wanted 'SBCL $version'" >&2; exit 1; }
echo "install-sbcl: installed $got in $prefix"
