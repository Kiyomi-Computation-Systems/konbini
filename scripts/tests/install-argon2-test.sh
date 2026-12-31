#!/bin/sh
# Tests for ci/install-argon2.sh and for what holds CI and the image to it.
# Nothing is downloaded or compiled: curl, gcc and make are stubs, which leave
# a mark and fail unless a case says otherwise. Needs no SBCL and no Docker.
# `make check-scripts` runs this.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
trap 'exit 130' INT TERM
pass=0
fail=0
ok()    { pass=$((pass + 1)); printf 'ok   %s\n' "$1"; }
bad()   { fail=$((fail + 1)); printf 'FAIL %s\n' "$1" >&2; }
check() { said=$1; shift; if "$@"; then ok "$said"; else bad "$said"; fi; }

mkdir "$tmp/bin" "$tmp/tree" "$tmp/tree/ci"
for name in curl gcc make; do
  printf '#!/bin/sh\necho %s >>"%s/ran"\nexit 1\n' "$name" "$tmp" >"$tmp/bin/$name"
  chmod +x "$tmp/bin/$name"
done
cp "$root/ci/install-argon2.sh" "$tmp/tree/ci/"
pinned=$(sed -n 's/^ARGON2_VERSION *:= *//p' "$root/Makefile")
line=$(grep "  phc-winner-argon2-$pinned\\.tar\\.gz\$" "$root/ci/checksums.sha256")
source_sha=${line%% *}

# tree VERSION SUM-LINE: a copy of the pin and of its checksum line.
tree() {
  printf 'ARGON2_VERSION := %s\n' "$1" >"$tmp/tree/Makefile"
  printf '%s\n' "$2" >"$tmp/tree/ci/checksums.sha256"
}
# run: the script on $tmp/prefix; $status, $out and whether it fetched.
run() {
  rm -f "$tmp/ran"
  out=$(env -u ARGON2_VERSION PATH="$tmp/bin:$PATH" sh "$tmp/tree/ci/install-argon2.sh" "$tmp/prefix" 2>&1)
  status=$?
}
fetched() { [ -f "$tmp/ran" ]; }

mkdir -p "$tmp/prefix/lib"
printf 'a library\n' >"$tmp/prefix/lib/libargon2.so.1"
library_sha=$(sha256sum <"$tmp/prefix/lib/libargon2.so.1" | cut -d' ' -f1)
printf 'version=%s\nsource-sha256=%s\nlibrary-sha256=%s\n' \
  "$pinned" "$source_sha" "$library_sha" >"$tmp/prefix/VERSION"

check "the pin has a checksum line" [ -n "$line" ]
tree "$pinned" "$line"
run
check "a prefix that holds the pin is left alone" \
  eval '[ "$status" = 0 ] && ! fetched'

tree 20990101 "$line"
run
check "the pin changed alone fails, before anything is fetched" \
  eval '[ "$status" != 0 ] && ! fetched && case $out in *"no line for phc-winner-argon2-20990101.tar.gz"*) true ;; *) false ;; esac'

tree "$pinned" "$(printf '%064d  phc-winner-argon2-%s.tar.gz' 0 "$pinned")"
run
check "the checksum line changed alone does not keep the prefix" \
  eval '[ "$status" != 0 ] && fetched'

tree "$pinned" "$line"
printf 'another library\n' >"$tmp/prefix/lib/libargon2.so.1"
run
check "a library that is not the one stamped is not kept" \
  eval '[ "$status" != 0 ] && fetched'

tree 2019.07 "$line"
run
check "a pin that is no release tag is refused" \
  eval '[ "$status" != 0 ] && ! fetched'

### A fetch, stubbed. curl writes a file, and the tar stub unpacks whatever it
### is given into a tree that builds, so only the script's own checksum line can
### stop a file that is not the pinned one. (The development container has no
### gzip to make or read a real one.)
mkdir "$tmp/fetch"
printf 'a tarball\n' >"$tmp/served.tar.gz"
printf '#!/bin/sh\nmkdir "phc-winner-argon2-%s"\n' "$pinned" >"$tmp/fetch/tar"
served_sha=$(sha256sum <"$tmp/served.tar.gz" | cut -d' ' -f1)
cat >"$tmp/fetch/curl" <<CURL
#!/bin/sh
while [ \$# -gt 0 ]; do
  if [ "\$1" = -o ]; then cp "$tmp/served.tar.gz" "\$2"; exit 0; fi
  shift
done
exit 1
CURL
cat >"$tmp/fetch/make" <<MAKE
#!/bin/sh
printf '%s\n' "\$*" >>"$tmp/made"
printf 'a built library\n' >libargon2.so.1
MAKE
cp "$tmp/bin/gcc" "$tmp/fetch/gcc"
chmod +x "$tmp/fetch/curl" "$tmp/fetch/make" "$tmp/fetch/tar"
# build: the script on an empty prefix, with the tarball served.
build() {
  rm -rf "$tmp/made" "$tmp/fresh"
  out=$(env -u ARGON2_VERSION PATH="$tmp/fetch:$PATH" sh "$tmp/tree/ci/install-argon2.sh" "$tmp/fresh" 2>&1)
  status=$?
}

tree "$pinned" "$line"
build
check "a tarball that is not the pinned one fails" [ "$status" != 0 ]
check "nothing of it is built" [ ! -e "$tmp/made" ]
check "nothing of it is installed or stamped" [ ! -e "$tmp/fresh" ]

tree "$pinned" "$served_sha  phc-winner-argon2-$pinned.tar.gz"
build
check "the pinned tarball is built, installed and stamped" \
  eval '[ "$status" = 0 ] && [ -f "$tmp/fresh/lib/libargon2.so.1" ] && grep -qx "version=$pinned" "$tmp/fresh/VERSION"'
# -march=native, upstream's default, would put one runner's CPU in the cache.
check "the build takes the reference code, with no -march" \
  grep -qE '(^| )OPTTEST=1( |$)' "$tmp/made"

### The image, held as text.
# code FILE: without comment lines, continued lines joined.
code() { grep -v '^[[:space:]]*#' "$1" | sed -e ':a' -e '/\\$/{N;s/\\\n/ /;ba' -e '}'; }
# A distribution's package would be another release in CI or in the image,
# whatever its name.
no_argon2_package() {
  for file in "$root/.github/workflows/ci.yml" "$root/Dockerfile"; do
    ! code "$file" | grep -qiE 'apt(-get)? [^&;|]*install [^&;|]*argon2' || return 1
  done
}
check "neither CI nor the image installs a distribution's argon2 package" no_argon2_package
# image_stage NAME: the lines of the Dockerfile's stage NAME.
image_stage() {
  code "$root/Dockerfile" | awk -v want="$1" '
    $1 == "FROM" { on = ($(NF - 1) == "AS" && $NF == want) } on'
}
check "the toolchain's library path has the built libargon2" \
  eval 'image_stage toolchain | grep -qE "(^| )LD_LIBRARY_PATH=([^ ]*:)?/opt/argon2/lib(:| |$)"'
# Whatever directory holds a system of the repository, the image's build needs it.
build_stage_has_every_source() {
  for directory in "$root"/*/; do
    name=$(basename "$directory")
    case $name in spikes|ocicl|build) continue ;; esac
    [ -z "$(find "$directory" -name '*.asd' | head -n 1)" ] ||
      image_stage build | grep -qxF "COPY $name/ /src/$name/" || return 1
  done
}
check "the build stage copies every directory that holds a system" build_stage_has_every_source
check "the build stage has the checksum file its doctor reads" \
  eval 'image_stage build | grep -qxF "COPY ci/checksums.sha256 /src/ci/checksums.sha256"'

### The key of the base toolchain image, on a copy of what it is made from.
mkdir -p "$tmp/image/ci" "$tmp/image/scripts"
cp "$root/Dockerfile" "$root/Makefile" "$tmp/image/"
cp "$root/ci/install-sbcl.sh" "$root/ci/install-sqlite.sh" "$root/ci/install-argon2.sh" \
  "$root/ci/checksums.sha256" "$tmp/image/ci/"
cp "$root/scripts/docker-image.sh" "$tmp/image/scripts/"
key() { sh "$tmp/image/scripts/docker-image.sh" toolchain-base-tag; }
before=$(key)
check "the base image has a key" [ -n "$before" ]
echo 'echo changed' >>"$tmp/image/ci/install-argon2.sh"
check "a change to install-argon2.sh changes the image's key" [ "$(key)" != "$before" ]
cp "$root/ci/install-argon2.sh" "$tmp/image/ci/"
sed 's/^ARGON2_VERSION *:=.*/ARGON2_VERSION := 20990101/' "$root/Makefile" >"$tmp/image/Makefile"
check "a change of the pin changes the image's key" [ "$(key)" != "$before" ]

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
