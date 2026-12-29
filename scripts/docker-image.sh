#!/bin/sh
# Build the Konbini images (ADR 0015, "Image rules"; the Dockerfile).
#
#   sh scripts/docker-image.sh toolchain-base-tag   print the base toolchain image's tag
#   sh scripts/docker-image.sh toolchain-tag        print the libraries toolchain image's tag
#   sh scripts/docker-image.sh toolchain-base       build the base image unless it exists
#   sh scripts/docker-image.sh toolchain            build the libraries image unless it
#                                                   exists (the base first, if needed)
#   sh scripts/docker-image.sh build PROFILE        build konbini-PROFILE:smoke
#   sh scripts/docker-image.sh revision             print the revision `build` would use
#
# The last line of `toolchain-base`, `toolchain` and `build` is the tag or
# image name. Two saved images keep a library change from rebuilding SBCL:
#
#   konbini-toolchain-base:KEY  the Dockerfile's toolchain-base stage (Debian,
#     its packages, SBCL, SQLite, libargon2). KEY is the first 16 hex digits of
#     the SHA-256 of: that stage's text, ci/install-sbcl.sh,
#     ci/install-sqlite.sh, ci/install-argon2.sh, ci/checksums.sha256, and the
#     Makefile's SBCL_VERSION, SQLITE_VERSION, SQLITE_YEAR and ARGON2_VERSION.
#   konbini-toolchain:KEY       the toolchain stage (ocicl and the libraries).
#     KEY is the same hash of: the base KEY, that stage's text, ocicl.csv,
#     scripts/sbcl-sealed.sh, the Makefile's OCICL_TAG, OCICL_COMMIT,
#     OCICL_URL, STATE_DIR and OCICL_SRC lines, and its `ocicl:` and `deps:`
#     recipes.
#
# In every hashed text, blank lines and lines whose first non-space character
# is # are dropped, so a comment-only change does not change a key. Nothing
# else of the Makefile or the sources is in a key.
set -eu

root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)

usage() {
  echo "usage: sh scripts/docker-image.sh toolchain-base-tag | toolchain-tag | toolchain-base | toolchain | build PROFILE | revision" >&2
  exit 2
}

# pin NAME: the value of NAME := ... in the Makefile.
pin() {
  value=$(sed -n "s/^$1 *:= *//p" "$root/Makefile")
  [ -n "$value" ] || { echo "docker-image: no $1 in the Makefile" >&2; exit 1; }
  printf '%s\n' "$value"
}

# stripped: standard input without blank and comment lines.
stripped() { grep -v -E '^[[:space:]]*(#|$)' || true; }

# stage NAME: the Dockerfile's stage of that name, from its FROM line up to
# the next FROM line.
stage() {
  awk -v want="$1" '
    toupper($1) == "FROM" {
      if (seen) exit
      for (i = 2; i < NF; i++) if (toupper($i) == "AS" && $(i + 1) == want) seen = 1
    }
    seen' "$root/Dockerfile" | stripped
}

# recipe TARGET: the Makefile's TARGET: line up to the next blank line.
recipe() {
  awk -v want="$1:" 'index($0, want) == 1 { on = 1 } on && /^$/ { exit } on' "$root/Makefile" | stripped
}

# digest: the first 16 hex digits of the SHA-256 of standard input.
digest() { sha256sum | cut -c1-16; }

# file_text PATH: a file's text, stripped, under a label.
file_text() {
  [ -f "$root/$1" ] || { echo "docker-image: no $1" >&2; exit 1; }
  printf '== %s\n' "$1"
  stripped <"$root/$1"
}

toolchain_base_key() {
  [ -n "$(stage toolchain-base)" ] || { echo "docker-image: no toolchain-base stage in the Dockerfile" >&2; exit 1; }
  {
    printf '== stage toolchain-base\n'
    stage toolchain-base
    file_text ci/install-sbcl.sh
    file_text ci/install-sqlite.sh
    file_text ci/install-argon2.sh
    file_text ci/checksums.sha256
    for name in SBCL_VERSION SQLITE_VERSION SQLITE_YEAR ARGON2_VERSION; do
      printf '%s=%s\n' "$name" "$(pin "$name")"
    done
  } | digest
}

toolchain_key() {
  base_key=$(toolchain_base_key)
  [ -n "$(stage toolchain)" ] || { echo "docker-image: no toolchain stage in the Dockerfile" >&2; exit 1; }
  {
    printf '== base %s\n' "$base_key"
    printf '== stage toolchain\n'
    stage toolchain
    file_text ocicl.csv
    file_text scripts/sbcl-sealed.sh
    for name in OCICL_TAG OCICL_COMMIT OCICL_URL STATE_DIR OCICL_SRC; do
      printf '== Makefile %s\n' "$name"
      grep -E "^$name[[:space:]]*:?=" "$root/Makefile" | stripped
    done
    printf '== Makefile ocicl:\n'
    recipe ocicl
    printf '== Makefile deps:\n'
    recipe deps
  } | digest
}

toolchain_base_tag() { printf 'konbini-toolchain-base:%s\n' "$(toolchain_base_key)"; }
toolchain_tag() { printf 'konbini-toolchain:%s\n' "$(toolchain_key)"; }

ensure_toolchain_base() {
  tag=$(toolchain_base_tag)
  if docker image inspect "$tag" >/dev/null 2>&1; then
    echo "docker-image: $tag exists" >&2
  else
    docker build --target toolchain-base \
      --build-arg "SBCL_VERSION=$(pin SBCL_VERSION)" \
      --build-arg "SQLITE_VERSION=$(pin SQLITE_VERSION)" \
      --build-arg "SQLITE_YEAR=$(pin SQLITE_YEAR)" \
      --build-arg "ARGON2_VERSION=$(pin ARGON2_VERSION)" \
      --tag "$tag" "$root" >&2
  fi
  printf '%s\n' "$tag"
}

ensure_toolchain() {
  base=$(ensure_toolchain_base | tail -n 1)
  tag=$(toolchain_tag)
  if docker image inspect "$tag" >/dev/null 2>&1; then
    echo "docker-image: $tag exists" >&2
  else
    docker build --target toolchain \
      --build-arg "TOOLCHAIN_BASE=$base" \
      --build-arg "SBCL_VERSION=$(pin SBCL_VERSION)" \
      --build-arg "SQLITE_VERSION=$(pin SQLITE_VERSION)" \
      --build-arg "SQLITE_YEAR=$(pin SQLITE_YEAR)" \
      --build-arg "ARGON2_VERSION=$(pin ARGON2_VERSION)" \
      --tag "$tag" "$root" >&2
  fi
  printf '%s\n' "$tag"
}

# The revision the image reports: the commit when the tree is clean, else
# unknown (an image of uncommitted files is not an image of the commit).
revision() {
  status=$(git -C "$root" status --porcelain 2>/dev/null) || { echo unknown; return; }
  if [ -n "$status" ]; then echo unknown; return; fi
  git -C "$root" rev-parse HEAD 2>/dev/null || echo unknown
}

# The application's version, as the executable reports it: the :version of
# apps/konbini/konbini.app.asd with "-dev", which scripts/build.lisp appends
# to every build until a release process drops it. The two must agree:
# docker-smoke compares the image's label with the binary's answer.
version() {
  asd=apps/konbini/konbini.app.asd
  value=$(sed -n 's/^[[:space:]]*:version[[:space:]]*"\([^"]*\)".*/\1/p' "$root/$asd" 2>/dev/null | head -n 1)
  [ -n "$value" ] || { echo "docker-image: no :version in $asd" >&2; exit 1; }
  printf '%s-dev\n' "$value"
}

case ${1:-} in
  toolchain-base-tag)
    [ $# -eq 1 ] || usage
    toolchain_base_tag ;;
  toolchain-tag)
    [ $# -eq 1 ] || usage
    toolchain_tag ;;
  toolchain-base)
    [ $# -eq 1 ] || usage
    ensure_toolchain_base ;;
  toolchain)
    [ $# -eq 1 ] || usage
    ensure_toolchain ;;
  revision)
    [ $# -eq 1 ] || usage
    revision ;;
  build)
    [ $# -eq 2 ] || usage
    profile=$2
    sh "$root/scripts/checked-name.sh" image-profile "$profile" || exit 2
    tag=$(ensure_toolchain | tail -n 1)
    app_version=$(version)
    created=$(date -u +%Y-%m-%dT%H:%M:%SZ)
    image=konbini-$profile:smoke
    docker build --network=none \
      --build-arg "TOOLCHAIN=$tag" \
      --build-arg "PROFILE=$profile" \
      --build-arg "REVISION=$(revision)" \
      --build-arg "VERSION=$app_version" \
      --build-arg "CREATED=$created" \
      --tag "$image" "$root" >&2
    printf '%s\n' "$image" ;;
  *)
    usage ;;
esac
