#!/bin/sh
# `make openapi` (ADR 0008, "Validation, artifacts, and publication"; Phase 2
# plan, WP20). Twice from an empty output directory it writes the same bytes,
# and the digest file is the digest of the document. That the document is the
# one the built executable serves is asserted in serve-test.sh. And
# scripts/check-openapi.lisp, which `make check-openapi` runs, ends with status
# 1 and a line that says why on a publication fault and on a stale document,
# and with status 0 on the tree as it is; its faults are planted in a scratch
# directory, never in the tree.
#
#   MAKE=make sh scripts/tests/openapi-test.sh
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
cd "$root" || exit 1
make=${MAKE:-make}
document=build/openapi/openapi.json
digest=$document.sha256
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
trap 'exit 130' INT TERM

fail() { printf 'FAIL %s\n' "$1" >&2; exit 1; }
ok()   { printf 'ok   %s\n' "$1"; }

# compose N: empty the output directory, run `make openapi`, keep the two
# files as $tmp/N.json and $tmp/N.sha256.
compose() {
  rm -rf build/openapi
  "$make" --no-print-directory openapi PROFILE=spine >"$tmp/out" 2>&1 </dev/null || {
    sed 's/^/     /' "$tmp/out" >&2
    fail "make openapi PROFILE=spine, run $1"
  }
  [ -s "$document" ] || fail "run $1 wrote no $document"
  [ -s "$digest" ] || fail "run $1 wrote no $digest"
  cp "$document" "$tmp/$1.json"
  cp "$digest" "$tmp/$1.sha256"
}

compose 1
compose 2
cmp -s "$tmp/1.json" "$tmp/2.json" || fail "two runs gave different documents"
ok "two runs from an empty directory give the same document"
cmp -s "$tmp/1.sha256" "$tmp/2.sha256" || fail "two runs gave different digest files"
ok "two runs from an empty directory give the same digest file"

printf 'sha256:%s\n' "$(sha256sum "$document" | cut -d' ' -f1)" >"$tmp/expected"
cmp -s "$tmp/expected" "$digest" || fail "the digest file is not sha256: and the digest of the document"
ok "the digest file is the document's digest"

# check [OPTION...]: scripts/check-openapi.lisp, its status and output kept.
check() {
  scripts/sbcl-sealed.sh --non-interactive --load scripts/check-openapi.lisp \
    --end-toplevel-options "$@" >"$tmp/out" 2>&1 </dev/null
  status=$?
}

expect() {
  wanted=$1 pattern=$2 name=$3
  if [ "$status" != "$wanted" ] || ! grep -q -- "$pattern" "$tmp/out"; then
    sed 's/^/     /' "$tmp/out" >&2
    fail "$name: status $status"
  fi
  ok "$name"
}

check
expect 0 '^check-openapi: 0 faults$' "the tree as it is has no fault"

base=build/openapi/apps/konbini/openapi/base.json
sed 's/"request_id":"0190f5a1/"requestId":"0190f5a1/' "$base" >"$tmp/base.json"
cmp -s "$base" "$tmp/base.json" && fail "the publication fault was not planted"
check --base "$tmp/base.json"
expect 1 '^check-openapi: profile spine, enabled [^:]*: not-snake-case at "/' \
  "a publication fault is a line with profile, enablement, reason and pointer"

# an example that breaks its schema, of a parameter and of a header
plant_example() { # NAME SED-SCRIPT POINTER
  sed "$2" "$base" >"$tmp/base.json"
  cmp -s "$base" "$tmp/base.json" && fail "the example of $1 was not planted"
  check --base "$tmp/base.json"
  expect 1 "^check-openapi: profile spine, enabled [^:]*: invalid-example at \"$3\"" \
    "the example of $1 is held to its schema"
}
plant_example "a parameter" 's/"in":"query","name":"limit"/"example":"many",&/' \
  /components/parameters/PageLimit/example
plant_example "a header" 's/"RetryAfter":{/&"example":"soon",/' \
  /components/headers/RetryAfter/example

# a stale document, and beside it a leftover file that holds what is compiled in
stale='^check-openapi: profile spine: the OpenAPI document compiled in for the application '
mkdir -p "$tmp/tree/build" && cp -r build/openapi "$tmp/tree/build/openapi"
printf ' ' >>"$tmp/tree/$base"
check --root "$tmp/tree/"
expect 1 "$stale" "a stale document ends the run"
mkdir -p "$tmp/tree/build/openapi/old" && cp "$base" "$tmp/tree/build/openapi/old/x.json"
check --root "$tmp/tree/"
expect 1 "$stale" "a leftover file does not make a stale document current"
