#!/bin/sh
# `make check-openapi-sources`: scripts/openapi-sources.lisp, which
# `make openapi-sources` runs, refuses a faulty source by name with status 1
# and writes the canonical JSON of a good one. It works in a scratch
# directory, given to the script as the root the sources are named from.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
cd "$root" || exit 2
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM
failed=0

run() {
  scripts/sbcl-sealed.sh --non-interactive --load scripts/openapi-sources.lisp \
    --end-toplevel-options --root "$tmp/" "$@" >"$tmp/out" 2>&1 </dev/null
  status=$?
}

check() {
  name=$1
  shift
  if "$@"; then
    printf 'ok   %s\n' "$name"
  else
    printf 'FAIL %s\n' "$name" >&2
    cat "$tmp/out" >&2
    failed=1
  fi
}

# The keys are out of order, so that the canonical form is not the text.
cat >"$tmp/good.yaml" <<'YAML'
tags: []
paths: {}
capability: "a"
x-konbini-fragment: 1
YAML
run good.yaml
check "openapi-sources: a good source ends with status 0" [ "$status" = 0 ]
printf '%s' '{"capability":"a","paths":{},"tags":[],"x-konbini-fragment":1}' >"$tmp/expected"
check "openapi-sources: a good source is written in canonical form" \
  cmp -s "$tmp/expected" "$tmp/build/openapi/good.json"

refused() {
  source=$1
  what=$2
  run "$source"
  check "openapi-sources: $what ends with status 1" [ "$status" = 1 ]
  check "openapi-sources: $what is named in one line" \
    grep -q "^openapi-sources: $source: ." "$tmp/out"
  check "openapi-sources: $what writes nothing" \
    [ ! -e "$tmp/build/openapi/${source%.yaml}.json" ]
}

printf 'capability: [\n' >"$tmp/faulty.yaml"
refused faulty.yaml "a faulty YAML"

printf 'x-konbini-fragment: 1\ncapability: "a"\ncapability: "a"\ntags: []\npaths: {}\n' \
  >"$tmp/twice.yaml"
refused twice.yaml "a duplicate key"

printf 'x-konbini-fragment: 1\ncapability: "a"\ntags: []\npaths: {}\nbogus: 1\n' \
  >"$tmp/unchecked.yaml"
refused unchecked.yaml "a source that is no fragment"

cat >"$tmp/number.yaml" <<'YAML'
x-konbini-fragment: 1
capability: "a"
tags: [{name: "a"}]
paths:
  /x:
    get:
      operationId: "a.x"
      tags: ["a"]
      security: []
      responses:
        "200":
          description: "d"
          content:
            text/plain:
              schema: {type: "integer"}
              example: 123456789012345678901234567890
YAML
refused number.yaml "a number with no canonical form"

[ "$failed" = 0 ] || exit 1
echo "openapi-sources-test: passed"
