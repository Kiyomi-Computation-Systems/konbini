#!/usr/bin/env bash
# Generate the Phase 00 predecessor route inventory from pinned source commits.
#
# Usage:
#   extract-route-inventory.sh AKAIBU_ROOT SHIMBUN_ROOT OLD_KONBINI_ROOT
#
# The result is written to standard output as TSV so a caller can compare it
# against route-inventory.tsv without this script modifying any predecessor.

set -eu
set -o pipefail

if [ "$#" -ne 3 ]; then
  echo "usage: $0 AKAIBU_ROOT SHIMBUN_ROOT OLD_KONBINI_ROOT" >&2
  exit 64
fi

akaibu_root=$1
shimbun_root=$2
old_konbini_root=$3

akaibu_commit=1a023a200e308bf7829beb8ce54dae9ff8dab118
shimbun_commit=2debe198b1e90585a6770ecc6d358b1531c6c18e
old_konbini_commit=d5fb4b82f0c7db74a980ecb4ecbb5d84822356cc

for predecessor_root in "$akaibu_root" "$shimbun_root" "$old_konbini_root"; do
  if ! git -C "$predecessor_root" rev-parse --is-inside-work-tree >/dev/null 2>&1; then
    echo "not a Git worktree: $predecessor_root" >&2
    exit 66
  fi
done

for pinned_identity in \
  "$akaibu_root:$akaibu_commit" \
  "$shimbun_root:$shimbun_commit" \
  "$old_konbini_root:$old_konbini_commit"; do
  predecessor_root=${pinned_identity%%:*}
  commit=${pinned_identity#*:}
  if ! git -C "$predecessor_root" cat-file -e "$commit^{commit}" 2>/dev/null; then
    echo "missing pinned commit $commit in $predecessor_root" >&2
    exit 69
  fi
done

work_dir=$(mktemp -d "${TMPDIR:-/tmp}/kcs-konbini-routes.XXXXXX")
docs_file=$work_dir/openapi.tsv
routes_file=$work_dir/routes.tsv

cleanup() {
  rm -rf "$work_dir"
}
trap cleanup EXIT HUP INT TERM

append-openapi-routes() {
  predecessor_root=$1
  commit=$2
  predecessor=$3
  spec_file=$4
  route_prefix=$5

  git -C "$predecessor_root" show "$commit:$spec_file" |
    awk -v predecessor="$predecessor" -v commit="$commit" \
      -v spec_file="$spec_file" -v route_prefix="$route_prefix" '
      BEGIN { OFS = "\t" }
      /^  \/[^[:space:]]*:[[:space:]]*$/ {
        path_template = $1
        sub(/:$/, "", path_template)
        next
      }
      /^    (get|post|put|patch|delete|options|head|trace):[[:space:]]*$/ {
        method = $1
        sub(/:$/, "", method)
        print predecessor, commit, toupper(method), path_template,
          spec_file ":" FNR, route_prefix
      }
    ' >> "$docs_file"
}

append-direct-routes() {
  predecessor_root=$1
  commit=$2
  predecessor=$3
  source_file=$4
  route_prefix=$5

  git -C "$predecessor_root" show "$commit:$source_file" |
    awk -v predecessor="$predecessor" -v commit="$commit" \
      -v source_file="$source_file" -v route_prefix="$route_prefix" '
      function normalize(path_template, before, parameter, after) {
        while (match(path_template, /:[[:alnum:]_-]+/)) {
          before = substr(path_template, 1, RSTART - 1)
          parameter = substr(path_template, RSTART + 1, RLENGTH - 1)
          after = substr(path_template, RSTART + RLENGTH)
          path_template = before "{" parameter "}" after
        }
        return path_template
      }
      BEGIN { OFS = "\t" }
      /ningle:route app "/ && /:method :[[:alpha:]]+/ {
        route = $0
        sub(/^.*ningle:route app "/, "", route)
        split(route, quoted, "\"")
        path_template = normalize(quoted[1])
        match($0, /:method :[[:alpha:]]+/)
        method = substr($0, RSTART + 9, RLENGTH - 9)
        print predecessor, commit, toupper(method), path_template,
          source_file ":" FNR, route_prefix
      }
    ' >> "$routes_file"
}

append-shimbun-routes() {
  predecessor_root=$1
  commit=$2

  git -C "$predecessor_root" show "$commit:src/api.lisp" |
    awk -v commit="$commit" '
      function normalize(path_template, before, parameter, after) {
        while (match(path_template, /:[[:alnum:]_-]+/)) {
          before = substr(path_template, 1, RSTART - 1)
          parameter = substr(path_template, RSTART + 1, RLENGTH - 1)
          after = substr(path_template, RSTART + RLENGTH)
          path_template = before "{" parameter "}" after
        }
        return path_template
      }
      function print_route(method, path_template, route_prefix) {
        print "shimbun", commit, toupper(method), normalize(path_template),
          "src/api.lisp:" FNR, route_prefix
      }
      BEGIN { OFS = "\t" }
      /ningle:route \*app\* \(prefix-route "/ && /:method :[[:alpha:]]+/ {
        route = $0
        sub(/^.*prefix-route "/, "", route)
        split(route, quoted, "\"")
        match($0, /:method :[[:alpha:]]+/)
        method = substr($0, RSTART + 9, RLENGTH - 9)
        print_route(method, quoted[1], "ROUTE_PREFIX + ")
      }
      /ningle:route \*app\* "\*"/ && /:method :[[:alpha:]]+/ {
        match($0, /:method :[[:alpha:]]+/)
        method = substr($0, RSTART + 9, RLENGTH - 9)
        print_route(method, "*", "")
      }
    ' >> "$routes_file"
}

append-openapi-routes "$akaibu_root" "$akaibu_commit" "akaibu" \
  "docs/openapi.yaml" ""
append-direct-routes "$akaibu_root" "$akaibu_commit" "akaibu" "src/http.lisp" ""
append-direct-routes "$akaibu_root" "$akaibu_commit" "akaibu" \
  "src/http-bookmarks.lisp" ""
append-direct-routes "$akaibu_root" "$akaibu_commit" "akaibu" "src/http-delta.lisp" ""
append-direct-routes "$akaibu_root" "$akaibu_commit" "akaibu" "src/http-export.lisp" ""
append-direct-routes "$akaibu_root" "$akaibu_commit" "akaibu" "src/http-fetcher.lisp" ""
append-direct-routes "$akaibu_root" "$akaibu_commit" "akaibu" "src/http-tags.lisp" ""

append-openapi-routes "$shimbun_root" "$shimbun_commit" "shimbun" "openapi.yaml" \
  "ROUTE_PREFIX + "
append-shimbun-routes "$shimbun_root" "$shimbun_commit"

append-openapi-routes "$old_konbini_root" "$old_konbini_commit" "old-konbini" \
  "openapi/konbini.yaml" ""
append-direct-routes "$old_konbini_root" "$old_konbini_commit" "old-konbini" \
  "src/server.lisp" ""

printf '%s\n' \
  $'predecessor\tcommit\tmethod\tpath_template\topenapi_present\tregistered_present\tcomparison\topenapi_source\tregistration_source\teffective_path_template\tdiscrepancy_note'

awk -F '\t' -v OFS='\t' '
  NR == FNR {
    key = $1 SUBSEP $2 SUBSEP $3 SUBSEP $4
    openapi_source[key] = $5
    openapi_prefix[key] = $6
    keys[key] = 1
    next
  }
  {
    key = $1 SUBSEP $2 SUBSEP $3 SUBSEP $4
    registration_source[key] = $5
    registration_prefix[key] = $6
    keys[key] = 1
  }
  END {
    for (key in keys) {
      split(key, fields, SUBSEP)
      has_openapi = key in openapi_source
      has_registration = key in registration_source
      documented = has_openapi ? "yes" : "no"
      registered = has_registration ? "yes" : "no"
      effective_path = (has_registration ? registration_prefix[key] : openapi_prefix[key]) \
        fields[4]
      openapi_provenance = has_openapi ? openapi_source[key] : "-"
      registration_provenance = has_registration ? registration_source[key] : "-"

      if (has_openapi && has_registration) {
        comparison = "matched"
        note = "-"
      } else if (has_openapi) {
        comparison = "openapi-only"
        note = "OpenAPI operation has no committed route registration"
      } else if (fields[3] == "OPTIONS" && fields[4] == "*") {
        comparison = "registered-only-transport"
        note = "CORS wildcard preflight registration is intentionally outside OpenAPI"
      } else {
        comparison = "registered-only"
        note = "Committed route registration has no OpenAPI operation"
      }

      print fields[1], fields[2], fields[3], fields[4], documented, registered,
        comparison, openapi_provenance, registration_provenance, effective_path, note
    }
  }
' "$docs_file" "$routes_file" |
  LC_ALL=C sort -t $'\t' -k1,1 -k3,3 -k4,4
