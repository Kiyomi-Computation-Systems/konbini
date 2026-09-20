#!/usr/bin/env bash
# Generate Phase 00 operational-topology evidence from pinned predecessor commits.
#
# Usage:
#   extract-operational-inventory.sh [--check INVENTORY] \
#     AKAIBU_ROOT SHIMBUN_ROOT OLD_KONBINI_ROOT

set -eu
set -o pipefail

check_inventory=
if [ "${1:-}" = "--check" ]; then
  if [ "$#" -ne 5 ]; then
    printf '%s\n' "usage: $0 --check INVENTORY AKAIBU_ROOT SHIMBUN_ROOT OLD_KONBINI_ROOT" >&2
    exit 64
  fi
  check_inventory=$2
  shift 2
fi

if [ "$#" -ne 3 ]; then
  printf '%s\n' "usage: $0 [--check INVENTORY] AKAIBU_ROOT SHIMBUN_ROOT OLD_KONBINI_ROOT" >&2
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
    printf '%s\n' "not a Git worktree: $predecessor_root" >&2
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
    printf '%s\n' "missing pinned commit $commit in $predecessor_root" >&2
    exit 69
  fi
done

work_dir=$(mktemp -d "${TMPDIR:-/tmp}/kcs-konbini-operational.XXXXXX")
source_rows=$work_dir/source-rows.tsv
evidence_file=$work_dir/evidence.tsv
declared_file=$work_dir/declared.tsv

cleanup() {
  rm -rf "$work_dir"
}
trap cleanup EXIT HUP INT TERM

append-match() {
  local predecessor=$1 predecessor_root=$2 commit=$3 artifact_kind=$4 artifact_name=$5
  local source_path=$6 pattern=$7 source_line

  if ! source_line=$(git -C "$predecessor_root" show "$commit:$source_path" |
                        awk -v pattern="$pattern" '
                          $0 ~ pattern { count++; line = FNR }
                          END { if (count != 1) exit 1; print line }'); then
    printf '%s\n' "expected one $artifact_kind/$artifact_name source match in $source_path" >&2
    exit 70
  fi
  printf '%s\t%s\t%s\t%s\t%s:%s\n' \
    "$predecessor" "$commit" "$artifact_kind" "$artifact_name" "$source_path" "$source_line" \
    >> "$source_rows"
}

append-akaibu-artifacts() {
  append-match akaibu "$akaibu_root" "$akaibu_commit" command serve src/main.lisp "^[()]defun main"
  append-match akaibu "$akaibu_root" "$akaibu_commit" command repl src/main.lisp "^[()]defun run-repl"
  append-match akaibu "$akaibu_root" "$akaibu_commit" command import src/main.lisp "^[()]defun run-import"
  append-match akaibu "$akaibu_root" "$akaibu_commit" command refetch-errors src/main.lisp "^[()]defun run-refetch-errors"
  append-match akaibu "$akaibu_root" "$akaibu_commit" command archive-backfill src/main.lisp "^[()]defun run-archive-backfill"
  append-match akaibu "$akaibu_root" "$akaibu_commit" worker metadata-fetcher src/fetcher.lisp "^[()]defun start-fetcher"
  append-match akaibu "$akaibu_root" "$akaibu_commit" worker-supervisor metadata-fetcher src/main.lisp "^[()]defun run-server"
  append-match akaibu "$akaibu_root" "$akaibu_commit" external-host bookmark-metadata-url src/fetcher.lisp "^[()]defun %dexador-get"
  append-match akaibu "$akaibu_root" "$akaibu_commit" health-check liveness src/http.lisp "ningle:route app \\\"/health\\\""
  append-match akaibu "$akaibu_root" "$akaibu_commit" health-check readiness src/http.lisp "ningle:route app \\\"/health/ready\\\""
  append-match akaibu "$akaibu_root" "$akaibu_commit" health-check fetcher-status src/http-fetcher.lisp "^[()]defun fetcher-status-response"
  append-match akaibu "$akaibu_root" "$akaibu_commit" shutdown metadata-fetcher src/fetcher.lisp "^[()]defun stop-fetcher"
}

append-shimbun-artifacts() {
  append-match shimbun "$shimbun_root" "$shimbun_commit" command serve src/cli.lisp "^[()]defun run-serve"
  append-match shimbun "$shimbun_root" "$shimbun_commit" command repl src/cli.lisp "^[()]defun run-repl"
  append-match shimbun "$shimbun_root" "$shimbun_commit" command migrate src/cli.lisp "^[()]defun run-migrate"
  append-match shimbun "$shimbun_root" "$shimbun_commit" command verify-db src/cli.lisp "^[()]defun run-verify-db"
  append-match shimbun "$shimbun_root" "$shimbun_commit" worker rss-scheduler src/scheduler.lisp "^[()]defun start-scheduler"
  append-match shimbun "$shimbun_root" "$shimbun_commit" worker-work feed-poll src/rss.lisp "^[()]defun update-due-feeds"
  append-match shimbun "$shimbun_root" "$shimbun_commit" worker-work retention src/retention.lisp "^[()]defun run-retention"
  append-match shimbun "$shimbun_root" "$shimbun_commit" external-host feed-url src/rss.lisp "^[()]defun http-fetch-feed"
  append-match shimbun "$shimbun_root" "$shimbun_commit" health-check liveness src/api.lisp "^[()]defun health-payload"
  append-match shimbun "$shimbun_root" "$shimbun_commit" health-check readiness src/api.lisp "^[()]defun readiness-response"
  append-match shimbun "$shimbun_root" "$shimbun_commit" pool-check readiness-checkout src/pool.lisp "^[()]defun pool-ready-p"
  append-match shimbun "$shimbun_root" "$shimbun_commit" shutdown rss-scheduler src/scheduler.lisp "^[()]defun stop-scheduler"
}

append-old-konbini-artifacts() {
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" command serve src/main.lisp "^[()]defun run-server"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" command repl src/main.lisp "^[()]defun run-repl"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" command version src/main.lisp "^[()]defun run-version"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" external-host shimbun-api src/handlers/shimbun-handlers.lisp "^[()]defun initialize-shimbun-client"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" external-host akaibu-api src/handlers/akaibu-handlers.lisp "^[()]defun initialize-akaibu-integration"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" external-host openweather-api src/handlers/weather-handlers.lisp "^[()]defun initialize-weather-client"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" cache remote-response src/response-cache.lisp "^[()]defun make-response-cache"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" cache weather-ttl src/clients/weather.lisp "^[()]defun make-ttl-cache"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" cache tag-response src/handlers/tag-cache.lisp "^[()]defun initialize-tag-cache"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" circuit-breaker shimbun-remote src/clients/shimbun.lisp "^[()]defun make-shimbun-client"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" circuit-breaker akaibu-remote src/clients/akaibu.lisp "^[()]defun make-akaibu-client"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" circuit-breaker weather-remote src/clients/weather.lisp "^[()]defun make-weather-client"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" health-check remote-degradation src/server.lisp "^[()]defun health-check-handler"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" shutdown signal-driven-server-stop src/main.lisp "^[()]defun handle-shutdown-signal"
  append-match old-konbini "$old_konbini_root" "$old_konbini_commit" server-lifecycle http-server src/server.lisp "^[()]defun start-server"
}

append-akaibu-artifacts
append-shimbun-artifacts
append-old-konbini-artifacts

{
  printf '%s\n' $'predecessor\tcommit\tartifact_kind\tartifact_name\tsource'
  LC_ALL=C sort -t $'\t' -k1,1 -k3,3 -k4,4 "$source_rows"
} > "$evidence_file"

if ! awk -F '\t' '
  NR == 1 { next }
  { count[$1]++ }
  END {
    if (count["akaibu"] != 12 || count["shimbun"] != 12 || count["old-konbini"] != 15)
      exit 1
  }
' "$evidence_file"; then
  printf '%s\n' "unexpected pinned operational-artifact count" >&2
  exit 70
fi

if [ -z "$check_inventory" ]; then
  cat "$evidence_file"
  exit 0
fi

if [ ! -f "$check_inventory" ]; then
  printf '%s\n' "inventory does not exist: $check_inventory" >&2
  exit 66
fi

printf '%s\n' $'predecessor\tcommit\tartifact_kind\tartifact_name\tsource' > "$declared_file"
if ! awk -F '\t' -v OFS='\t' '
  NR == 1 {
    if (NF != 10 || $1 != "predecessor" || $2 != "commit" ||
        $3 != "artifact_kind" || $4 != "artifact_name" || $10 != "source") exit 2
    next
  }
  NF != 10 { exit 3 }
  { print $1, $2, $3, $4, $10 }
' "$check_inventory" | LC_ALL=C sort -t $'\t' -k1,1 -k3,3 -k4,4 >> "$declared_file"; then
  printf '%s\n' "invalid operational inventory shape: $check_inventory" >&2
  exit 65
fi

diff -u "$evidence_file" "$declared_file"
