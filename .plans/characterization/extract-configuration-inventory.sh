#!/usr/bin/env bash
# Generate the Phase 00 environment-read evidence from pinned source commits.
#
# Usage:
#   extract-configuration-inventory.sh [--check INVENTORY] \
#     AKAIBU_ROOT SHIMBUN_ROOT OLD_KONBINI_ROOT
#
# Without --check, write the mechanically extracted variable/source rows as TSV
# to standard output. With --check, verify the source-evidence columns in the
# enriched inventory without modifying a predecessor or the inventory.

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

work_dir=$(mktemp -d "${TMPDIR:-/tmp}/kcs-konbini-config.XXXXXX")
source_rows=$work_dir/source-rows.tsv
evidence_file=$work_dir/evidence.tsv
declared_file=$work_dir/declared.tsv

cleanup() {
  rm -rf "$work_dir"
}
trap cleanup EXIT HUP INT TERM

append-akaibu-variables() {
  git -C "$akaibu_root" show "$akaibu_commit:src/config.lisp" |
    awk -v commit="$akaibu_commit" '
      BEGIN { OFS = "\t" }
      /^\(defun load-config/ { in_load_config = 1 }
      in_load_config {
        remaining = $0
        while (match(remaining, /"AKAIBU_[A-Z0-9_]+"/)) {
          variable = substr(remaining, RSTART + 1, RLENGTH - 2)
          if (!seen[variable]++) {
            print "akaibu", commit, variable, "src/config.lisp:" FNR
          }
          remaining = substr(remaining, RSTART + RLENGTH)
        }
      }
    ' >> "$source_rows"
}

append-shimbun-variables() {
  git -C "$shimbun_root" show "$shimbun_commit:src/config.lisp" |
    awk -v commit="$shimbun_commit" '
      BEGIN { OFS = "\t" }
      /\(getenv "/ {
        remaining = $0
        while (match(remaining, /\(getenv "[A-Z0-9_]+"/)) {
          variable = substr(remaining, RSTART + 9, RLENGTH - 10)
          if (!seen[variable]++) {
            print "shimbun", commit, variable, "src/config.lisp:" FNR
          }
          remaining = substr(remaining, RSTART + RLENGTH)
        }
      }
    ' >> "$source_rows"
}

append-old-konbini-variables() {
  git -C "$old_konbini_root" show "$old_konbini_commit:src/config.lisp" |
    awk -v commit="$old_konbini_commit" '
      BEGIN { OFS = "\t" }
      /\(get-env "/ {
        remaining = $0
        while (match(remaining, /\(get-env "[A-Z0-9_]+"/)) {
          variable = substr(remaining, RSTART + 10, RLENGTH - 11)
          if (!seen[variable]++) {
            print "old-konbini", commit, variable, "src/config.lisp:" FNR
          }
          remaining = substr(remaining, RSTART + RLENGTH)
        }
      }
    ' >> "$source_rows"
}

append-akaibu-variables
append-shimbun-variables
append-old-konbini-variables

{
  printf '%s\n' $'predecessor\tcommit\tenvironment_variable\tsource'
  LC_ALL=C sort -t $'\t' -k1,1 -k3,3 "$source_rows"
} > "$evidence_file"

if ! awk -F '\t' '
  NR == 1 { next }
  { count[$1]++ }
  END {
    if (count["akaibu"] != 14 || count["shimbun"] != 16 || count["old-konbini"] != 30) {
      exit 1
    }
  }
' "$evidence_file"; then
  printf '%s\n' "unexpected pinned configuration-variable count" >&2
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

printf '%s\n' $'predecessor\tcommit\tenvironment_variable\tsource' > "$declared_file"

if ! awk -F '\t' -v OFS='\t' '
  NR == 1 {
    if (NF != 12 || $1 != "predecessor" || $2 != "commit" ||
        $3 != "environment_variable" || $10 != "source") {
      exit 2
    }
    next
  }
  NF != 12 { exit 3 }
  { print $1, $2, $3, $10 }
' "$check_inventory" | LC_ALL=C sort -t $'\t' -k1,1 -k3,3 >> "$declared_file"; then
  printf '%s\n' "invalid configuration inventory shape: $check_inventory" >&2
  exit 65
fi

diff -u "$evidence_file" "$declared_file"
