#!/usr/bin/env bash
# Generate Phase 00 schema evidence from the pinned predecessor commits.
#
# Usage:
#   extract-schema-inventory.sh [--check INVENTORY] \
#     AKAIBU_ROOT SHIMBUN_ROOT OLD_KONBINI_ROOT
#
# Without --check, standard output is the mechanically extracted schema evidence.
# With --check, the table's source-evidence columns are compared to that output.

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

work_dir=$(mktemp -d "${TMPDIR:-/tmp}/kcs-konbini-schema.XXXXXX")
source_rows=$work_dir/source-rows.tsv
evidence_file=$work_dir/evidence.tsv
declared_file=$work_dir/declared.tsv

cleanup() {
  rm -rf "$work_dir"
}
trap cleanup EXIT HUP INT TERM

append-akaibu-schema() {
  git -C "$akaibu_root" show "$akaibu_commit:src/migrations.lisp" |
    awk -v commit="$akaibu_commit" '
      function name_after(line, prefix, parts) {
        sub("^.*" prefix, "", line)
        split(line, parts, /[ (]/)
        return parts[1]
      }
      BEGIN { OFS = "\t" }
      /:id "/ {
        line = $0
        sub(/^.*:id "/, "", line)
        split(line, parts, "\"")
        migration = parts[1]
        print "akaibu", commit, "active", "migration", migration, migration,
          "src/migrations.lisp:" FNR
        next
      }
      /CREATE VIRTUAL TABLE/ {
        print "akaibu", commit, "active", "virtual-table",
          name_after($0, "CREATE VIRTUAL TABLE "), migration,
          "src/migrations.lisp:" FNR
        next
      }
      /CREATE TABLE/ {
        print "akaibu", commit, "active", "table",
          name_after($0, "CREATE TABLE "), migration,
          "src/migrations.lisp:" FNR
        next
      }
      /CREATE .*INDEX/ {
        print "akaibu", commit, "active", "index",
          name_after($0, "INDEX "), migration,
          "src/migrations.lisp:" FNR
        next
      }
      /ALTER TABLE .* ADD COLUMN/ {
        line = $0
        sub(/^.*ALTER TABLE /, "", line)
        split(line, parts, /[ ;]/)
        print "akaibu", commit, "active", "schema-evolution",
          parts[1] "." parts[4], migration, "src/migrations.lisp:" FNR
      }
    ' >> "$source_rows"

  git -C "$akaibu_root" show "$akaibu_commit:src/store.lisp" |
    awk -v commit="$akaibu_commit" '
      BEGIN { OFS = "\t" }
      /CREATE TABLE IF NOT EXISTS schema_migrations/ {
        print "akaibu", commit, "active", "table", "schema_migrations",
          "runtime-bookkeeping", "src/store.lisp:" FNR
      }
    ' >> "$source_rows"
}

append-shimbun-active-schema() {
  git -C "$shimbun_root" show "$shimbun_commit:src/migrations.lisp" |
    awk -v commit="$shimbun_commit" '
      function unquote(line) {
        gsub(/\\/, "", line)
        gsub(/"/, "", line)
        return line
      }
      function name_after(line, prefix, parts) {
        line = unquote(line)
        sub("^.*" prefix, "", line)
        split(line, parts, /[ (]/)
        return parts[1]
      }
      BEGIN { OFS = "\t" }
      /:id "/ {
        line = $0
        sub(/^.*:id "/, "", line)
        split(line, parts, "\"")
        migration = parts[1]
        print "shimbun", commit, "active", "migration", migration, migration,
          "src/migrations.lisp:" FNR
        next
      }
      /CREATE TABLE/ {
        print "shimbun", commit, "active", "table",
          name_after($0, "CREATE TABLE "), migration,
          "src/migrations.lisp:" FNR
        next
      }
      /CREATE INDEX/ {
        print "shimbun", commit, "active", "index",
          name_after($0, "CREATE INDEX "), migration,
          "src/migrations.lisp:" FNR
      }
    ' >> "$source_rows"

  git -C "$shimbun_root" show "$shimbun_commit:src/database.lisp" |
    awk -v commit="$shimbun_commit" '
      BEGIN { OFS = "\t" }
      /CREATE TABLE IF NOT EXISTS schema_migrations/ {
        print "shimbun", commit, "active", "table", "schema_migrations",
          "runtime-bookkeeping", "src/database.lisp:" FNR
      }
    ' >> "$source_rows"
}

append-shimbun-archive-schema() {
  git -C "$shimbun_root" show "$shimbun_commit:src/retention.lisp" |
    awk -v commit="$shimbun_commit" '
      function name_after(line, prefix, parts) {
        gsub(/"/, "", line)
        sub("^.*" prefix, "", line)
        split(line, parts, /[ (]/)
        return parts[1]
      }
      BEGIN { OFS = "\t" }
      /"CREATE TABLE IF NOT EXISTS/ {
        print "shimbun", commit, "retention-archive", "table",
          name_after($0, "CREATE TABLE IF NOT EXISTS "), "retention-unversioned",
          "src/retention.lisp:" FNR
        next
      }
      /dbi:do-sql/ && /ALTER TABLE .* ADD COLUMN/ {
        line = $0
        gsub(/\\/, "", line)
        gsub(/"/, "", line)
        sub(/^.*ALTER TABLE /, "", line)
        split(line, parts, /[ ;]/)
        print "shimbun", commit, "retention-archive", "schema-evolution",
          parts[1] "." parts[4], "retention-unversioned",
          "src/retention.lisp:" FNR
      }
    ' >> "$source_rows"
}

append-old-konbini-schema() {
  git -C "$old_konbini_root" show "$old_konbini_commit:src/stores/city-store.lisp" |
    awk -v commit="$old_konbini_commit" '
      function name_after(line, prefix, parts) {
        gsub(/"/, "", line)
        sub("^.*" prefix, "", line)
        split(line, parts, /[ (]/)
        return parts[1]
      }
      BEGIN { OFS = "\t" }
      /"CREATE TABLE IF NOT EXISTS cities/ {
        print "old-konbini", commit, "shared", "table", "cities", "unversioned",
          "src/stores/city-store.lisp:" FNR
        next
      }
      /"ALTER TABLE cities ADD COLUMN/ {
        print "old-konbini", commit, "shared", "schema-evolution",
          "cities." name_after($0, "ALTER TABLE cities ADD COLUMN "), "unversioned",
          "src/stores/city-store.lisp:" FNR
      }
    ' >> "$source_rows"

  git -C "$old_konbini_root" show "$old_konbini_commit:src/stores/akaibu-identity.lisp" |
    awk -v commit="$old_konbini_commit" '
      BEGIN { OFS = "\t" }
      /"CREATE TABLE IF NOT EXISTS akaibu_identity/ {
        print "old-konbini", commit, "shared", "table", "akaibu_identity",
          "unversioned", "src/stores/akaibu-identity.lisp:" FNR
      }
    ' >> "$source_rows"
}

append-akaibu-schema
append-shimbun-active-schema
append-shimbun-archive-schema
append-old-konbini-schema

{
  printf '%s\n' \
    $'predecessor\tcommit\tdatabase_scope\tartifact_kind\tartifact_name\tmigration_or_strategy\tsource'
  LC_ALL=C sort -t $'\t' -k1,1 -k3,3 -k4,4 -k5,5 "$source_rows"
} > "$evidence_file"

if ! awk -F '\t' '
  NR == 1 { next }
  { count[$1]++ }
  END {
    if (count["akaibu"] != 34 || count["shimbun"] != 21 ||
        count["old-konbini"] != 4) {
      exit 1
    }
  }
' "$evidence_file"; then
  printf '%s\n' "unexpected pinned schema-artifact count" >&2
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

printf '%s\n' \
  $'predecessor\tcommit\tdatabase_scope\tartifact_kind\tartifact_name\tmigration_or_strategy\tsource' \
  > "$declared_file"

if ! awk -F '\t' -v OFS='\t' '
  NR == 1 {
    if (NF != 11 || $1 != "predecessor" || $2 != "commit" ||
        $3 != "database_scope" || $4 != "artifact_kind" ||
        $5 != "artifact_name" || $6 != "migration_or_strategy" ||
        $10 != "source") {
      exit 2
    }
    next
  }
  NF != 11 { exit 3 }
  { print $1, $2, $3, $4, $5, $6, $10 }
' "$check_inventory" | LC_ALL=C sort -t $'\t' -k1,1 -k3,3 -k4,4 -k5,5 >> "$declared_file"; then
  printf '%s\n' "invalid schema inventory shape: $check_inventory" >&2
  exit 65
fi

diff -u "$evidence_file" "$declared_file"
