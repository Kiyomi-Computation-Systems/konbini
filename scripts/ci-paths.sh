#!/bin/sh
# Decide whether a set of changed files needs the heavy CI jobs.
#
#   sh scripts/ci-paths.sh <PATHS
#
# Reads one changed path a line and prints `true` or `false`. A change to
# documents or to a spike's recorded output alone needs no run, except the
# documents that `make check` reads: some of the plans, README.org, and any
# document under apps/, libraries/, scripts/ or services/. This is the rule the workflow's own
# filter applies to a push to main (.github/workflows/ci.yml);
# scripts/tests/ci-paths-test.sh holds the two together.
#
# When it cannot tell (no path, an empty line), the answer is `true`.
set -u

# needs_run PATH: exit 0 if a change to PATH needs the run.
needs_run() {
  case $1 in
    '') return 0 ;;
    README.org) return 0 ;;
    apps/*.org|apps/*.md|libraries/*.org|libraries/*.md|scripts/*.org|scripts/*.md) return 0 ;;
    services/*.org|services/*.md) return 0 ;;
    .plans/verification/*|.plans/state-machine-verification.org) return 0 ;;
    .plans/characterization/*-state-model.org)
      case ${1#.plans/characterization/} in */*) ;; *) return 0 ;; esac ;;
    .plans/decisions/0007-*.org|.plans/decisions/0018-*.org)
      case ${1#.plans/decisions/} in */*) ;; *) return 0 ;; esac ;;
  esac
  case $1 in
    *.org|*.md) return 1 ;;
    spikes/*/out/*)
      # `*` in a `case` pattern crosses a slash; a GitHub `*` does not.
      rest=${1#spikes/}
      case $rest in "${rest%%/*}"/out/*) return 1 ;; esac ;;
  esac
  return 0
}

seen=false
answer=false
while IFS= read -r path || [ -n "$path" ]; do
  seen=true
  if needs_run "$path"; then
    answer=true
  fi
done
if [ "$seen" = false ]; then
  answer=true
fi
printf '%s\n' "$answer"
