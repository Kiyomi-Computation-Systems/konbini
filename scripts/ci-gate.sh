#!/bin/sh
# The one check a merge to main requires (ADR 0015 AC 1): say whether a CI
# run as a whole passed.
#
#   sh scripts/ci-gate.sh CHANGES RUN CHECK SMOKE
#
# CHANGES, CHECK and SMOKE are the results GitHub gives the `changes`,
# `check` and `docker-smoke` jobs; RUN is what `changes` decided. `check` is
# one job with a matrix, `make check-tests` and `make check-processes` on each
# architecture: its one result is success only when all of them passed. Exit 0
# when the decision was made and either every heavy job passed, or none was
# needed and all were skipped. Exit 1 for anything else, a cancelled job and
# a missing argument included.
set -u

refuse() {
  printf 'ci gate: %s\n' "$1" >&2
  exit 1
}

[ $# -eq 4 ] || refuse "expected four arguments, got $#"
changes=$1
run=$2
check=$3
smoke=$4
printf 'ci gate: changes=%s run=%s check=%s docker-smoke=%s\n' "$changes" "$run" "$check" "$smoke"

[ "$changes" = success ] || refuse 'the changed paths were not read'
case $run in
  true)
    [ "$check" = success ] || refuse 'make check did not pass'
    [ "$smoke" = success ] || refuse 'make docker-smoke did not pass' ;;
  false)
    [ "$check" = skipped ] || refuse 'make check was not skipped'
    [ "$smoke" = skipped ] || refuse 'make docker-smoke was not skipped' ;;
  *) refuse 'no decision on the heavy jobs' ;;
esac
