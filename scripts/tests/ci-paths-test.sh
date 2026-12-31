#!/bin/sh
# Tests for scripts/ci-paths.sh, which decides for a pull request whether its
# changed files need the heavy CI jobs. Needs no SBCL. Checks name
# themselves, and the exit status is non-zero if any failed.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
pass=0
fail=0

# answer EXPECTED NAME PATH...: the script's answer for these changed paths.
answer() {
  expected=$1; name=$2; shift 2
  got=$(printf '%s\n' "$@" | sh "$root/scripts/ci-paths.sh" 2>/dev/null)
  if [ "$got" = "$expected" ]; then
    pass=$((pass + 1)); printf 'ok   %s\n' "$name"
  else
    fail=$((fail + 1)); printf 'FAIL %s: expected %s, got %s\n' "$name" "$expected" "$got" >&2
  fi
}

# Documents and a spike's recorded output alone need no run.
answer false 'a plan alone needs no run' .plans/phase-01-platform-spine.org
answer false 'a ledger alone needs no run' .plans/characterization/failure-ledger.org
answer false 'a markdown file at the root needs no run' AGENTS.md
answer false 'a nested markdown file needs no run' spikes/platform-facts/notes/a.md
answer false 'an accepted record that no check reads needs no run' .plans/decisions/0005-sqlite.org
answer false 'recorded spike output needs no run' spikes/platform-facts/out/run-1/log.txt
answer false 'several documents need no run' README.md .plans/spike-plan.org spikes/x/out/a

# Everything else does.
answer true 'a source file needs a run' apps/konbini/src/serve.lisp
answer true 'a test script needs a run' scripts/tests/runtime-test.sh
answer true 'the workflow needs a run' .github/workflows/ci.yml
answer true 'the Makefile needs a run' Makefile
answer true 'the lockfile needs a run' ocicl.csv
answer true 'one source file among documents needs a run' README.md Makefile AGENTS.md
answer true 'spike code needs a run' spikes/platform-facts/probe.lisp
answer true 'a directory named out below a spike subdirectory is not its output' spikes/x/src/out/a.lisp
answer true 'a file named like a document needs a run' docs/notes.org.lisp
answer true 'a file named org needs a run' tools/org

# The documents that `make check` reads.
answer true 'a state model needs a run' .plans/characterization/shimbun-state-model.org
answer true 'ADR 0007 needs a run' .plans/decisions/0007-lifecycle.org
answer true 'ADR 0018 needs a run' .plans/decisions/0018-order.org
answer true 'the verification plan needs a run' .plans/state-machine-verification.org
answer true 'the coverage manifest needs a run' .plans/verification/state-machine-coverage.tsv
answer true 'a document under verification needs a run' .plans/verification/deep/notes.org
answer false 'a document below a state model name needs no run' .plans/characterization/x/a-state-model.org
answer false 'a document below an ADR 0007 name needs no run' .plans/decisions/0007-x/a.org

# Documents that `make check` reads beside the plans: the README, which holds
# the list of variables, and every document under the product's directories.
answer true 'the README needs a run' README.org
answer true 'a README of a library needs a run' libraries/openapi/schema/README.org
answer true 'a document fixture of a library needs a run' libraries/test-support/tests/fixtures/model-lint/a.org
answer true 'a markdown file under apps needs a run' apps/konbini/notes.md
answer true 'a document under scripts needs a run' scripts/notes.org
answer true 'a document of a service needs a run' services/koseki/README.org
answer true 'a markdown file of a service needs a run' services/koseki/tests/notes.md
answer false 'a README.org below another directory needs no run' spikes/x/README.org
answer false 'a directory that only ends in apps needs no run' docs/apps/a.org

# A name is read as it is written.
answer true 'a name that ends in a blank is not a document' 'AGENTS.md '
got=$(printf 'AGENTS.md\nMakefile' | sh "$root/scripts/ci-paths.sh" 2>/dev/null)
if [ "$got" = true ]; then
  pass=$((pass + 1)); printf 'ok   a last line without a newline is read\n'
else
  fail=$((fail + 1)); printf 'FAIL a last line without a newline is read: expected true, got %s\n' "$got" >&2
fi

# When it cannot tell, it asks for the run.
got=$(sh "$root/scripts/ci-paths.sh" </dev/null 2>/dev/null)
if [ "$got" = true ]; then
  pass=$((pass + 1)); printf 'ok   no path at all needs a run\n'
else
  fail=$((fail + 1)); printf 'FAIL no path at all: expected true, got %s\n' "$got" >&2
fi
answer true 'an empty line among documents needs a run' README.md '' AGENTS.md

# A push to main is filtered by the workflow itself, with the same rule
# written as GitHub patterns. A change to that list must change the script
# and this test with it.
expected="      - '**'
      - '!**/*.org'
      - '!**/*.md'
      - '!spikes/*/out/**'
      - '.plans/characterization/*-state-model.org'
      - '.plans/decisions/0007-*.org'
      - '.plans/decisions/0018-*.org'
      - '.plans/state-machine-verification.org'
      - '.plans/verification/**'
      - 'README.org'
      - 'apps/**/*.org'
      - 'apps/**/*.md'
      - 'libraries/**/*.org'
      - 'libraries/**/*.md'
      - 'scripts/**/*.org'
      - 'scripts/**/*.md'
      - 'services/**/*.org'
      - 'services/**/*.md'"
listed=$(awk '/^  push:/ {p=1; next} p && /^    paths:/ {q=1; next} q && /^      - / {print; next} q {exit}' \
  "$root/.github/workflows/ci.yml")
if [ "$listed" = "$expected" ]; then
  pass=$((pass + 1)); printf 'ok   the push filter of the workflow is the rule of the script\n'
else
  fail=$((fail + 1)); printf 'FAIL the push filter of the workflow changed: change scripts/ci-paths.sh and this test with it\n' >&2
fi
if grep -q '^  pull_request:$' "$root/.github/workflows/ci.yml" &&
   ! awk '/^  pull_request:/ {p=1; next} p && /^[a-z]/ {exit} p' "$root/.github/workflows/ci.yml" | grep -q 'paths'; then
  pass=$((pass + 1)); printf 'ok   a pull request always starts the workflow, so the gate always reports\n'
else
  fail=$((fail + 1)); printf 'FAIL a pull request must start the workflow whatever it changes\n' >&2
fi

printf '%d passed, %d failed\n' "$pass" "$fail"
[ "$fail" -eq 0 ]
