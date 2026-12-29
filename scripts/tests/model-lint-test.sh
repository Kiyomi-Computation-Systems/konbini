#!/bin/sh
# Process test of the model and traceability lint (verification plan,
# "Layer 0"; phase-01-platform-spine.org, WP2): the lint command exits
# non-zero on a fixture, and names the finding.
#
# It runs scripts/lint.lisp in a fresh sealed SBCL, pointed at a scratch
# tree built from the fixtures in libraries/test-support/tests/fixtures/
# model-lint/: first the passing tree, which must exit 0, so that a crash
# cannot pass for a finding; then the same tree with one empty matrix cell
# in the Tenki model, which must exit 1 and print that finding; then two
# arguments, a usage error, exit 2. Checks name themselves, and the exit
# status is non-zero if any failed.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
fixtures=$root/libraries/test-support/tests/fixtures/model-lint
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM
fail=0

# document SOURCE DEST LETTER: SOURCE as the source document DEST. The
# fixture's IDs, LMP-... and BLB-..., get LETTER in front, so that no two
# documents of the tree define one ID (the lint rejects that); an empty
# LETTER leaves them. The coverage fixture's rows carry the same letters.
document() {
  sed "s/LMP-/${3}LMP-/g; s/BLB-/${3}BLB-/g" "$1" >"$2"
}

# plant TREE: the fixture tree, every source document positive.org.
plant() {
  mkdir -p "$1/.plans/characterization" "$1/.plans/decisions" "$1/.plans/verification"
  document "$fixtures/positive.org" "$1/.plans/characterization/koseki-account-state-model.org" K
  document "$fixtures/positive.org" "$1/.plans/characterization/akaibu-bookmark-state-model.org" ''
  document "$fixtures/positive.org" "$1/.plans/characterization/shimbun-feed-state-model.org" S
  document "$fixtures/positive.org" "$1/.plans/characterization/tenki-weather-state-model.org" T
  document "$fixtures/positive.org" \
     "$1/.plans/decisions/0007-service-lifecycle-worker-supervision-and-health.org" L
  cp "$fixtures/tree-coverage.tsv" "$1/.plans/verification/state-machine-coverage.tsv"
  cp "$fixtures/tree-groups.tsv" "$1/.plans/verification/conformance-groups.tsv"
  printf 'service\tgroup\tadapter\tpackage\n' >"$1/.plans/verification/conformance-pending.tsv"
  cp "$fixtures/plan.org" "$1/.plans/state-machine-verification.org"
}

# lint ARG...: run the lint command; its status is the function's.
lint() {
  "$root/scripts/sbcl-sealed.sh" --non-interactive --load "$root/scripts/lint.lisp" \
    --end-toplevel-options "$@" </dev/null >"$tmp/out" 2>&1
}

check() {
  if [ "$1" -eq "$2" ]; then
    printf 'ok   %s\n' "$3"
  else
    fail=1
    printf 'FAIL %s: exit status %s, expected %s\n' "$3" "$1" "$2" >&2
    grep -av '^;' "$tmp/out" >&2
  fi
}

plant "$tmp/clean"
lint "$tmp/clean"
check $? 0 "the model lint passes the fixture tree"

plant "$tmp/dirty"
document "$fixtures/matrix-empty-cell.org" "$tmp/dirty/.plans/characterization/tenki-weather-state-model.org" T
lint "$tmp/dirty"
check $? 1 "the model lint fails the fixture tree with an empty matrix cell"
if ! grep -q '^\.plans/characterization/tenki-weather-state-model\.org:49: matrix/empty-cell: ' "$tmp/out"; then
  fail=1
  echo "FAIL the model lint did not print the empty cell's finding:" >&2
  grep -av '^;' "$tmp/out" >&2
else
  echo "ok   the model lint prints the finding with its file, line and rule"
fi

lint "$tmp/clean" "$tmp/dirty"
check $? 2 "the lint command refuses two arguments"

# With no argument the lint reads the repository itself, its systems
# included: the tests the coverage manifest names, and names defined twice.
# Only that the systems were read is checked here; `make lint` runs the same
# command next and fails on a finding.
lint
if grep -aq '^model lint: .* and [1-9][0-9]* systems$' "$tmp/out" \
   || grep -aq '^model lint: [1-9][0-9]* finding' "$tmp/out"; then
  echo "ok   the lint of the repository reads its systems"
else
  fail=1
  echo "FAIL the lint of the repository did not say it read the systems:" >&2
  grep -av '^;' "$tmp/out" >&2
fi

# The lint entry point, run as `make lint` runs it, on a repository of its
# own: a copy of scripts/lint.lisp lints the directory above it. The fixture
# tree with one clean source file must exit 0, so that nothing else can pass
# for the finding; with a self-call of an nlet outside tail position it must
# exit 1 and name the file and the line.
lint_tree() {
  mkdir -p "$1/scripts" "$1/libraries/probe/src"
  cp "$root/scripts/lint.lisp" "$1/scripts/lint.lisp"
  "$root/scripts/sbcl-sealed.sh" --non-interactive --load "$1/scripts/lint.lisp" \
    </dev/null >"$tmp/out" 2>&1
}

plant "$tmp/tail"
mkdir -p "$tmp/tail/libraries/probe/src"
echo '(defun f () (serapeum:nlet next () (when (g) (next))))' \
  >"$tmp/tail/libraries/probe/src/probe.lisp"
lint_tree "$tmp/tail"
check $? 0 "the lint passes a repository whose nlet self-calls are in tail position"

plant "$tmp/nontail"
mkdir -p "$tmp/nontail/libraries/probe/src"
printf '(defun f ()\n  (serapeum:nlet next () (1+ (next))))\n' \
  >"$tmp/nontail/libraries/probe/src/probe.lisp"
lint_tree "$tmp/nontail"
check $? 1 "make lint fails an nlet self-call outside tail position"
if grep -aq '^libraries/probe/src/probe\.lisp:2: nlet self-call to NEXT ' "$tmp/out"; then
  echo "ok   the finding is printed with its file and line"
else
  fail=1
  echo "FAIL the lint did not print the nlet finding:" >&2
  grep -av '^;' "$tmp/out" >&2
fi

# A bad form in a test file and one in a system definition are caught too.
plant "$tmp/places"
mkdir -p "$tmp/places/libraries/probe/src" "$tmp/places/libraries/probe/tests"
printf '(defun f ()\n  (serapeum:nlet next () (next)))\n' \
  >"$tmp/places/libraries/probe/src/probe.lisp"
printf '(serapeum:nlet next ()\n  (list (next)))\n' \
  >"$tmp/places/libraries/probe/tests/probe-tests.lisp"
printf '\n(serapeum:nlet next () (~> 1 next))\n' >"$tmp/places/konbini.product.asd"
lint_tree "$tmp/places"
check $? 1 "make lint fails a bad nlet in a test file and in a system definition"
if grep -aq '^libraries/probe/tests/probe-tests\.lisp:2: nlet ' "$tmp/out" \
   && grep -aq '^konbini\.product\.asd:2: ' "$tmp/out"; then
  echo "ok   both findings are printed with their file and line"
else
  fail=1
  echo "FAIL the lint did not print both findings:" >&2
  grep -av '^;' "$tmp/out" >&2
fi

exit $fail
