#!/bin/sh
# Process test of the wiring of the conformance lint into `make lint`
# (Phase 2 plan, WP10; ADR 0002, "Conformance checks"): scripts/lint.lisp
# exits non-zero when the conformance lint finds something, and prints the
# finding; and exits zero on a conforming tree.
#
# It runs scripts/lint.lisp in a fresh sealed SBCL with --conformance TREE,
# which aims the conformance lint, and only it, at a scratch tree; the other
# lints read the repository. The conforming tree must exit 0, so that a crash
# cannot pass for a finding; the same tree with one assigned run that its
# /tests system does not create must exit 1 and print the finding, and must
# exit 0 once the list of pending runs names that run. The unit
# tests in konbini.lib.test-support cover what each rule judges.
set -u

root=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM
fail=0

# plant TREE: a library with a suite of two groups, and the service akaibu,
# whose /tests system depends on the suite and makes the run of one group.
plant() {
  mkdir -p "$1/libraries/probe-lib/conformance" "$1/services/akaibu/tests" \
           "$1/.plans/verification"
  cat >"$1/libraries/probe-lib/konbini.lib.probe-lib.asd" <<'LISP'
(defsystem "konbini.lib.probe-lib" :components ((:file "lib")))
(defsystem "konbini.lib.probe-lib/conformance"
  :depends-on ("konbini.lib.probe-lib" "konbini.lib.test-support")
  :pathname "conformance/" :components ((:file "suite")))
LISP
  echo '(defpackage #:konbini.lib.probe-lib (:use #:common-lisp))' >"$1/libraries/probe-lib/lib.lisp"
  cat >"$1/libraries/probe-lib/conformance/suite.lisp" <<'LISP'
(defpackage #:konbini.lib.probe-lib.conformance
  (:use #:common-lisp) (:export #:conformance-groups))
(in-package #:konbini.lib.probe-lib.conformance)
(defun conformance-groups ()
  (flet ((holds (adapter) (declare (ignore adapter)) '()))
    (list (konbini.lib.test-support:make-conformance-group
           "request-stage-order" "A group." (list (cons "holds" #'holds)))
          (konbini.lib.test-support:make-conformance-group
           "idempotency-gate" "A group." (list (cons "holds" #'holds))))))
LISP
  cat >"$1/services/akaibu/konbini.service.akaibu.asd" <<'LISP'
(defsystem "konbini.service.akaibu" :depends-on ("konbini.lib.probe-lib")
  :components ((:file "service")))
(defsystem "konbini.service.akaibu/tests"
  :depends-on ("konbini.service.akaibu" "konbini.lib.probe-lib/conformance"
               "konbini.lib.test-support" "parachute")
  :pathname "tests/" :components ((:file "all")))
LISP
  echo '(defpackage #:konbini.service.akaibu (:use #:common-lisp))' >"$1/services/akaibu/service.lisp"
  cat >"$1/services/akaibu/tests/all.lisp" <<'LISP'
(defpackage #:konbini.service.akaibu.tests (:use #:common-lisp))
(in-package #:konbini.service.akaibu.tests)
(konbini.lib.test-support:define-conformance-run
    (find "request-stage-order" (konbini.lib.probe-lib.conformance:conformance-groups)
          :key #'konbini.lib.test-support:conformance-group-name :test #'string=)
  :service "akaibu" :adapter-label "service" :adapter nil)
LISP
  printf 'service\tgroup\tadapter\nakaibu\trequest-stage-order\tservice\n' \
    >"$1/.plans/verification/conformance-groups.tsv"
  printf 'service\tgroup\tadapter\tpackage\n' >"$1/.plans/verification/conformance-pending.tsv"
}

# lint TREE: run the lint command with the conformance lint aimed at TREE.
lint() {
  "$root/scripts/sbcl-sealed.sh" --non-interactive --load "$root/scripts/lint.lisp" \
    --end-toplevel-options --conformance "$1" </dev/null >"$tmp/out" 2>&1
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
check $? 0 "the conformance lint passes the conforming tree"
if grep -aq '^conformance lint: no finding in 1 service$' "$tmp/out"; then
  echo "ok   the conformance lint judged the service"
else
  fail=1
  echo "FAIL the conformance lint did not say it judged the service:" >&2
  grep -av '^;' "$tmp/out" >&2
fi

plant "$tmp/dirty"
printf 'akaibu\tidempotency-gate\tservice\n' >>"$tmp/dirty/.plans/verification/conformance-groups.tsv"
lint "$tmp/dirty"
check $? 1 "make lint fails a service that leaves out an assigned run"
if grep -aq '^services/akaibu: conformance-run/missing: .*idempotency-gate/service' "$tmp/out"; then
  echo "ok   the finding is printed with its service and rule"
else
  fail=1
  echo "FAIL the lint did not print the missing run's finding:" >&2
  grep -av '^;' "$tmp/out" >&2
fi

printf 'akaibu\tidempotency-gate\tsecond\n' >>"$tmp/dirty/.plans/verification/conformance-groups.tsv"
printf 'akaibu\tidempotency-gate\tservice\tWP27\nakaibu\tidempotency-gate\tsecond\tWP27\n' \
  >>"$tmp/dirty/.plans/verification/conformance-pending.tsv"
lint "$tmp/dirty"
check $? 0 "make lint passes the same service once its missing runs are listed pending"
if grep -aq '^conformance lint: no finding in 1 service, 2 runs pending$' "$tmp/out"; then
  echo "ok   the lint says how many runs are pending"
else
  fail=1
  echo "FAIL the lint did not say two runs are pending:" >&2
  grep -av '^;' "$tmp/out" >&2
fi

exit $fail
