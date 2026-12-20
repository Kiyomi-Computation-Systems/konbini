(defpackage #:konbini.lib.test-support.failing-fixture.tests
  (:documentation "One test that always fails and one that always passes.
Nothing runs this package except the checks that a failing test is reported
as a failure: runner-tests.lisp does not load it, and
scripts/tests/check-test-fails.sh runs it through `make test-system`.")
  (:use #:common-lisp)
  (:import-from #:parachute #:define-test #:true))

(in-package #:konbini.lib.test-support.failing-fixture.tests)

(define-test planted-failure
  (true nil))

(define-test planted-pass
  (true t))
