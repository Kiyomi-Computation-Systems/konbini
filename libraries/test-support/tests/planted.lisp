;;;; Packages for tests/runner-tests.lisp to run: one with a failing test,
;;;; one that passes and one with no tests. Parachute runs a package's own
;;;; tests only, so the product suite never runs the failing one. They are
;;;; not tests/failing-fixture.lisp, which belongs to another system.

(defpackage #:konbini.lib.test-support.planted.tests
  (:documentation "A passing test and a failing test.")
  (:use #:common-lisp)
  (:import-from #:parachute #:define-test #:true))

(defpackage #:konbini.lib.test-support.passing.tests
  (:documentation "One passing test.")
  (:use #:common-lisp)
  (:import-from #:parachute #:define-test #:true))

(defpackage #:konbini.lib.test-support.empty.tests
  (:documentation "No tests at all.")
  (:use #:common-lisp))

(in-package #:konbini.lib.test-support.planted.tests)

(define-test planted-failure
  (true nil))

(define-test planted-pass
  (true t))

(in-package #:konbini.lib.test-support.passing.tests)

(define-test planted-pass
  (true t))
