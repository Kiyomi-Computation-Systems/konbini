(in-package #:konbini.app.tests)

;;; The skeleton has no behaviour to test. This holds the one fact it does
;;; have, so that the test operation runs something: the system defines its
;;; public package under its own name (ADR 0002, "Package names").

(define-test the-application-defines-its-public-package
  (true (find-package "KONBINI.APP")))
