(in-package #:konbini.service.spine-echo.tests)

;;; The skeleton has no behaviour to test. This holds the one fact it does
;;; have, so that the test operation runs something: the primary and the
;;; HTTP facet each define a package under the service's name (ADR 0002,
;;; "Package names").

(define-test the-service-defines-its-packages
  (true (find-package "KONBINI.SERVICE.SPINE-ECHO"))
  (true (find-package "KONBINI.SERVICE.SPINE-ECHO.HTTP")))
