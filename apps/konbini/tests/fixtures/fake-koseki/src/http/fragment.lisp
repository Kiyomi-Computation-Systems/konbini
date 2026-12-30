;;;; The OpenAPI fragment of the fake provider of accounts (ADR 0008), compiled
;;;; in.

(in-package #:konbini.service.fake-koseki.http)

(defun fake-koseki-fragment ()
  "The fragment of the capability accounts, openapi.yaml of this system's
directory, as JSON octets, the same vector on each call: never modify it. They
were compiled in: nothing is read."
  (konbini.lib.openapi:embedded-document
   "apps/konbini/tests/fixtures/fake-koseki/openapi.yaml"))

(defun fake-koseki-administration-fragment ()
  "The fragment of the administration group of accounts, administration.yaml, like
the other."
  (konbini.lib.openapi:embedded-document
   "apps/konbini/tests/fixtures/fake-koseki/administration.yaml"))
