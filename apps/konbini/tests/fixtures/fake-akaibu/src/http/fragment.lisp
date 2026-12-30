;;;; The OpenAPI fragment of the fake provider of archives (ADR 0008),
;;;; compiled in.

(in-package #:konbini.service.fake-akaibu.http)

(defun fake-akaibu-fragment ()
  "The fragment of the capability archives, openapi.yaml of this system's
directory, as JSON octets, the same vector on each call: never modify it. They
were compiled in: nothing is read."
  (konbini.lib.openapi:embedded-document
   "apps/konbini/tests/fixtures/fake-akaibu/openapi.yaml"))

(defun fake-akaibu-administration-fragment ()
  "The fragment of the administration group of archives, administration.yaml, like
the other."
  (konbini.lib.openapi:embedded-document
   "apps/konbini/tests/fixtures/fake-akaibu/administration.yaml"))
