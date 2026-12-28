;;;; The OpenAPI fragment of the fake provider of weather (ADR 0008), compiled
;;;; in.

(in-package #:konbini.service.fake-tenki.http)

(defun fake-tenki-fragment ()
  "The fragment of the capability weather, openapi.yaml of this system's
directory, as JSON octets, the same vector on each call: never modify it. They
were compiled in: nothing is read."
  (konbini.lib.openapi:embedded-document
   "apps/konbini/tests/fixtures/fake-tenki/openapi.yaml"))
