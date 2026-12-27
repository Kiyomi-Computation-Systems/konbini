;;;; The OpenAPI fragment of the store fixture (ADR 0008), compiled in.

(in-package #:konbini.service.spine-store.http)

(defun spine-store-fragment ()
  "The fragment of spine-store, openapi.yaml of this system's directory, as
JSON octets, the same vector on each call: never modify it. They were
compiled in: nothing is read."
  (konbini.lib.openapi:embedded-document
   "apps/konbini/tests/fixtures/spine-store/openapi.yaml"))
