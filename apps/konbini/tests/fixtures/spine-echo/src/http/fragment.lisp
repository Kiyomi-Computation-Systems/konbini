;;;; The OpenAPI fragment of the echo fixture (ADR 0008), compiled in.

(in-package #:konbini.service.spine-echo.http)

(defun spine-echo-fragment ()
  "The fragment of spine-echo, openapi.yaml of this system's directory, as
JSON octets, the same vector on each call: never modify it. They were
compiled in: nothing is read."
  (konbini.lib.openapi:embedded-document
   "apps/konbini/tests/fixtures/spine-echo/openapi.yaml"))
