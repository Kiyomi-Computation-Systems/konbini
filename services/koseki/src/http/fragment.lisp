(in-package #:konbini.service.koseki.http)

(defun koseki-fragment ()
  "The OpenAPI fragment of the capability accounts (ADR 0008), openapi.yaml of this service's
directory, as JSON octets, the same vector on each call: never modify it. They were compiled in:
nothing is read."
  (konbini.lib.openapi:embedded-document "services/koseki/openapi.yaml"))

(defun koseki-administration-fragment ()
  "The OpenAPI fragment of the group of accounts in the administration capability,
administration.yaml of this service's directory, as KOSEKI-FRAGMENT gives the other. It refers to
components of that one."
  (konbini.lib.openapi:embedded-document "services/koseki/administration.yaml"))
