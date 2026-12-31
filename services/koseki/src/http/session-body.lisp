(in-package #:konbini.service.koseki.http)

;;;; The representation Session of the wire (ADR 0014, "Public API"). Pure.

(defun session-body (session &key csrf-token)
  "The JSON object of SESSION, in this order, and no other member (decided by
the owner on 2026-12-31):

  id              its UUIDv7
  created_at      its issue time, RFC 3339 in UTC with milliseconds (FORMAT-WIRE-TIMESTAMP)
  last_used_at    likewise
  key_generation  the label of its verifier key (ADR 0012: metadata includes it)
  csrf_token      CSRF-TOKEN, and only when it is given: at sign-in, rotation and
                  GET /sessions/current, never in the list

It holds no subject, no verifier and no expiry."
  ;; not CHECK-TYPE, and not left to JSON-OBJECT-FROM-ALIST: its report prints a value it refuses
  (%require-unprinted session 'konbini.service.koseki:session)
  (%require-unprinted csrf-token '(or null string))
  (unless (or (null csrf-token) (konbini.lib.json:json-value? csrf-token))
    (error 'type-error :datum :redacted :expected-type 'string))
  (json-object-from-alist
   (list* (cons "id" (session-id session))
          (cons "created_at" (format-wire-timestamp (session-issued-at session)))
          (cons "last_used_at" (format-wire-timestamp (session-last-used-at session)))
          (cons "key_generation" (session-generation session))
          (and csrf-token (list (cons "csrf_token" csrf-token))))))
