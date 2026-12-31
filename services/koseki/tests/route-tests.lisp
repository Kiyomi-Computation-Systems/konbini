(in-package #:konbini.service.koseki.tests)

(define-test the-manifest-is-readable-and-declares-the-sign-in
  (let ((operations (konbini.lib.http:manifest-operations
                     (konbini.lib.http:read-route-manifest (koseki-manifest)))))
    (is equal '("accounts.createSession") (mapcar #'konbini.lib.http:operation-id operations))
    (is eq :none (konbini.lib.http:operation-authentication (first operations)))
    (is eq :after-parse (konbini.lib.http:operation-budget (first operations)))
    ;; ADR 0014: "They take no Idempotency-Key"
    (false (eq :accepted (konbini.lib.http:operation-idempotency-key (first operations))))))
