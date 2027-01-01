(in-package #:konbini.service.koseki.http)

;;;; POST /me/deletion (ADR 0014, "Public API"; KAC-09): from a request to DELETE-OWN-ACCOUNT! and
;;;; back.

(defun own-deletion-validator ()
  "The :VALIDATE of DELETE-OWN-ACCOUNT-STAGES: a function of the context, the request and the parsed body,
made with MAKE-BODY-VALIDATOR of current_password, its only member. :PASS has the text as a string and not
as a PASSWORD: the budget may still refuse the request, after which nothing would wipe it.

Else validation_error, before the budget is asked, with an issue at the member's pointer and no value in
it: required when it is missing, not_a_string when it is no string. The password policy is not asked: the
present password is verified and never judged."
  (lambda (context request body)
    (declare (ignore context request body))
    (%not-built 'own-deletion-validator)))

(defun delete-own-account-stages (service context)
  "The operation stages of POST /me/deletion, of SERVICE, for a session, with the budget after the
validation. :VALIDATE is OWN-DELETION-VALIDATOR's; :BUDGET-ADMISSION is ADMIT-PASSWORD-CHANGE! for the
request context's subject, the two keys of a sign-in; :BUDGET-RELEASE settles the ticket :REFUNDED.

The handler makes the PASSWORD and calls DELETE-OWN-ACCOUNT!, which wipes it, with the ticket, the private
value's :SESSION-ID and the request's :REQUEST-ID:

- :ACCEPTED: 202 with DELETION-ACCEPTED-BODY and Set-Cookie CLEARED-SESSION-COOKIE, and no Location, since
  its requester cannot read the operation (ADR 0014, as amended on 2026-12-30);
- :UNAUTHORIZED: unauthorized, without Set-Cookie;
- :REJECTED: forbidden, without Set-Cookie;
- :LAST-ADMIN: last_admin, without Set-Cookie;
- HASH-CAPACITY-UNAVAILABLE: service_unavailable with RETRY-AFTER 1. Every other condition passes.

An Idempotency-Key that is sent changes nothing and leaves no record or digest (ADR 0012 AC 11)."
  (declare (ignore context))
  (make-operation-stages
   :private-value? t
   :validate (own-deletion-validator)
   :budget-admission (lambda (context request body client-address)
                       (declare (ignore request body))
                       (admit-password-change! service (context-subject-id context)
                                               client-address))
   :budget-release (lambda (ticket)
                     (settle-attempt! (koseki-attempt-budget service) ticket :refunded))
   :handler (lambda (context request input ticket private)
              (declare (ignore context request input private))
              (settle-attempt! (koseki-attempt-budget service) ticket :refunded)
              (%not-built 'delete-own-account-stages))))
