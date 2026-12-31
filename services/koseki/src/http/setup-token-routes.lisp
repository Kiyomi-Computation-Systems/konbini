(in-package #:konbini.service.koseki.http)

;;;; Issuing a setup token, for an administrator, and redeeming it, for whoever holds it (ADR 0014,
;;;; "Password setup tokens", "Public API" and "Administration API"; PST-01 to PST-03, PST-06).
;;;; Handler factories, as in session-routes.lisp.

(defun setup-token-metadata (token)
  "The JSON object of TOKEN, a SETUP-TOKEN, in this order, and no other member:

  id              its UUIDv7
  created_at      its issue time, RFC 3339 in UTC with milliseconds (FORMAT-WIRE-TIMESTAMP)
  expires_at      likewise
  key_generation  the label of its verifier key

It is the \"safe metadata\" of ADR 0014 that a retry is given: no secret, no verifier, no subject
and no state, which would be old by then. A TOKEN that is none is a TYPE-ERROR that does not hold
it."
  (%require-unprinted token 'setup-token)
  (json-object-from-alist
   (list (cons "id" (setup-token-id token))
         (cons "created_at" (format-wire-timestamp (setup-token-issued-at token)))
         (cons "expires_at" (format-wire-timestamp (setup-token-expires-at token)))
         (cons "key_generation" (setup-token-generation token)))))

(defun issued-setup-token-body (token text)
  "The body of the one 201 that shows a setup token: SETUP-TOKEN-METADATA of TOKEN with the member
token, TEXT, right after id. It is stored nowhere (FL-KOS-SECRET-01)."
  (%require-unprinted text 'string)
  (destructuring-bind (id &rest others) (json-object-members (setup-token-metadata token))
    (json-object-from-alist (list* id (cons "token" text) others))))

(defun %issue-password-setup! (service context request subject keyed)
  "The answer of the handler of CREATE-PASSWORD-SETUP-STAGES for the account SUBJECT. KEYED is what
the gate passed, or NIL for a request with no key."
  (let* ((now (service-now service))
         (credential (new-credential service :setup-token now)))
    (unwind-protect
         (multiple-value-bind (answer stored)
             (call-with-keyed-transaction
              service keyed now
              (lambda (connection)
                (let ((issued (issue-setup-token! connection credential
                                                  :keys (koseki-verifier-keys service)
                                                  :subject subject
                                                  :actor (context-subject-id context)
                                                  :event-id (service-identifier service now)
                                                  :request-id (getf request :request-id)
                                                  :now now
                                                  :ttl-ms (setup-token-lifetime service))))
                  ;; the metadata alone: the body of the 201 is made after the commit
                  (values issued
                          (and (typep issued 'setup-token)
                               (not-replayable-response (setup-token-metadata issued)))))))
           (or (record-answer answer stored)
               (etypecase answer
                 (setup-token
                  (list 201 '() (issued-setup-token-body answer (credential-text credential))))
                 ((eql :not-found) (make-refusal "not_found"))
                 ((eql :state-conflict) (make-refusal "conflict")))))
      (wipe-credential! credential))))

(defun create-password-setup-stages (service context)
  "POST /subjects/{subject_id}/password-setups of the administration, for a session, with no body
and with an Idempotency-Key. :VALIDATE refuses a PATH-IDENTIFIER-ISSUE of \"subject_id\" with
validation_error. The gate is KOSEKI-GATE of \"accounts.createPasswordSetup\".

The handler makes the credential with NEW-CREDENTIAL of :SETUP-TOKEN at one reading of SERVICE-NOW
and calls ISSUE-SETUP-TOKEN! with it, SETUP-TOKEN-LIFETIME and the administrator as actor, inside
CALL-WITH-KEYED-TRANSACTION at the same time:

- a SETUP-TOKEN: 201 with ISSUED-SETUP-TOKEN-BODY of the credential's text and no Location, since
  the token cannot be read again. What is stored for the key is NOT-REPLAYABLE-RESPONSE of
  SETUP-TOKEN-METADATA, about no other account (the path names it; it is not in the response);
- :NOT-FOUND: not_found;
- :STATE-CONFLICT: conflict;
- what the second look found: RECORD-ANSWER.

A retry is 409 credential_secret_not_replayable and makes no token. The credential is wiped however
this ends. No session is looked for again."
  (declare (ignore context))
  (make-operation-stages
   :validate (lambda (context request body)
               (declare (ignore context body))
               (let ((issue (path-identifier-issue request "subject_id")))
                 (if issue
                     (values :refuse (make-refusal "validation_error" :issues (list issue)))
                     (values :pass (cdr (assoc "subject_id" (getf request :path-parameters)
                                               :test #'string=))))))
   :idempotency-gate (koseki-gate service "accounts.createPasswordSetup")
   :handler (lambda (context request subject keyed)
              (%issue-password-setup! service context request subject keyed))))

(defun admit-redemption! (service body client-address)
  "The budget admission of a redemption, right after the parse: (values :PASS TICKET) with a ticket
of RESERVE-ATTEMPT! for CLIENT-ADDRESS alone, no login name: no pair is counted (ADR 0014 AC 28). Or
(values :REFUSE REFUSAL): malformed_request when BODY is no JSON object, or has no member token or
one that is no string, with nothing reserved; rate_limited with its seconds as RETRY-AFTER when the
client is at its limit. A token text that is none passes: it is a token failure and is counted."
  (if (and (json-object? body) (stringp (values (json-object-get body "token"))))
      (multiple-value-bind (ticket seconds)
          (reserve-attempt! (koseki-attempt-budget service) client-address)
        (if ticket
            (values :pass ticket)
            (values :refuse (make-refusal "rate_limited" :retry-after seconds))))
      (values :refuse (make-refusal "malformed_request"))))

(defun redemption-validator (service)
  "The :VALIDATE of REDEEM-PASSWORD-SETUP-STAGES, after the budget: a function of the context, the
request and the parsed body, made with MAKE-BODY-VALIDATOR of token and new_password. :PASS has the
list (TOKEN NEW) of the two members as strings, not as a PASSWORD, which nothing would wipe when an
unknown member overrides the :PASS.

Else validation_error, as PASSWORD-CHANGE-VALIDATOR does for its new_password: a missing member, one
that is no string, and what PASSWORD-PROBLEM has against it with the KOSEKI-BLOCKLIST, with no value
in an issue. The token is not looked at: its member is a string by then (ADMIT-REDEMPTION!). The
unit is given back by :BUDGET-RELEASE, and the token stays good (PST-03)."
  (make-body-validator
   '("token" "new_password")
   (lambda (context request body)
     (declare (ignore context request))
     (multiple-value-bind (token token-issue)
         (%sign-in-member body "token" (constantly nil))
       (multiple-value-bind (new new-issue)
           (%sign-in-member body "new_password"
                            (lambda (text) (%new-password-refusal service text)))
         (if (or token-issue new-issue)
             (values :refuse (make-refusal "validation_error"
                                           :issues (remove nil (list token-issue new-issue))))
             (values :pass (list token new))))))))

(defun redeem-password-setup-stages (service context)
  "The operation stages of POST /password-setups/redemption, without authentication and with the
budget right after the parse: ADMIT-REDEMPTION!, :BUDGET-RELEASE that settles the ticket :REFUNDED,
and REDEMPTION-VALIDATOR. The handler makes the PASSWORD and calls REDEEM-SETUP-TOKEN!, which wipes
it:

- true: NO-CONTENT-RESPONSE with Cache-Control \"no-store\", which the application adds to
  authenticated operations only, and no Set-Cookie: nobody is signed in;
- NIL: unauthorized, one answer for every token failure;
- HASH-CAPACITY-UNAVAILABLE: service_unavailable with RETRY-AFTER 1. Every other condition passes.

A Cookie, an Authorization and an Idempotency-Key that are sent change nothing, and no digest of the
request is stored (ADR 0014 AC 48)."
  (declare (ignore context))
  (make-operation-stages
   :budget-admission (lambda (context request body client-address)
                       (declare (ignore context request))
                       (admit-redemption! service body client-address))
   :budget-release (lambda (ticket)
                     (settle-attempt! (koseki-attempt-budget service) ticket :refunded))
   :validate (redemption-validator service)
   :handler (lambda (context request input ticket)
              (declare (ignore context))
              (destructuring-bind (token new) input
                (handler-case (redeem-setup-token! service ticket token (make-password new)
                                                   (getf request :request-id))
                  (hash-capacity-unavailable ()
                    (make-refusal "service_unavailable" :retry-after 1))
                  (:no-error (redeemed?)
                    (if redeemed?
                        (no-content-response :headers (list :cache-control "no-store"))
                        (make-refusal "unauthorized"))))))))
