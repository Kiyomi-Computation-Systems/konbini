(in-package #:konbini.service.koseki)

;;;; Redeeming a setup token (ADR 0014, "Password setup tokens" and "Authentication budget"; PST-02,
;;;; PST-03). Shell. It knows nothing of HTTP.

(defun %presented-candidate (service token-text)
  "Steps 1 and 2 of REDEEM-SETUP-TOKEN!: the REDEMPTION-CANDIDATE of TOKEN-TEXT, or NIL. The
credential that the text spells is wiped."
  (let ((credential (parse-credential :setup-token token-text)))
    (when credential
      (unwind-protect
           (with-pooled-connection (connection (koseki-pool service))
             (find-redemption-candidate connection credential (koseki-verifier-keys service)
                                        (service-now service)))
        (wipe-credential! credential)))))

(defun %store-redemption! (service candidate phc request-id)
  "Step 4 of REDEEM-SETUP-TOKEN!: :REDEEMED, or :STALE with nothing written."
  (let ((now (service-now service)))
    (with-pooled-connection (connection (koseki-pool service))
      (with-write-transaction (connection)
        (redeem! connection candidate phc :event-id (service-identifier service now)
                                          :request-id request-id :now now)))))

(defun %attempt-redemption! (service token-text password request-id settle)
  "Steps 1 to 5 of REDEEM-SETUP-TOKEN!: true when the password is set, NIL for a token failure."
  (let* ((candidate (%presented-candidate service token-text))
         (redeemed? (and candidate
                         (let ((phc (with-hash-slot (slot (koseki-password-hasher service))
                                      (hash-password slot password))))
                           (eq :redeemed (%store-redemption! service candidate phc
                                                             request-id))))))
    (funcall settle (if redeemed? :refunded :failed))
    redeemed?))

(defun redeem-setup-token! (service ticket token-text password request-id)
  "Try to give the account of the setup token that TOKEN-TEXT spells the password PASSWORD, a
PASSWORD that PASSWORD-PROBLEM has nothing against. SERVICE is started and TICKET is of its attempt
budget, of the client's budget alone. True when it is done, or NIL for every token failure, with no
word of why.

In this order, inside WITH-ATTEMPT:

1. PARSE-CREDENTIAL of :SETUP-TOKEN; a text that is none is a token failure. No connection is taken.
2. FIND-REDEMPTION-CANDIDATE on a pooled connection, given back before any wait or hash. NIL: settle
   :FAILED at once, and nothing is hashed.
3. In one hash slot: exactly one HASH-PASSWORD.
4. One write transaction at a new reading of SERVICE-NOW: REDEEM!. :STALE: settle :FAILED.
5. After the commit settle :REFUNDED, not :SIGNED-IN: earlier failures stay counted.

A token failure writes one event to the log, \"password_setup_failed\" at :WARN, with request_id
alone, and no audit row. HASH-CAPACITY-UNAVAILABLE, ARGON2-FAILED and a DATABASE-ERROR pass through;
then the ticket is refunded and the token is as it was. PASSWORD and the credential are wiped
however this ends. An argument of another type is a TYPE-ERROR that does not hold it."
  (unwind-protect
       (progn
         (%require-unprinted service 'koseki)
         (with-attempt (settle (koseki-attempt-budget service) ticket)
           (%require-unprinted token-text 'string)
           (%require-unprinted password 'password)
           (%require-unprinted request-id '(satisfies uuidv7?))
           (or (%attempt-redemption! service token-text password request-id #'settle)
               (progn (log-service-event! service :warn "password_setup_failed"
                                          "request_id" request-id)
                      nil))))
    ;; what is no PASSWORD has nothing to wipe, and its own condition is on its way
    (when (typep password 'password) (wipe-password! password))))
