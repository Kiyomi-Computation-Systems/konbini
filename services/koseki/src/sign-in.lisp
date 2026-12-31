(in-package #:konbini.service.koseki)

;;;; Signing in (ADR 0014, "Authentication budget"; PWD-02, PWD-03, PWD-05, SES-01). Shell. It
;;;; knows nothing of HTTP.

(defun %verify-candidate (service candidate password settle)
  "Steps 2 and 3 of SIGN-IN!, in one hash slot. Two values: whether CANDIDATE, a SIGN-IN-CANDIDATE
or NIL, may sign in with PASSWORD, and the PHC string to store in the place of an obsolete one, or
NIL. When it may not, SETTLE has been called with :FAILED."
  (let ((phc (and candidate (candidate-phc candidate))))
    (with-hash-slot (slot (koseki-password-hasher service))
      ;; the verification comes first and whatever the account is, so that every failure costs one
      (let ((matched? (verify-password slot (or phc (koseki-dummy-phc service)) password)))
        (cond ((and matched? phc
                    (eq :active (candidate-state candidate))
                    (null (password-problem password (koseki-blocklist service))))
               (values t (and (eq :obsolete (phc-standing phc)) (hash-password slot password))))
              (t (funcall settle :failed)
                 (values nil nil)))))))

(defun %new-session-credential (service now)
  "A new :SESSION credential of SERVICE. The octets of its secret are left in it alone."
  (let ((secret (funcall (%random-octets service) +credential-secret-octets+)))
    (unwind-protect (make-credential :session (service-identifier service now) secret)
      (fill secret 0))))

(defun %store-sign-in! (service candidate replacement credential request-id now)
  "Step 4 of SIGN-IN!: the SESSION of CREDENTIAL, or NIL when CANDIDATE is no longer what was
verified. REPLACEMENT is a PHC string or NIL."
  (with-pooled-connection (connection (koseki-pool service))
    (with-write-transaction (connection)
      (when (candidate-current? connection candidate)
        (when replacement
          (replace-password-hash! connection candidate replacement
                                  :event-id (service-identifier service now)
                                  :request-id request-id :now now))
        (issue-session! connection credential
                        :keys (koseki-verifier-keys service)
                        :subject (candidate-subject candidate)
                        :event-id (service-identifier service now)
                        :request-id request-id :now now)))))

(defun %issue-sign-in! (service candidate replacement request-id settle)
  "Steps 4 and 5 of SIGN-IN!, and its values. The credential is wiped unless it is returned."
  (let* ((now (service-now service))
         (credential (%new-session-credential service now))
         (returned? nil))
    (unwind-protect
         (let ((session (%store-sign-in! service candidate replacement credential request-id now)))
           (funcall settle (if session :signed-in :failed))
           (when session
             (setf returned? t)
             (values session credential)))
      (unless returned? (wipe-credential! credential)))))

(defun sign-in! (service ticket login-name password request-id)
  "Try to sign in as LOGIN-NAME, a normalized name, with PASSWORD, a PASSWORD. SERVICE is started
and TICKET is of its attempt budget. Two values, the new SESSION and its CREDENTIAL, whose text the
caller gives out once and then wipes; or NIL for every failed attempt, with no word of why.

In this order, inside WITH-ATTEMPT:

1. FIND-SIGN-IN-CANDIDATE on a pooled connection, given back before step 2. No connection is held
   while this waits for a hash slot or hashes.
2. In one hash slot: exactly one VERIFY-PASSWORD, against the candidate's PHC, or the dummy when
   there is no account or no password, whatever the account's state. Then, when it matched a real
   PHC, the account was active and PASSWORD-PROBLEM has nothing against it, and PHC-STANDING says
   :OBSOLETE, HASH-PASSWORD of the replacement.
3. Not matched, no account, no password, not active, or against the policy: settle :FAILED.
4. One short write transaction: CANDIDATE-CURRENT?, or settle :FAILED; REPLACE-PASSWORD-HASH! when
   there is a replacement; ISSUE-SESSION! with a new credential.
5. After the commit settle :SIGNED-IN.

A failed attempt writes one event to the log, \"sign_in_failed\" at :WARN, with request_id alone,
and no audit row (decision 22). HASH-CAPACITY-UNAVAILABLE, PASSWORD-HASH-UNACCEPTABLE, ARGON2-FAILED
and a DATABASE-ERROR pass through; then the ticket is refunded, unless a failed verification has
settled it. PASSWORD is wiped however this ends; the credential too, unless it is returned."
  (unwind-protect
       (progn
         (%require-unprinted service 'koseki)
         (with-attempt (settle (koseki-attempt-budget service) ticket)
           (%require-unprinted login-name 'string)
           (%require-unprinted password 'password)
           (%require-unprinted request-id '(satisfies uuidv7?))
           (let ((candidate (with-pooled-connection (connection (koseki-pool service))
                              (find-sign-in-candidate connection login-name))))
             (multiple-value-bind (verified? replacement)
                 (%verify-candidate service candidate password #'settle)
               (multiple-value-bind (session credential)
                   (and verified?
                        (%issue-sign-in! service candidate replacement request-id #'settle))
                 (cond (session (values session credential))
                       (t (log-service-event! service :warn "sign_in_failed"
                                              "request_id" request-id)
                          nil)))))))
    ;; what is no PASSWORD has nothing to wipe, and its own condition is on its way
    (when (typep password 'password) (wipe-password! password))))
