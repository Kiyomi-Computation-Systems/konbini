(in-package #:konbini.service.koseki)

;;;; The owner's change of a password (PWD-07, PWD-05; ADR 0014, "Public API" and "Authentication
;;;; budget"). Shell. It knows nothing of HTTP.

(defun find-password-candidate (connection subject)
  "The SIGN-IN-CANDIDATE of the account SUBJECT, as FIND-SIGN-IN-CANDIDATE by login name: NIL when
there is no such account, and PHC and VERSION NIL when it has no password. One statement, and no
lock is kept."
  (%require-unprinted connection 'connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%candidate-of-row
   (first (query-rows connection
                      "SELECT subject, state, phc, version FROM accounts LEFT JOIN password_credentials USING (subject) WHERE subject = ?"
                      subject))))

(defun install-password! (connection candidate phc now)
  "Store PHC, a hash of the current profile, as the password of CANDIDATE's account, advance the
credential's version by one, and REVOKE-SESSIONS! of the subject at NOW, all inside the caller's
write transaction, which has found CANDIDATE-CURRENT? (asked again here, as REPLACE-PASSWORD-HASH!
does: a candidate that is not current is a TYPE-ERROR). No value.

Neither the account's revision nor its updated_at_ms moves, and API tokens are not touched. It
appends no event: its two callers, CHANGE-PASSWORD! and the redemption of a setup token (WP28),
append theirs. A PHC of another standing is a TYPE-ERROR that does not hold it."
  (%require-write-transaction connection)
  (%require-unprinted candidate 'sign-in-candidate)
  (%require-unprinted phc '(satisfies %current-phc?))
  (%require-times now)
  (unless (candidate-current? connection candidate)
    (error 'type-error :datum :redacted :expected-type '(satisfies candidate-current?)))
  (let ((subject (candidate-subject candidate)))
    (execute! connection
              "UPDATE password_credentials SET phc = ?, version = version + 1 WHERE subject = ?"
              phc subject)
    (revoke-sessions! connection subject now))
  (values))

(defun %verified-replacement (service candidate current new settle)
  "Step 2 of CHANGE-PASSWORD!, in one hash slot: the PHC string of NEW when CURRENT is the password
of CANDIDATE, else NIL, with SETTLE called with :FAILED before the slot is given back."
  (with-hash-slot (slot (koseki-password-hasher service))
    ;; the verification first, so that a CURRENT the policy refuses costs one like any other
    (cond ((and (verify-password slot (candidate-phc candidate) current)
                (null (password-problem current (koseki-blocklist service))))
           (hash-password slot new))
          (t (funcall settle :failed)
             nil))))

(defun %store-password-change! (service candidate phc session-id request-id)
  "Step 3 of CHANGE-PASSWORD!: :CHANGED, or :UNAUTHORIZED or :REJECTED with nothing written."
  (let ((now (service-now service))
        (subject (candidate-subject candidate)))
    (multiple-value-bind (absolute-ms idle-ms) (session-lifetimes service)
      (with-pooled-connection (connection (koseki-pool service))
        (with-write-transaction (connection)
          (cond ((not (and (find-live-session connection session-id subject
                                              :now now :absolute-ms absolute-ms :idle-ms idle-ms)
                           (%account-active? connection subject)))
                 :unauthorized)
                ((not (candidate-current? connection candidate)) :rejected)
                (t (install-password! connection candidate phc now)
                   (append-audit-event! connection :id (service-identifier service now)
                                                   :kind :password-changed :subject subject
                                                   :actor subject :request-id request-id
                                                   :now now)
                   :changed)))))))

(defun %attempt-password-change! (service subject session-id current new request-id settle)
  "Steps 1 to 4 of CHANGE-PASSWORD!, and its value."
  (let ((candidate (with-pooled-connection (connection (koseki-pool service))
                     (find-password-candidate connection subject))))
    (if (and candidate (candidate-phc candidate) (eq :active (candidate-state candidate)))
        (let* ((phc (%verified-replacement service candidate current new settle))
               (outcome (if phc
                            (%store-password-change! service candidate phc session-id request-id)
                            :rejected)))
          ;; after a verification that failed the ticket is settled, and this changes nothing
          (funcall settle (if (eq :changed outcome) :refunded :failed))
          outcome)
        (progn (funcall settle :failed)
               :unauthorized))))

(defun change-password! (service ticket &key subject session-id current new request-id)
  "PWD-07: replace the password CURRENT of the account SUBJECT by NEW, both of them a PASSWORD, as
the session SESSION-ID asks. NEW has passed PASSWORD-PROBLEM. SERVICE is started and TICKET is of
its attempt budget. :CHANGED, :UNAUTHORIZED or :REJECTED.

In this order, inside WITH-ATTEMPT:

1. FIND-PASSWORD-CANDIDATE on a pooled connection, given back before any wait or hash. No account,
   no password or not active: settle :FAILED, :UNAUTHORIZED, and nothing is hashed.
2. In one hash slot: exactly one VERIFY-PASSWORD of CURRENT. No match: settle :FAILED at once,
   :REJECTED. A match: HASH-PASSWORD of NEW in the same slot.
3. One write transaction, in this order: FIND-LIVE-SESSION of SESSION-ID and SUBJECT and the account
   active, else settle :FAILED, :UNAUTHORIZED; CANDIDATE-CURRENT?, else settle :FAILED, :REJECTED;
   INSTALL-PASSWORD!; one :PASSWORD-CHANGED, with SUBJECT as subject and actor and no resource.
4. After the commit settle :REFUNDED, not :SIGNED-IN: earlier failures stay counted.

Every session of the account has ended then, the asking one too, and none is issued. CURRENT that
breaks the password policy is verified all the same, and is then :REJECTED.

An attempt that is :UNAUTHORIZED or :REJECTED writes one event to the log,
\"password_change_failed\" at :WARN, with request_id alone, and no audit row.
HASH-CAPACITY-UNAVAILABLE, PASSWORD-HASH-UNACCEPTABLE, ARGON2-FAILED and a DATABASE-ERROR pass
through; then the ticket is refunded, unless a failed verification has settled it. Both passwords
are wiped however this ends."
  (unwind-protect
       (progn
         (%require-unprinted service 'koseki)
         (with-attempt (settle (koseki-attempt-budget service) ticket)
           (%require-unprinted subject '(satisfies uuidv7?))
           (%require-unprinted session-id '(satisfies uuidv7?))
           (%require-unprinted current 'password)
           (%require-unprinted new 'password)
           (%require-unprinted request-id '(satisfies uuidv7?))
           (let ((outcome (%attempt-password-change! service subject session-id current new
                                                     request-id #'settle)))
             (unless (eq :changed outcome)
               (log-service-event! service :warn "password_change_failed"
                                   "request_id" request-id))
             outcome)))
    ;; what is no PASSWORD has nothing to wipe, and its own condition is on its way
    (dolist (password (list current new))
      (when (typep password 'password) (wipe-password! password)))))
