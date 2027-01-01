(in-package #:konbini.service.koseki)

;;;; Asking for a deletion and resuming one (KAC-07, KAC-09, KAC-10, KAC-11, DEL-01, DEL-06; ADR 0012,
;;;; "Admission"; ADR 0014). Shell. A store function takes a connection in its caller's write
;;;; transaction: any other is a TYPE-ERROR. It reads no clock and makes no identifier.

(defun admit-deletion! (connection &key account operation trigger participants kind actor event-id
                                     request-id now)
  "The effects that KAC-07, KAC-09 and KAC-11 share, with no guard: the caller has judged. ACCOUNT is the
ACCOUNT, active or disabled, OPERATION a new UUIDv7, TRIGGER a key of +DELETION-TRIGGER-TEXTS+,
PARTICIPANTS the running build's identifiers, KIND the kind of the event.

- The account becomes deletion-pending at its next revision, updated at NOW.
- Its permission rows are deleted (the owner's answer 10A).
- REVOKE-SESSIONS!, REVOKE-API-TOKENS! and REVOKE-SETUP-TOKENS! of the subject.
- One row of deletion_operations: OPERATION, pending, due at NOW, created at NOW, every count 0.
- One row of deletion_participants for each of PARTICIPANTS, unacknowledged, without a failure.
- One event KIND at NOW: the account as subject, OPERATION as resource, ACTOR or NIL, REQUEST-ID or NIL.

The login name and the row of the password stay until the finalization. All or nothing: a DATABASE-ERROR
passes through and the caller's transaction ends without a trace. No value."
  (%require-write-transaction connection)
  (%require-unprinted account 'account)
  ;; no command brings an account back from deletion-pending, and none admits it twice
  (%require-unprinted (account-state account) '(member :active :disabled))
  (%require-unprinted operation '(satisfies uuidv7?))
  (%require-unprinted trigger `(member ,@(mapcar #'car +deletion-trigger-texts+)))
  (%require-unprinted participants '(satisfies %participant-list?))
  (%require-unprinted now '(integer 0))
  (let ((subject (account-subject account)))
    (%write-state! connection subject :deletion-pending now)
    (execute! connection "DELETE FROM account_permissions WHERE subject = ?" subject)
    (revoke-sessions! connection subject now)
    (revoke-api-tokens! connection subject now)
    (revoke-setup-tokens! connection subject now)
    (execute! connection
              "INSERT INTO deletion_operations (id, subject, requested_by, state, attempts, finalization_failures, process_recoveries, next_due_ms, created_at_ms) VALUES (?, ?, ?, 'pending', 0, 0, 0, ?, ?)"
              operation subject (cdr (assoc trigger +deletion-trigger-texts+)) now now)
    (dolist (participant participants)
      (execute! connection
                "INSERT INTO deletion_participants (operation, participant, status, failures) VALUES (?, ?, 'unacknowledged', 0)"
                operation participant))
    (append-audit-event! connection :id event-id :kind kind :subject subject :resource operation
                                    :actor actor :request-id request-id :now now))
  (values))

(defun %last-administrator-now? (connection account)
  "LAST-ADMINISTRATOR? of ACCOUNT as the write transaction of CONNECTION finds the accounts."
  (last-administrator? :counted? (%counted-administrator? connection account)
                       :others (other-counted-administrators connection
                                                             (account-subject account))))

(defun request-deletion! (connection &key subject participants actor operation event-id request-id now)
  "KAC-07 and KAC-10: the administrator ACTOR asks for the deletion of the account SUBJECT. Two values,
the outcome of JUDGE-DELETION-REQUEST on what is read here and an identifier:

- :ACCEPTED and OPERATION, a new UUIDv7 of the caller's: ADMIT-DELETION! with the trigger :ADMINISTRATOR
  and the event :DELETION-REQUESTED;
- :EXISTING-OPERATION and the stored identifier. Nothing is written, no event either;
- :NOT-FOUND or :LAST-ADMIN and NIL. Nothing is written.

The last administrator is judged with %COUNTED-ADMINISTRATOR? and OTHER-COUNTED-ADMINISTRATORS in this
transaction."
  (%require-write-transaction connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  ;; here too: ADMIT-DELETION! sees them only when the request is accepted
  (%require-unprinted participants '(satisfies %participant-list?))
  (%require-unprinted actor '(satisfies uuidv7?))
  (%require-unprinted operation '(satisfies uuidv7?))
  (%require-unprinted event-id '(satisfies uuidv7?))
  (%require-unprinted request-id '(or null (satisfies uuidv7?)))
  (%require-unprinted now '(integer 0))
  (let* ((account (find-account connection subject))
         (existing (find-subject-deletion connection subject))
         (outcome (judge-deletion-request
                   :account account :operation existing
                   :last-administrator? (and account
                                             (%last-administrator-now? connection account)))))
    (ecase outcome
      (:accepted
       (admit-deletion! connection :account account :operation operation :trigger :administrator
                                   :participants participants :kind :deletion-requested
                                   :actor actor :event-id event-id :request-id request-id :now now)
       (values outcome operation))
      (:existing-operation (values outcome (deletion-operation-id existing)))
      ((:not-found :last-admin) (values outcome nil)))))

(defun %own-password? (service candidate current settle)
  "Step 2 of DELETE-OWN-ACCOUNT!, in one hash slot: true when CURRENT is the password of CANDIDATE, else
SETTLE has been called with :FAILED before the slot is given back."
  (with-hash-slot (slot (koseki-password-hasher service))
    ;; the verification first, so that a CURRENT the policy refuses costs one like any other
    (or (and (verify-password slot (candidate-phc candidate) current)
             (null (password-problem current (koseki-blocklist service))))
        (progn (funcall settle :failed)
               nil))))

(defun %store-own-deletion! (service candidate session-id request-id)
  "Step 3 of DELETE-OWN-ACCOUNT!: :ACCEPTED and the new operation's identifier, or :UNAUTHORIZED,
:REJECTED or :LAST-ADMIN and NIL with nothing written."
  (let ((now (service-now service))
        (subject (candidate-subject candidate)))
    (multiple-value-bind (absolute-ms idle-ms) (session-lifetimes service)
      (with-pooled-connection (connection (koseki-pool service))
        (with-write-transaction (connection)
          (let ((account (find-account connection subject)))
            (cond ((not (and (find-live-session connection session-id subject
                                                :now now :absolute-ms absolute-ms :idle-ms idle-ms)
                             account
                             (eq :active (account-state account))))
                   (values :unauthorized nil))
                  ((not (candidate-current? connection candidate)) (values :rejected nil))
                  ((%last-administrator-now? connection account) (values :last-admin nil))
                  (t (let ((operation (service-identifier service now)))
                       (admit-deletion! connection
                                        :account account :operation operation :trigger :owner
                                        :participants (service-deletion-participants service)
                                        :kind :deletion-requested :actor subject
                                        :event-id (service-identifier service now)
                                        :request-id request-id :now now)
                       (values :accepted operation))))))))))

(defun %attempt-own-deletion! (service subject session-id current request-id settle)
  "Steps 1 to 4 of DELETE-OWN-ACCOUNT!, and its two values."
  (let ((candidate (with-pooled-connection (connection (koseki-pool service))
                     (find-password-candidate connection subject))))
    (cond ((not (and candidate (candidate-phc candidate) (eq :active (candidate-state candidate))))
           (funcall settle :failed)
           (values :unauthorized nil))
          ((not (%own-password? service candidate current settle)) (values :rejected nil))
          (t (multiple-value-bind (outcome operation)
                 (%store-own-deletion! service candidate session-id request-id)
               ;; the last administrator guessed nothing (the owner's answer 13A)
               (funcall settle (ecase outcome
                                 ((:accepted :last-admin) :refunded)
                                 ((:unauthorized :rejected) :failed)))
               (values outcome operation))))))

(defun delete-own-account! (service ticket &key subject session-id current request-id)
  "KAC-09: delete the account SUBJECT, as its session SESSION-ID asks with CURRENT, a PASSWORD. TICKET is
the admission's unit of the authentication budget, settled here on every way out. As CHANGE-PASSWORD!,
inside WITH-ATTEMPT:

1. FIND-PASSWORD-CANDIDATE on a pooled connection, given back at once. No account, no password or not
   active: settle :FAILED, :UNAUTHORIZED, and nothing is hashed.
2. In one hash slot one VERIFY-PASSWORD, in no transaction. No match: settle :FAILED, :REJECTED.
3. One write transaction, at one reading of SERVICE-NOW: FIND-LIVE-SESSION and the account active, else
   settle :FAILED, :UNAUTHORIZED; CANDIDATE-CURRENT?, else :FAILED, :REJECTED; the last administrator:
   settle :REFUNDED, :LAST-ADMIN (the owner's answer 13A); else ADMIT-DELETION! with the trigger :OWNER,
   the participants of the running build and the event :DELETION-REQUESTED, whose actor is SUBJECT.
4. After the commit settle :REFUNDED: (values :ACCEPTED OPERATION-ID).

The first value is :ACCEPTED, :UNAUTHORIZED, :REJECTED or :LAST-ADMIN. :UNAUTHORIZED and :REJECTED log
\"deletion_request_failed\" at :WARN with request_id alone. CURRENT is wiped however this ends, also when
an argument is of another type. HASH-CAPACITY-UNAVAILABLE and a DATABASE-ERROR pass through, the ticket
refunded, unless a failed verification has settled it. CURRENT that breaks the password policy is
verified all the same, and is then :REJECTED. No condition holds CURRENT."
  (unwind-protect
       (progn
         (%require-unprinted service 'koseki)
         (with-attempt (settle (koseki-attempt-budget service) ticket)
           (%require-unprinted subject '(satisfies uuidv7?))
           (%require-unprinted session-id '(satisfies uuidv7?))
           (%require-unprinted current 'password)
           (%require-unprinted request-id '(satisfies uuidv7?))
           (multiple-value-bind (outcome operation)
               (%attempt-own-deletion! service subject session-id current request-id #'settle)
             (when (member outcome '(:unauthorized :rejected))
               (log-service-event! service :warn "deletion_request_failed"
                                   "request_id" request-id))
             (values outcome operation))))
    ;; what is no PASSWORD has nothing to wipe, and its own condition is on its way
    (when (typep current 'password) (wipe-password! current))))

(defun resume-deletion! (connection &key operation actor event-id request-id now)
  "DEL-06: ACTOR, an administrator, resumes the deletion operation OPERATION, a UUIDv7. Two values:

- :NOT-FOUND and NIL;
- :NOT-BLOCKED and OPERATION: it is in any other state, and nothing is written, no event either;
- :RESUMED and OPERATION: it is pending, due at NOW, without a reason, and the failure count of every
  participant and of the finalization is 0. The attempts, the acknowledgements, every not_in_build and
  the process recoveries stay. One event :DELETION-RESUMED: the account's subject, OPERATION as resource
  and ACTOR (the owner's answer 17A)."
  (%require-write-transaction connection)
  (%require-unprinted operation '(satisfies uuidv7?))
  ;; here too: APPEND-AUDIT-EVENT! sees them only when something changed
  (%require-unprinted actor '(satisfies uuidv7?))
  (%require-unprinted event-id '(satisfies uuidv7?))
  (%require-unprinted request-id '(or null (satisfies uuidv7?)))
  (%require-unprinted now '(integer 0))
  (let ((stored (find-deletion-operation connection operation)))
    (cond ((null stored) (values :not-found nil))
          ((not (eq :blocked (deletion-operation-state stored))) (values :not-blocked operation))
          (t (execute! connection
                       "UPDATE deletion_operations SET state = 'pending', next_due_ms = ?, reason = NULL, finalization_failures = 0 WHERE id = ?"
                       now operation)
             (execute! connection
                       "UPDATE deletion_participants SET failures = 0 WHERE operation = ?" operation)
             (append-audit-event! connection :id event-id :kind :deletion-resumed
                                             :subject (deletion-operation-subject stored)
                                             :resource operation :actor actor
                                             :request-id request-id :now now)
             (values :resumed operation)))))
