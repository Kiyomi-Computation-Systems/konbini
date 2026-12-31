(in-package #:konbini.service.koseki)

;;;; Disabling and enabling an account (KAC-04, KAC-05, KAC-06; ADR 0012, ADR 0014, "Administration
;;;; API"). Shell, with one pure judge.

(defun judge-state-change (&key (account (alexandria:required-argument :account))
                             (current? (alexandria:required-argument :current?))
                             (target (alexandria:required-argument :target))
                             (last-administrator?
                              (alexandria:required-argument :last-administrator?)))
  "What becomes of a request to put ACCOUNT, an ACCOUNT or NIL, into the state TARGET, :ACTIVE or
:DISABLED, from facts, the first that holds of:

  :NOT-FOUND       ACCOUNT is NIL
  :STALE           not CURRENT?: the client's entity tag is not that of the account now
  :STATE-CONFLICT  the account is deletion-pending
  :UNCHANGED       it has the state TARGET already
  :LAST-ADMIN      TARGET is :DISABLED and LAST-ADMINISTRATOR?
  :DISABLED or :ENABLED

Pure. The other two are generalized booleans. Each argument has no default: one left out is an
error."
  (%require-unprinted account '(or null account))
  (%require-unprinted target '(member :active :disabled))
  (cond ((null account) :not-found)
        ((not current?) :stale)
        ((eq :deletion-pending (account-state account)) :state-conflict)
        ((eq target (account-state account)) :unchanged)
        ((eq :active target) :enabled)
        (last-administrator? :last-admin)
        (t :disabled)))

(defun %write-state! (connection subject target now)
  "Store the state TARGET of the account SUBJECT, with its next revision."
  (execute! connection
            "UPDATE accounts SET state = ?, revision = revision + 1, updated_at_ms = ? WHERE subject = ?"
            (car (rassoc target +account-state-texts+)) now subject))

(defun set-account-state! (connection &key subject target current? actor event-id request-id now)
  "KAC-05, KAC-06 and KAC-04, inside the caller's write transaction: (values OUTCOME ACCOUNT), the
outcome of JUDGE-STATE-CHANGE on what is read here, with LAST-ADMINISTRATOR? asked as
REPLACE-ACCOUNT! asks it, in this transaction.

CURRENT? is a function of the ACCOUNT as it stands here: whether the client's If-Match names it. It
is asked once and only for an account that is there. ACTOR is the subject of the principal.

- :DISABLED: the state, the revision advanced by one and updated_at_ms at NOW; then
  REVOKE-SESSIONS!, REVOKE-API-TOKENS! and REVOKE-SETUP-TOKENS! of the subject at NOW; and one
  :ACCOUNT-DISABLED, subject SUBJECT, resource NIL, actor ACTOR. The password, the login name and
  the permissions stay.
- :ENABLED: the state, the revision, updated_at_ms, one :ACCOUNT-ENABLED, and nothing else: no
  session, API token or setup token becomes good again (FL-KOS-LIFE-01).
- Every other outcome writes nothing, no event either.

ACCOUNT is the account as it stands afterwards, NIL for :NOT-FOUND. A CONNECTION in no write
transaction, and an argument of another type, are a TYPE-ERROR that does not hold it."
  (%require-write-transaction connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-unprinted target '(member :active :disabled))
  (%require-unprinted current? 'function)
  ;; here too, as in REPLACE-ACCOUNT!: APPEND-AUDIT-EVENT! sees them only when something changed
  (%require-unprinted actor '(satisfies uuidv7?))
  (%require-unprinted event-id '(satisfies uuidv7?))
  (%require-unprinted request-id '(or null (satisfies uuidv7?)))
  (%require-unprinted now '(integer 0))
  (let* ((account (find-account connection subject))
         (outcome (judge-state-change
                   :account account
                   :current? (and account (funcall current? account))
                   :target target
                   :last-administrator?
                   (and account
                        (last-administrator?
                         :counted? (%counted-administrator? connection account)
                         :others (other-counted-administrators connection subject))))))
    (flet ((append-event! (kind)
             (append-audit-event! connection :id event-id :kind kind :subject subject
                                             :actor actor :request-id request-id :now now)))
      (ecase outcome
        (:disabled
         (%write-state! connection subject target now)
         (revoke-sessions! connection subject now)
         (revoke-api-tokens! connection subject now)
         (revoke-setup-tokens! connection subject now)
         (append-event! :account-disabled)
         (values outcome (find-account connection subject)))
        (:enabled
         ;; and nothing else: what the disabling revoked stays revoked
         (%write-state! connection subject target now)
         (append-event! :account-enabled)
         (values outcome (find-account connection subject)))
        ((:not-found :stale :state-conflict :unchanged :last-admin)
         (values outcome account))))))
