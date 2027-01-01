(in-package #:konbini.service.koseki)

;;;; Reading and replacing accounts (KAC-02, KAC-03, KAC-04). Shell; as accounts.lisp, every
;;;; function takes a connection its caller opened, reads no clock and makes no identifier. An
;;;; argument that a client could have given is checked with %REQUIRE-UNPRINTED: no condition holds
;;;; a login name. What is left of a deleted account is a DELETED-ACCOUNT, in the list alone (WP36).

(defun %account-state-text? (value)
  (and (stringp value) (assoc value +account-state-texts+ :test #'string=) t))

(defun %account-of-rows (rows)
  "The ACCOUNT of ROWS, one for each permission it holds, or one whose permission is NIL: (SUBJECT
LOGIN-NAME DISPLAY-NAME STATE REVISION CREATED-AT UPDATED-AT PERMISSION)."
  ;; no DESTRUCTURING-BIND: its condition would hold the names
  (multiple-value-bind (subject login-name display-name state revision created-at updated-at)
      (values-list (first rows))
    (%require-unprinted state '(satisfies %account-state-text?))
    (make-account :subject subject :login-name login-name :display-name display-name
                  :permissions (%permissions (sort (remove nil (mapcar #'eighth rows)) #'string<))
                  :state (cdr (assoc state +account-state-texts+ :test #'string=))
                  :revision revision :created-at created-at :updated-at updated-at)))

(defun find-account (connection subject)
  "The ACCOUNT of SUBJECT, a UUIDv7, in any state, or NIL. One statement, and no lock is kept. A
stored permission or state outside the vocabulary (+STORED-PERMISSIONS+, +ACCOUNT-STATE-TEXTS+) is a
TYPE-ERROR that does not hold it, and is never dropped. A deleted account has no ACCOUNT, so it is NIL
here: FIND-TOMBSTONE reads what is left of it."
  (%require-unprinted connection 'connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (let ((rows (query-rows connection
                          "SELECT a.subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms, permission FROM accounts a LEFT JOIN account_permissions p ON p.subject = a.subject WHERE a.subject = ?"
                          subject)))
    (and rows (%account-of-rows rows))))

(alexandria:define-constant +listed-accounts+
    "SELECT subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms FROM accounts"
  :test #'string=
  :documentation "The accounts as LIST-ACCOUNTS reads them.")

(alexandria:define-constant +listed-tombstones+
    "SELECT subject, NULL AS login_name, NULL AS display_name, 'deleted' AS state, NULL AS revision, deleted_at_ms AS created_at_ms, NULL AS updated_at_ms FROM tombstones"
  :test #'string=
  :documentation "The tombstones in the columns of +LISTED-ACCOUNTS+, which are named, since this may stand
alone. No account has the state deleted: the table's own CHECK refuses it.")

(defun %list-statement (halves)
  "The statement of LIST-ACCOUNTS over HALVES, each (SELECT . CONDITIONS), texts of this file. The limit
is inside, so that it counts accounts and not their permissions, and over both halves, so that the newest
of the two together are taken."
  (format nil "SELECT a.subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms, permission FROM (~{~A~^ UNION ALL ~} ORDER BY subject DESC LIMIT ?) a LEFT JOIN account_permissions p ON p.subject = a.subject ORDER BY a.subject DESC"
          (mapcar (lambda (half) (format nil "~A~@[ WHERE ~{~A~^ AND ~}~]" (car half) (cdr half)))
                  halves)))

(defun %listed-of-rows (rows)
  "The ACCOUNT of ROWS, as %ACCOUNT-OF-ROWS makes it, or the DELETED-ACCOUNT of a tombstone's one row."
  (let ((row (first rows)))
    (if (equal "deleted" (fourth row))
        (make-deleted-account :subject (first row) :deleted-at (sixth row))
        (%account-of-rows rows))))

(defun list-accounts (connection &key after state login-name
                                   (limit (alexandria:required-argument :limit)))
  "The accounts as a list of ACCOUNT, and the deleted ones among them as DELETED-ACCOUNT, newest first: by
subject, descending, in one order (the owner's answer 1A; ADR 0014, \"Accounts in every state\").

- AFTER: a subject, or NIL; only accounts whose subject is below it.
- STATE: a value of +ACCOUNT-STATE-TEXTS+, :DELETED for the deleted alone, or NIL for every state.
- LOGIN-NAME: a normalized name that is compared whole, or NIL. No deleted account has one, so none is
  answered with it.
- LIMIT: the most accounts to answer, deleted ones counted, a positive integer. The caller asks for one
  more than its page shows, to know whether there is another.

One statement, whatever the number of accounts. A stored text outside the vocabulary is an error as in
FIND-ACCOUNT."
  (%require-unprinted connection 'connection)
  (%require-unprinted after '(or null (satisfies uuidv7?)))
  (%require-unprinted state `(member nil :deleted ,@(mapcar #'cdr +account-state-texts+)))
  (%require-unprinted login-name '(or null string))
  (%require-unprinted limit '(integer 1))
  ;; only the conditions that were asked for: one that may be NULL would keep SQLite from the index
  (let* ((position (and after (list (cons "subject < ?" after))))
         (filters (append position
                          (and state
                               (list (cons "state = ?" (car (rassoc state +account-state-texts+)))))
                          (and login-name (list (cons "login_name = ?" login-name)))))
         (halves (append (and (not (eq :deleted state)) (list (cons +listed-accounts+ filters)))
                         (and (member state '(nil :deleted)) (null login-name)
                              (list (cons +listed-tombstones+ position))))))
    ;; the deleted accounts of a login name: nothing to ask for
    (when halves
      (let ((rows (apply #'query-rows connection
                         (%list-statement (mapcar (lambda (half)
                                                    (cons (car half) (mapcar #'car (cdr half))))
                                                  halves))
                         (append (alexandria:mappend (lambda (half) (mapcar #'cdr (cdr half)))
                                                     halves)
                                 (list limit)))))
        ;; RUNS makes one empty run of no rows
        (and rows
             (mapcar #'%listed-of-rows (serapeum:runs rows :key #'first :test #'equal)))))))

(defun other-counted-administrators (connection subject)
  "How many accounts other than SUBJECT's are active, hold admin and have a password: the OTHERS of
LAST-ADMINISTRATOR?. An administrator without a password cannot sign in and is not counted. A
CONNECTION in no write transaction is a TYPE-ERROR: the guard is true there only, since two
administrators may demote each other at once. WP30 and WP34 use it too."
  (%require-write-transaction connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (values (query-value connection
                       (concatenate 'string "SELECT count(*) " +counted-administrators+
                                    " AND subject <> ?")
                       subject)))

(defun %counted-administrator? (connection account)
  "True when ACCOUNT is one that OTHER-COUNTED-ADMINISTRATORS would count for another."
  (nth-value 1 (query-value connection
                            (concatenate 'string "SELECT 1 " +counted-administrators+
                                         " AND subject = ?")
                            (account-subject account))))

(defun %write-replacement! (connection account changes now)
  "Store CHANGES, which JUDGE-REPLACEMENT found to be :UPDATED, over ACCOUNT."
  (let ((subject (account-subject account)))
    (execute! connection
              "UPDATE accounts SET login_name = ?, display_name = ?, revision = revision + 1, updated_at_ms = ? WHERE subject = ?"
              (getf changes :login-name (account-login-name account))
              (getf changes :display-name (account-display-name account))
              now subject)
    (when (%permissions-differ? account changes)
      (execute! connection "DELETE FROM account_permissions WHERE subject = ?" subject)
      (dolist (permission (remove-duplicates (getf changes :permissions)))
        (execute! connection "INSERT INTO account_permissions (subject, permission) VALUES (?, ?)"
                  subject (cdr (assoc permission +stored-permissions+)))))))

(defun replace-account! (connection &key subject changes current? actor event-id request-id now)
  "KAC-03 and KAC-04, inside the caller's write transaction: (values OUTCOME ACCOUNT), the outcome
of JUDGE-REPLACEMENT on what is read here.

- SUBJECT is the account's. CHANGES is as JUDGE-REPLACEMENT takes it: names normalized, permissions
  keywords.
- CURRENT? is a function of the ACCOUNT as it stands in this transaction: whether the client's
  If-Match names it. It is asked once and only for an account that is there.
- ACTOR is the subject of the principal, EVENT-ID a new UUIDv7, REQUEST-ID the request's, NOW Unix
  milliseconds.

:UPDATED writes the changed columns, replaces the permission rows when the sets differ, advances the
revision by one, sets updated_at_ms to NOW, and appends one :ACCOUNT-CHANGED: subject SUBJECT,
resource NIL, actor ACTOR. The event does not say which members changed (AUD-01: identifiers, a kind
and a time). The old login name is free from then on. Sessions, tokens and the password are not
touched.

Every other outcome writes nothing, no event either. ACCOUNT is the account as it stands afterwards,
NIL for :NOT-FOUND. A name that another account holds is looked for before the first write, never
read from a constraint's condition; :LOGIN-NAME-CONFLICT is judged before :LAST-ADMIN.

A CONNECTION in no write transaction, and an argument of another type, are a TYPE-ERROR that does
not hold it. A DATABASE-ERROR passes through and the caller's transaction ends without a trace."
  (%require-write-transaction connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-unprinted changes '(satisfies %changes?))
  (%require-unprinted (getf changes :permissions) '(satisfies %permissions?))
  (%require-unprinted current? 'function)
  ;; here too: APPEND-AUDIT-EVENT! sees them only when something changed
  (%require-unprinted actor '(satisfies uuidv7?))
  (%require-unprinted event-id '(satisfies uuidv7?))
  (%require-unprinted request-id '(or null (satisfies uuidv7?)))
  (%require-unprinted now '(integer 0))
  (let* ((account (find-account connection subject))
         (login-name (getf changes :login-name))
         (outcome (judge-replacement
                   :account account
                   :current? (and account (funcall current? account))
                   :changes changes
                   :name-held? (and login-name
                                    (%login-name-held? connection login-name subject))
                   :last-administrator?
                   (and account
                        (last-administrator?
                         :counted? (%counted-administrator? connection account)
                         :others (other-counted-administrators connection subject))))))
    (cond ((eq :updated outcome)
           (%write-replacement! connection account changes now)
           (append-audit-event! connection :id event-id :kind :account-changed :subject subject
                                           :actor actor :request-id request-id :now now)
           (values outcome (find-account connection subject)))
          (t (values outcome account)))))
