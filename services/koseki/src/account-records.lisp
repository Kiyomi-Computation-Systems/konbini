(in-package #:konbini.service.koseki)

;;;; Reading and replacing accounts (KAC-02, KAC-03, KAC-04). Shell; as accounts.lisp, every
;;;; function takes a connection its caller opened, reads no clock and makes no identifier. An
;;;; argument that a client could have given is checked with %REQUIRE-UNPRINTED: no condition holds
;;;; a login name.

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
TYPE-ERROR that does not hold it, and is never dropped. (WP36 adds the reading of a tombstone.)"
  (%require-unprinted connection 'connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (let ((rows (query-rows connection
                          "SELECT a.subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms, permission FROM accounts a LEFT JOIN account_permissions p ON p.subject = a.subject WHERE a.subject = ?"
                          subject)))
    (and rows (%account-of-rows rows))))

(defun %list-statement (conditions)
  "The statement of LIST-ACCOUNTS whose accounts meet CONDITIONS, texts of this file. The limit is
inside, so that it counts accounts and not their permissions."
  (format nil "SELECT a.subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms, permission FROM (SELECT * FROM accounts~@[ WHERE ~{~A~^ AND ~}~] ORDER BY subject DESC LIMIT ?) a LEFT JOIN account_permissions p ON p.subject = a.subject ORDER BY a.subject DESC"
          conditions))

(defun list-accounts (connection &key after state login-name
                                   (limit (alexandria:required-argument :limit)))
  "The accounts as a list of ACCOUNT, newest first: by subject, descending (the owner's answer 1A).

- AFTER: a subject, or NIL; only accounts whose subject is below it.
- STATE: a value of +ACCOUNT-STATE-TEXTS+, or NIL for every state.
- LOGIN-NAME: a normalized name that is compared whole, or NIL.
- LIMIT: the most accounts to answer, a positive integer. The caller asks for one more than its
  page shows, to know whether there is another.

The permissions of the accounts come by one join or one second statement, never one statement for
each account. A stored text outside the vocabulary is an error as in FIND-ACCOUNT. Outside a
transaction the two statements would see two states, so with a second one it opens a read
transaction."
  (%require-unprinted connection 'connection)
  (%require-unprinted after '(or null (satisfies uuidv7?)))
  (%require-unprinted state `(member nil ,@(mapcar #'cdr +account-state-texts+)))
  (%require-unprinted login-name '(or null string))
  (%require-unprinted limit '(integer 1))
  ;; only the conditions that were asked for: one that may be NULL would keep SQLite from the index
  (let ((filters (append (and after (list (cons "subject < ?" after)))
                         (and state
                              (list (cons "state = ?" (car (rassoc state +account-state-texts+)))))
                         (and login-name (list (cons "login_name = ?" login-name))))))
    (let ((rows (apply #'query-rows connection (%list-statement (mapcar #'car filters))
                       (append (mapcar #'cdr filters) (list limit)))))
      ;; RUNS makes one empty run of no rows
      (and rows (mapcar #'%account-of-rows (serapeum:runs rows :key #'first :test #'equal))))))

(defun other-counted-administrators (connection subject)
  "How many accounts other than SUBJECT's are active, hold admin and have a password: the OTHERS of
LAST-ADMINISTRATOR?. An administrator without a password cannot sign in and is not counted. A
CONNECTION in no write transaction is a TYPE-ERROR: the guard is true there only, since two
administrators may demote each other at once. WP30 and WP34 use it too."
  (%require-write-transaction connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (values (query-value connection
                       "SELECT count(*) FROM accounts JOIN account_permissions USING (subject) JOIN password_credentials USING (subject) WHERE state = 'active' AND permission = 'admin' AND subject <> ?"
                       subject)))

(defun %counted-administrator? (connection account)
  "True when ACCOUNT is one that OTHER-COUNTED-ADMINISTRATORS would count for another."
  (and (eq :active (account-state account))
       (member :admin (account-permissions account))
       (nth-value 1 (query-value connection "SELECT 1 FROM password_credentials WHERE subject = ?"
                                 (account-subject account)))))

(defun %name-held-by-another? (connection login-name subject)
  "True when an account in any state other than SUBJECT's holds LOGIN-NAME."
  (nth-value 1 (query-value connection
                            "SELECT 1 FROM accounts WHERE login_name = ? AND subject <> ?"
                            login-name subject)))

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
                                    (%name-held-by-another? connection login-name subject))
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
