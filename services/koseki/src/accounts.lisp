(in-package #:konbini.service.koseki)

;;;; The store of accounts and their passwords (ADR 0012, ADR 0014). Shell: every function takes a
;;;; connection its caller opened, reads no clock and makes no identifier. No statement writes a
;;;; value into its text: all are bound.

(alexandria:define-constant +stored-permissions+ '((:admin . "admin"))
  :test #'equal
  :documentation "Each permission of KONBINI.LIB.IDENTITY:+PERMISSIONS+ and the text stored for
it. This system does not depend on that library, so a test holds the two equal.")

(alexandria:define-constant +account-state-texts+
    '(("active" . :active) ("disabled" . :disabled) ("deletion-pending" . :deletion-pending))
  :test #'equal
  :documentation "Each text of ACCOUNTS.STATE and the state it stands for.")

(defun %permissions? (value)
  "True when VALUE is a proper list of permissions that have a stored text."
  (and (alexandria:proper-list-p value)
       (every (lambda (permission) (assoc permission +stored-permissions+)) value)))

(defun %current-phc? (value)
  "True when VALUE is a PHC string of the current profile: the one form of a password that is
written."
  (and (stringp value) (eq :current (phc-standing value))))

(defun %login-name-held? (connection login-name &optional except)
  "True when an account in any state holds LOGIN-NAME; with EXCEPT, a subject, one other than that."
  (nth-value 1 (if except
                   (query-value connection
                                "SELECT 1 FROM accounts WHERE login_name = ? AND subject <> ?"
                                login-name except)
                   (query-value connection "SELECT 1 FROM accounts WHERE login_name = ?"
                                login-name))))

(alexandria:define-constant +counted-administrators+
    "FROM accounts JOIN account_permissions USING (subject) JOIN password_credentials USING (subject) WHERE state = 'active' AND permission = 'admin'"
  :test #'string=
  :documentation "The rows of the administrators that count: those that are active, hold admin and
have a password, so can sign in. The one place of this rule.")

(defun provision-account! (connection &key subject login-name display-name permissions phc
                                        event-id actor request-id now)
  "KAC-01, with PWD-01 when PHC is given, and its audit event, in one write transaction (a
savepoint inside the caller's). :CREATED, or :LOGIN-NAME-CONFLICT with nothing written when an
account in any state holds LOGIN-NAME.

- SUBJECT and EVENT-ID are new UUIDv7s, NOW Unix milliseconds.
- LOGIN-NAME and DISPLAY-NAME are normalized already. PERMISSIONS is a list of keywords of
  KONBINI.LIB.IDENTITY:+PERMISSIONS+, stored as lowercase texts, duplicates once.
- PHC is a string whose PHC-STANDING is :CURRENT, hashed before the transaction, or NIL.
- The account is active at revision 1, created and updated at NOW; the password's version is 1.
- One event, :ACCOUNT-PROVISIONED, for account and password together, with ACTOR and
  REQUEST-ID as APPEND-AUDIT-EVENT! takes them.

The claim is looked for inside the transaction, before the first insert: the answer never rests on
the text of a constraint's condition. A DATABASE-ERROR passes through with nothing written."
  (%require-unprinted connection 'connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-unprinted login-name 'string)
  (%require-unprinted display-name 'string)
  (%require-unprinted permissions '(satisfies %permissions?))
  (%require-unprinted phc '(or null (satisfies %current-phc?)))
  (%require-unprinted now '(integer 0))
  (with-write-transaction (connection)
    (cond ((%login-name-held? connection login-name) :login-name-conflict)
          (t
           (execute! connection
                     "INSERT INTO accounts (subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms) VALUES (?, ?, ?, 'active', 1, ?, ?)"
                     subject login-name display-name now now)
           (dolist (permission (remove-duplicates permissions))
             (execute! connection
                       "INSERT INTO account_permissions (subject, permission) VALUES (?, ?)"
                       subject (cdr (assoc permission +stored-permissions+))))
           (when phc
             (execute! connection
                       "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
                       subject phc))
           ;; the account and its password are one event
           (append-audit-event! connection :id event-id :kind :account-provisioned
                                           :subject subject :actor actor :request-id request-id
                                           :now now)
           :created))))

(defun active-administrator-check (connection)
  "What a start says of the administrators (ADR 0014, \"First administrator\"): :NO-ACCOUNTS when
the database holds no account in any state and no tombstone, :PRESENT when one account at least is
active, holds admin and has a password, else :NO-ACTIVE-ADMIN. One read transaction."
  (%require-unprinted connection 'connection)
  (flet ((some-row? (sql) (nth-value 1 (query-value connection sql))))
    (with-read-transaction (connection)
      (cond ((not (some-row? "SELECT 1 FROM accounts UNION ALL SELECT 1 FROM tombstones LIMIT 1"))
             :no-accounts)
            ((some-row? (concatenate 'string "SELECT 1 " +counted-administrators+ " LIMIT 1"))
             :present)
            (t :no-active-admin)))))

(defstruct (sign-in-candidate (:conc-name candidate-) (:copier nil)
                              (:constructor %make-sign-in-candidate (subject state phc version)))
  "What a sign-in read of an account before it verified: SUBJECT, STATE (:ACTIVE, :DISABLED or
:DELETION-PENDING), and PHC and VERSION, both NIL for an account without a password. It prints its
type only."
  (subject "" :type string :read-only t)
  (state :active :type keyword :read-only t)
  (phc nil :type (or null string) :read-only t)
  (version nil :type (or null (integer 1)) :read-only t))

(defmethod print-object ((candidate sign-in-candidate) stream)
  (print-unreadable-object (candidate stream) (write-string "SIGN-IN-CANDIDATE" stream)))

(defmethod describe-object ((candidate sign-in-candidate) stream)
  "As PRINT-OBJECT: the default description would show the hash."
  (format stream "~&~S~%" candidate))

(defun make-sign-in-candidate (&key (subject "") (state :active) phc version)
  "A SIGN-IN-CANDIDATE. A TYPE-ERROR for PHC, the stored hash, does not hold it, as the slot's
own check would."
  (%require-unprinted phc '(or null string))
  (%make-sign-in-candidate subject state phc version))

(defun %candidate-of-row (row)
  "The SIGN-IN-CANDIDATE of ROW, its subject, state, hash and version, or NIL for NIL."
  (when row
    ;; no DESTRUCTURING-BIND: its condition would hold the hash
    (multiple-value-bind (subject state phc version) (values-list row)
      (make-sign-in-candidate :subject subject
                              :state (cdr (assoc state +account-state-texts+ :test #'string=))
                              :phc phc :version version))))

(defun find-sign-in-candidate (connection login-name)
  "The SIGN-IN-CANDIDATE of the account that holds LOGIN-NAME, a normalized name, or NIL. One
statement, and no lock is kept."
  (%require-unprinted connection 'connection)
  (%require-unprinted login-name 'string)
  (%candidate-of-row
   (first (query-rows connection
                      "SELECT subject, state, phc, version FROM accounts LEFT JOIN password_credentials USING (subject) WHERE login_name = ?"
                      login-name))))

(defun candidate-current? (connection candidate)
  "True when the account of CANDIDATE is active now and its password has the same PHC string and
version (PWD-02's guards 3 and 4). Ask it inside the write transaction that issues the session."
  (%require-unprinted connection 'connection)
  (%require-unprinted candidate 'sign-in-candidate)
  ;; a candidate without a password binds NULL, which equals nothing
  (nth-value 1 (query-value connection
                            "SELECT 1 FROM accounts JOIN password_credentials USING (subject) WHERE subject = ? AND state = 'active' AND phc = ? AND version = ?"
                            (candidate-subject candidate) (candidate-phc candidate)
                            (candidate-version candidate))))

(defun replace-password-hash! (connection candidate phc &key event-id request-id now)
  "PWD-03, inside the caller's write transaction, after CANDIDATE-CURRENT?: store PHC, whose
standing is :CURRENT, in the place of CANDIDATE's, advance the credential's version by one, and
append :PASSWORD-REHASHED with the account as subject and actor. The account's revision and its
updated_at_ms do not move, and no other credential is touched. No value."
  (%require-write-transaction connection)
  (%require-unprinted candidate 'sign-in-candidate)
  (%require-unprinted phc '(satisfies %current-phc?))
  ;; asked again here, so that no hash of an old password takes the place of a newer one
  (unless (candidate-current? connection candidate)
    (error 'type-error :datum :redacted :expected-type '(satisfies candidate-current?)))
  (let ((subject (candidate-subject candidate)))
    (execute! connection
              "UPDATE password_credentials SET phc = ?, version = version + 1 WHERE subject = ?"
              phc subject)
    (append-audit-event! connection :id event-id :kind :password-rehashed :subject subject
                                    :actor subject :request-id request-id :now now))
  (values))
