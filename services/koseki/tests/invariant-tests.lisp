(in-package #:konbini.service.koseki.tests)

;;;; Every check of the invariant verifier reports a database that breaks it.

(defun invariant-phc (parameters)
  "A well-formed hash of no password, under PARAMETERS."
  (format nil "$argon2id$v=19$~A$MDEyMzQ1Njc4OWFiY2RlZg$~A" parameters
          (make-string 43 :initial-element #\A)))

(defun invariant-uuid (number)
  (format nil "0199d0c5-7a10-7c3e-9f10-~12,'0D" number))

(defun invariant-event (number kind &key subject resource actor)
  "The statement that inserts the event NUMBER. SUBJECT, RESOURCE and ACTOR are numbers."
  (flet ((identifier (number)
           (if number (format nil "'~A'" (invariant-uuid number)) "NULL")))
    (format nil "INSERT INTO audit_events VALUES (~A, '~A', 'succeeded', ~A, ~A, ~A, NULL, 1)"
            (identifier number) kind (identifier subject) (identifier resource)
            (identifier actor))))

(defparameter *invariant-sound-rows*
  (list
    "INSERT INTO accounts VALUES ('s-1', 'hana', 'Hana', 'active', 1, 1, 1)"
    "INSERT INTO accounts VALUES ('s-2', 'taro', 'Taro', 'disabled', 4, 1, 9)"
    "INSERT INTO accounts VALUES ('s-3', 'yuki', 'Yuki', 'deletion-pending', 2, 1, 9)"
    "INSERT INTO accounts VALUES ('s-5', 'ume', 'Ume', 'active', 1, 1, 1)"
    "INSERT INTO account_permissions VALUES ('s-1', 'admin')"
    (format nil "INSERT INTO password_credentials VALUES ('s-1', '~A', 1)"
            (invariant-phc "m=65536,t=3,p=4"))
    (format nil "INSERT INTO password_credentials VALUES ('s-2', '~A', 3)"
            (invariant-phc "m=65536,t=2,p=1"))
    (format nil "INSERT INTO password_credentials SELECT column1, '~A', 1 FROM (VALUES ('s-3'), ('s-5'))"
            (invariant-phc "m=65536,t=3,p=4"))
    ;; one active, one revoked of a disabled account and one of an account that is going, whose
    ;; last use is before its issue: a clock set back
    "INSERT INTO sessions VALUES ('e-5', 's-5', zeroblob(32), 's2', 1, 1, NULL)"
    "INSERT INTO sessions VALUES ('e-2', 's-2', zeroblob(32), 's1', 1, 5, 9)"
    "INSERT INTO sessions VALUES ('e-3', 's-3', zeroblob(32), 's2', 7, 5, 9)"
    ;; an event outlives its account, so these name nobody above
    (invariant-event 1 "account_provisioned" :subject 11)
    (invariant-event 2 "session_issued" :subject 11 :resource 12 :actor 11)
    (invariant-event 3 "password_rehashed" :resource 12)
    ;; the one kind that may be about nobody (the owner, 2026-12-31)
    (invariant-event 4 "verifier_key_changed")
    "INSERT INTO idempotency_records VALUES ('s-1', 'POST', '/subjects', 'o', 'k', zeroblob(32), 1, 201, '[]', NULL, NULL)")
  "Rows that break nothing.")

(defparameter *invariant-owner-rows*
  (flet ((session (number revoked-at)
           (format nil "INSERT INTO sessions VALUES ('~A', '~A', zeroblob(32), 's2', 5, 5, ~A)"
                   (invariant-uuid number) (invariant-uuid 20) revoked-at)))
    (list
     (format nil "INSERT INTO accounts VALUES ('~A', 'sora', 'Sora', 'active', 2, 1, 5)"
             (invariant-uuid 20))
     (format nil "INSERT INTO password_credentials VALUES ('~A', '~A', 2)" (invariant-uuid 20)
             (invariant-phc "m=65536,t=3,p=4"))
     ;; signed in twice in one millisecond, before and after the password was changed in it: the
     ;; first session was rotated and ended with the change, the second was rotated, and one more
     ;; stands since a third sign-in
     (session 31 5) (session 32 5) (session 33 5) (session 34 "NULL") (session 35 "NULL")
     (session 36 9)
     (invariant-event 41 "session_issued" :subject 20 :resource 31 :actor 20)
     (invariant-event 42 "session_rotated" :subject 20 :resource 32 :actor 20)
     (invariant-event 43 "password_changed" :subject 20 :actor 20)
     (invariant-event 44 "session_issued" :subject 20 :resource 33 :actor 20)
     (invariant-event 45 "session_rotated" :subject 20 :resource 34 :actor 20)
     (invariant-event 46 "session_issued" :subject 20 :resource 35 :actor 20)
     (invariant-event 47 "account_changed" :subject 20 :actor 11)
     (invariant-event 48 "session_issued" :subject 20 :resource 36 :actor 20)
     (invariant-event 49 "session_revoked" :subject 20 :resource 36 :actor 11)
     "UPDATE audit_events SET occurred_at_ms = 5 WHERE id > '0199d0c5-7a10-7c3e-9f10-000000000040'"))
  "One account with a history of the commands of a signed-in owner, that breaks nothing beside the
rows of *INVARIANT-SOUND-ROWS*.")

(defparameter *invariant-plants*
  '(("login-name-unique" ("s-1" "s-4")
     "INSERT INTO accounts VALUES ('s-4', 'hana', 'Other', 'active', 1, 1, 1)")
    ("one-account-per-subject" ("s-2" "s-2")
     "INSERT INTO accounts VALUES ('s-2', 'other', 'Other', 'active', 1, 1, 1)")
    ("account-state-known" ("s-2") "UPDATE accounts SET state = 'deleted' WHERE subject = 's-2'")
    ("account-state-known" ("s-2") "UPDATE accounts SET state = NULL WHERE subject = 's-2'")
    ("account-revision-positive" ("s-2")
     "UPDATE accounts SET revision = 0 WHERE subject = 's-2'")
    ("account-revision-positive" ("s-2")
     "UPDATE accounts SET revision = NULL WHERE subject = 's-2'")
    ("account-revision-positive" ("s-2")
     "UPDATE accounts SET revision = 'abc' WHERE subject = 's-2'")
    ("account-has-subject" ()
     "INSERT INTO accounts VALUES (NULL, 'other', 'Other', 'active', 1, 1, 1)")
    ("account-has-login-name" ("s-2")
     "UPDATE accounts SET login_name = NULL WHERE subject = 's-2'")
    ("account-has-display-name" ("s-2")
     "UPDATE accounts SET display_name = NULL WHERE subject = 's-2'")
    ("permission-has-account" ("s-9") "INSERT INTO account_permissions VALUES ('s-9', 'admin')")
    ("password-has-account" ("s-9")
     "INSERT INTO password_credentials SELECT 's-9', phc, 1 FROM password_credentials WHERE subject = 's-1'")
    ("one-password-per-account" ("s-2" "s-2")
     "INSERT INTO password_credentials SELECT 's-2', phc, 1 FROM password_credentials WHERE subject = 's-1'")
    ("password-version-positive" ("s-2")
     "UPDATE password_credentials SET version = 0 WHERE subject = 's-2'")
    ("password-version-positive" ("s-2")
     "UPDATE password_credentials SET version = 'abc' WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = 'a password' WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = '$argon2id$two' WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = replace(phc, 'argon2id', 'argon2i') WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = replace(phc, 'm=65536', 'm=65537') WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = NULL WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = zeroblob(8) WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = 7 WHERE subject = 's-2'")
    ("idempotency-record-has-account" ("s-9")
     "UPDATE idempotency_records SET subject = 's-9'")
    ("session-has-id" ("s-2") "UPDATE sessions SET id = NULL WHERE id = 'e-2'")
    ("one-session-per-id" ("s-2" "s-5") "UPDATE sessions SET id = 'e-5' WHERE id = 'e-2'")
    ("session-has-account" ("s-9") "UPDATE sessions SET subject = 's-9' WHERE id = 'e-2'")
    ("session-has-account" ("s-9") "UPDATE sessions SET subject = 's-9' WHERE id = 'e-5'")
    ("session-has-account" () "UPDATE sessions SET subject = NULL WHERE id = 'e-2'")
    ("active-session-has-active-account" ("s-2")
     "UPDATE sessions SET revoked_at_ms = NULL WHERE id = 'e-2'")
    ("active-session-has-active-account" ("s-3")
     "UPDATE sessions SET revoked_at_ms = NULL WHERE id = 'e-3'")
    ("session-account-has-password" ("s-5")
     "DELETE FROM password_credentials WHERE subject = 's-5'")
    ("session-verifier-is-32-octets" ("s-2")
     "UPDATE sessions SET verifier = zeroblob(31) WHERE id = 'e-2'")
    ("session-verifier-is-32-octets" ("s-2")
     "UPDATE sessions SET verifier = zeroblob(33) WHERE id = 'e-2'")
    ("session-verifier-is-32-octets" ("s-2")
     "UPDATE sessions SET verifier = 'abcdefghijklmnopqrstuvwxyz012345' WHERE id = 'e-2'")
    ("session-verifier-is-32-octets" ("s-2")
     "UPDATE sessions SET verifier = NULL WHERE id = 'e-2'")
    ("session-names-its-key-generation" ("s-2")
     "UPDATE sessions SET generation = '' WHERE id = 'e-2'")
    ("session-names-its-key-generation" ("s-2")
     "UPDATE sessions SET generation = NULL WHERE id = 'e-2'")
    ("session-times-are-times" ("s-2")
     "UPDATE sessions SET issued_at_ms = NULL WHERE id = 'e-2'")
    ("session-times-are-times" ("s-2")
     "UPDATE sessions SET last_used_at_ms = 'abc' WHERE id = 'e-2'")
    ("session-times-are-times" ("s-2")
     "UPDATE sessions SET revoked_at_ms = 'abc' WHERE id = 'e-2'")
    ("event-has-id" () "UPDATE audit_events SET id = NULL WHERE kind = 'session_issued'")
    ("one-event-per-id"
     ("0199d0c5-7a10-7c3e-9f10-000000000001" "0199d0c5-7a10-7c3e-9f10-000000000001")
     "UPDATE audit_events SET id = '0199d0c5-7a10-7c3e-9f10-000000000001' WHERE kind = 'session_issued'")
    ("event-is-about-something" ("0199d0c5-7a10-7c3e-9f10-000000000001")
     "UPDATE audit_events SET subject = NULL WHERE kind = 'account_provisioned'")
    ("event-is-about-something" ("0199d0c5-7a10-7c3e-9f10-000000000003")
     "UPDATE audit_events SET resource = NULL WHERE kind = 'password_rehashed'")
    ("event-is-about-something" ("0199d0c5-7a10-7c3e-9f10-000000000004")
     "UPDATE audit_events SET kind = 'account_disabled' WHERE kind = 'verifier_key_changed'")
    ("event-kind-known" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET kind = 'session-issued' WHERE kind = 'session_issued'")
    ("event-kind-known" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET kind = NULL WHERE kind = 'session_issued'")
    ("event-outcome-known" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET outcome = 'failed' WHERE kind = 'session_issued'")
    ("event-outcome-known" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET outcome = NULL WHERE kind = 'session_issued'")
    ("event-has-time" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET occurred_at_ms = NULL WHERE kind = 'session_issued'")
    ("event-has-time" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET occurred_at_ms = 'abc' WHERE kind = 'session_issued'")
    ("event-identifiers-opaque" ()
     "UPDATE audit_events SET id = 'hana' WHERE kind = 'session_issued'")
    ("event-identifiers-opaque" ()
     "UPDATE audit_events SET subject = 'hana' WHERE kind = 'account_provisioned'")
    ("event-identifiers-opaque" ()
     "UPDATE audit_events SET resource = 'hana' WHERE kind = 'session_issued'")
    ("event-identifiers-opaque" ()
     "UPDATE audit_events SET actor = 'hana' WHERE kind = 'account_provisioned'")
    ("event-identifiers-opaque" ()
     "UPDATE audit_events SET request_id = 'hana' WHERE kind = 'session_issued'")
    ("no-active-admin" () "UPDATE accounts SET state = 'disabled' WHERE subject = 's-1'")
    ("no-active-admin" () "DELETE FROM account_permissions")
    ("no-active-admin" () "DELETE FROM password_credentials WHERE subject = 's-1'"))
  "Each a check, the subjects it must name and the statement that breaks it.")

(defparameter *invariant-owner-plants*
  (flet ((uuid (number) (invariant-uuid number)))
    (let ((owner (list (uuid 20))))
      `(("account-login-name-normalized" ,owner
         "UPDATE accounts SET login_name = 'Sora' WHERE login_name = 'sora'")
        ("account-login-name-normalized" ,owner
         "UPDATE accounts SET login_name = 'so ra' WHERE login_name = 'sora'")
        ;; an e and its accent as two code points
        ("account-display-name-normalized" ,owner
         "UPDATE accounts SET display_name = 'Ame' || char(769) || 'lie' WHERE login_name = 'sora'")
        ("account-display-name-normalized" ,owner
         "UPDATE accounts SET display_name = '  ' WHERE login_name = 'sora'")
        ("account-permission-known" ,owner
         ,(format nil "INSERT INTO account_permissions VALUES ('~A', 'reader')" (uuid 20)))
        ("account-permission-known" ,owner
         ,(format nil "INSERT INTO account_permissions VALUES ('~A', NULL)" (uuid 20)))
        ;; a second event, or an advance that was not written
        ("account-revision-covers-its-events" ,owner
         ,(invariant-event 50 "account_changed" :subject 20 :actor 11))
        ("account-revision-covers-its-events" ,owner
         "UPDATE accounts SET revision = 1 WHERE login_name = 'sora'")
        ("password-version-covers-its-events" ,owner
         ,(invariant-event 50 "password_rehashed" :subject 20 :actor 20))
        ("password-version-covers-its-events" ,owner
         ,(format nil "UPDATE password_credentials SET version = 1 WHERE subject = '~A'"
                  (uuid 20)))
        ;; the predecessor of a rotation that stays active
        ("sign-in-has-one-active-session" ,owner
         ,(format nil "UPDATE sessions SET revoked_at_ms = NULL WHERE id = '~A'" (uuid 33))
         ;; as many sign-ins of that millisecond as have an active session: one more would hide it
         ,(format nil "UPDATE audit_events SET occurred_at_ms = 4 WHERE id IN ('~A', '~A')"
                  (uuid 41) (uuid 48)))
        ("no-active-session-from-before-a-password-change" ,owner
         ,(format nil "UPDATE sessions SET revoked_at_ms = NULL WHERE id = '~A'" (uuid 31)))
        ("no-active-session-from-before-a-password-change" ,owner
         ,(format nil "UPDATE sessions SET revoked_at_ms = NULL WHERE id = '~A'" (uuid 32)))
        ("session-with-revocation-event-is-revoked" ,owner
         ,(format nil "UPDATE sessions SET revoked_at_ms = NULL WHERE id = '~A'" (uuid 36)))
        ,@(mapcar (lambda (number kind)
                    `("event-has-its-actor" (,(uuid number))
                      ,(format nil "UPDATE audit_events SET actor = '~A' WHERE id = '~A' AND kind = '~A'"
                               (uuid 11) (uuid number) kind)))
                  '(41 42 43) '("session_issued" "session_rotated" "password_changed"))
        ,@(mapcar (lambda (number)
                    `("event-has-its-actor" (,(uuid number))
                      ,(format nil "UPDATE audit_events SET actor = NULL WHERE id = '~A'"
                               (uuid number))))
                  '(42 43 47 49))
        ("event-has-its-actor" (,(uuid 50))
         ,(invariant-event 50 "password_rehashed" :subject 11 :actor 20))
        ,@(mapcar (lambda (number)
                    `("session-event-names-session-and-account" (,(uuid number))
                      ,(format nil "UPDATE audit_events SET resource = NULL WHERE id = '~A'"
                               (uuid number))))
                  '(41 45 49))
        ("session-event-names-session-and-account" (,(uuid 49))
         ,(format nil "UPDATE audit_events SET subject = NULL WHERE id = '~A'" (uuid 49))))))
  "As *INVARIANT-PLANTS*, over *INVARIANT-OWNER-ROWS* too, and with one statement or more.")

(defun loosen! (connection)
  "Replace every table of the database by one with the same columns and rows and no
constraint, so that a row the schema refuses can be written."
  (dolist (row (query-rows connection "SELECT name FROM sqlite_schema WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name = 'accounts', name"))
    (let ((table (first row)))
      ;; twice copied: the library refuses the renaming of a table
      (execute! connection (format nil "CREATE TABLE loose AS SELECT * FROM ~A" table))
      (execute! connection (format nil "DROP TABLE ~A" table))
      (execute! connection (format nil "CREATE TABLE ~A AS SELECT * FROM loose" table))
      (execute! connection "DROP TABLE loose"))))

(defun invariant-findings-after (&rest statements)
  "What the verifier finds in a loosened database with the sound rows, after STATEMENTS."
  (with-database (path)
    (with-connection (connection path)
      (loosen! connection)
      (dolist (statement (append *invariant-sound-rows* statements))
        (execute! connection statement)))
    (verify-invariants path)))

(define-test a-sound-database-has-no-finding
  (is equal '() (invariant-findings-after))
  ;; an empty database is sound, and has no administrator to miss
  (with-database (path)
    (is equal '() (verify-invariants path))
    (with-connection (connection path)
      ;; the sound rows break no constraint either
      (dolist (statement *invariant-sound-rows*) (execute! connection statement)))
    (is equal '() (verify-invariants path))
    (with-connection (connection path)
      (dolist (statement *invariant-owner-rows*) (execute! connection statement)))
    (is equal '() (verify-invariants path)))
  (is equal '() (apply #'invariant-findings-after *invariant-owner-rows*)))

(defun invariant-plant-is-found (rows plant)
  "Assert that the check of PLANT alone reports the sound rows with ROWS and its statements."
  (destructuring-bind (name subjects &rest statements) plant
    (let ((findings (apply #'invariant-findings-after (append rows statements))))
      (is equal (list name) (mapcar #'finding-name findings) "after ~A" statements)
      (is equal subjects (and findings (finding-subjects (first findings))) "after ~A" statements)
      (is = (max 1 (length subjects)) (if findings (finding-count (first findings)) 0))
      (is eq (if (string= name "no-active-admin") :warning :violation)
          (and findings (finding-severity (first findings)))))))

(define-test each-check-reports-what-breaks-it-and-no-other-does
  (dolist (plant *invariant-plants*) (invariant-plant-is-found '() plant))
  (dolist (plant *invariant-owner-plants*)
    (invariant-plant-is-found *invariant-owner-rows* plant)))

(define-test a-sign-in-whose-event-is-gone-says-nothing-of-its-sessions
  ;; AUD-02 may remove the event before SES-07 removes the row
  (is equal '()
      (mapcar #'finding-name
              (apply #'invariant-findings-after
                     (append *invariant-owner-rows*
                             (list "DELETE FROM audit_events WHERE kind = 'session_issued'"))))))

(define-test every-check-has-a-violation-planted
  ;; WP34 adds its check to the list and its plant here
  (is equal '()
      (set-exclusive-or (mapcar #'invariant-name *koseki-invariants*)
                        (mapcar #'first (append *invariant-plants* *invariant-owner-plants*))
                        :test #'string=))
  (is = (length *koseki-invariants*)
      (length (remove-duplicates *koseki-invariants* :key #'invariant-name :test #'string=))))

(define-test two-faults-are-two-findings
  (is equal '("account-state-known" "permission-has-account")
      (mapcar #'finding-name
              (invariant-findings-after
               "UPDATE accounts SET state = 'x' WHERE subject = 's-2'"
               "INSERT INTO account_permissions VALUES ('s-9', 'admin')")))
  ;; an administrator is one by that permission and no other
  (is equal '("account-permission-known" "no-active-admin")
      (mapcar #'finding-name
              (invariant-findings-after
               "UPDATE account_permissions SET permission = 'reader'")))
  ;; an event without a kind is not the one that may be about nobody
  (is equal '("event-is-about-something" "event-kind-known")
      (mapcar #'finding-name
              (invariant-findings-after
               "UPDATE audit_events SET kind = NULL WHERE kind = 'verifier_key_changed'"))))

(define-test an-account-without-a-subject-hides-no-orphan
  ;; NOT IN answers NULL, not true, once the list holds a NULL
  (dolist (orphan '(("permission-has-account"
                     "INSERT INTO account_permissions VALUES ('s-9', 'admin')")
                    ("password-has-account"
                     "INSERT INTO password_credentials SELECT 's-9', phc, 1 FROM password_credentials WHERE subject = 's-1'")
                    ("idempotency-record-has-account"
                     "UPDATE idempotency_records SET subject = 's-9'")
                    ("session-has-account"
                     "UPDATE sessions SET subject = 's-9' WHERE id = 'e-5'")))
    (is equal (list "account-has-subject" (first orphan))
        (mapcar #'finding-name
                (invariant-findings-after
                 "INSERT INTO accounts VALUES (NULL, 'other', 'Other', 'active', 1, 1, 1)"
                 (second orphan))))))

(define-test the-verifier-names-at-most-five-subjects-and-counts-them-all
  (let ((finding (first (apply #'invariant-findings-after
                               (mapcar (lambda (number)
                                         (format nil "INSERT INTO account_permissions VALUES ('x-~D', 'admin')" number))
                                       '(1 2 3 4 5 6 7))))))
    (is = 7 (finding-count finding))
    (is equal '("x-1" "x-2" "x-3" "x-4" "x-5") (finding-subjects finding))))

(define-test a-check-of-each-row-counts-them-all-and-names-at-most-five
  (let ((findings (invariant-findings-after
                   "INSERT INTO accounts SELECT 'x-' || column1, 'n-' || column1, 'N', 'active', 1, 1, 1 FROM (VALUES (7), (6), (5), (4), (3), (2), (1))"
                   "INSERT INTO password_credentials SELECT subject, 'canary', 1 FROM accounts WHERE subject LIKE 'x-%'")))
    (is equal '("password-phc-acceptable") (mapcar #'finding-name findings))
    (is = 7 (finding-count (first findings)))
    (is equal '("x-1" "x-2" "x-3" "x-4" "x-5") (finding-subjects (first findings)))))

(define-test the-command-shows-no-hash
  (destructuring-bind (status text)
      (invariant-report "UPDATE password_credentials SET phc = 'canary' WHERE subject = 's-2'")
    (is = 1 status)
    (true (search (format nil "violation password-phc-acceptable: 1 (s-2)~%") text))
    (false (search "canary" text))
    (false (search "argon2" text))))

(define-test the-command-shows-nothing-of-an-event-that-holds-a-name
  ;; two checks fail: the one that could name the event does, and by its identifier only
  (destructuring-bind (status text)
      (invariant-report "UPDATE audit_events SET subject = 'canary', kind = 'canary' WHERE kind = 'session_issued'")
    (is = 1 status)
    (true (search (format nil "violation event-identifiers-opaque: 1~%") text))
    (true (search (format nil "violation event-kind-known: 1 (~A)~%" (invariant-uuid 2)) text))
    (false (search "canary" text))))

(define-test the-verifier-knows-every-kind-that-is-written
  ;; the list of the verifier is written out, so a stored text that is renamed is found. Written as
  ;; production writes them, into the table with its own constraints
  (with-database (path)
    (with-connection (connection path)
      (mapc (lambda (kind number)
              (with-write-transaction (connection)
                (append-audit-event! connection :id (invariant-uuid number) :kind (car kind)
                                                :subject (invariant-uuid 11)
                                                :resource (invariant-uuid 12)
                                                :actor (invariant-uuid 11) :now 1)))
            +audit-event-kinds+
            (alexandria:iota (length +audit-event-kinds+) :start 100))
      (is = (length +audit-event-kinds+)
          (query-value connection "SELECT count(*) FROM audit_events")))
    (is equal '() (verify-invariants path))))

(define-test the-verifier-knows-every-word-that-was-decided
  ;; the owner, 2026-12-31: the words of the audit list, those that nothing writes yet included
  (is equal '()
      (apply #'invariant-findings-after
             (mapcar (lambda (kind number)
                       (invariant-event number kind :subject 11 :resource 12 :actor 11))
                     '("session_rotated" "session_revoked" "password_changed" "account_changed"
                       "account_disabled" "account_enabled" "setup_token_issued"
                       "api_token_issued" "api_token_rotated" "api_token_revoked"
                       "verifier_key_changed" "deletion_requested" "deletion_readmitted"
                       "deletion_resumed" "deletion_finalized" "tombstone_recorded")
                     (alexandria:iota 16 :start 100)))))

(define-test the-verifier-changes-nothing
  ;; a process that was killed leaves a log; any other role moves it into the main file and
  ;; removes it when it closes
  (with-logged-copy (copy)
    (let ((before (file-contents copy)))
      ;; the account is in the log only
      (is equal '("no-active-admin") (mapcar #'finding-name (verify-invariants copy)))
      (is equalp before (file-contents copy)))))

(define-test the-verifier-reads-one-snapshot
  ;; another connection commits a violation after the first check's first query
  (with-database (path)
    (with-connection (writer path)
      (loosen! writer)
      (let ((queries 0))
        (sb-int:encapsulate
         'query-value 'invariant-writer
         (lambda (function &rest arguments)
           (multiple-value-prog1 (apply function arguments)
             (when (= 1 (incf queries))
               (execute! writer "INSERT INTO account_permissions VALUES ('s-9', 'admin')")))))
        (unwind-protect (is equal '() (verify-invariants path))
          (sb-int:unencapsulate 'query-value 'invariant-writer))
        (true (> queries 1))))
    (is equal '("permission-has-account") (mapcar #'finding-name (verify-invariants path)))))

(defun invariant-report (&rest statements)
  "The exit status and the text of the command after STATEMENTS."
  (with-database (path)
    (with-connection (connection path)
      (loosen! connection)
      (dolist (statement (append *invariant-sound-rows* statements))
        (execute! connection statement)))
    (let* ((status nil)
           (text (with-output-to-string (stream)
                   (setf status (invariant-command path stream)))))
      (list status text))))

(define-test the-command-answers-an-exit-status-and-names-no-person
  (is equal (list 0 (format nil "~D checks, 0 violations, 0 warnings~%"
                            (length *koseki-invariants*)))
      (invariant-report))
  (destructuring-bind (status text)
      (invariant-report "INSERT INTO accounts VALUES ('s-4', 'hana', 'Other', 'active', 1, 1, 1)")
    (is = 1 status)
    (true (search (format nil "violation login-name-unique: 2 (s-1, s-4)~%") text))
    (true (search "1 violations, 0 warnings" text))
    (false (search "hana" text))
    (false (search "Other" text)))
  ;; a warning is no failure (the verification plan)
  (destructuring-bind (status text) (invariant-report "DELETE FROM account_permissions")
    (is = 0 status)
    (true (search (format nil "warning no-active-admin: 1~%") text))))

(define-test the-command-says-what-it-could-not-verify
  (flet ((answer (path)
           (let ((status nil))
             (list (with-output-to-string (stream)
                     (setf status (invariant-command path stream)))
                   status))))
    (with-path (path)
      (is equal (list (format nil "not verified: absent~%") 2) (answer path))
      (is equal '() (file-names path))
      (alexandria:write-string-into-file (make-string 200 :initial-element #\x) path)
      (is equal (list (format nil "not verified: not-a-database~%") 2) (answer path)))
    (with-database (path)
      (with-connection (connection path)
        (execute! connection "DROP TABLE password_credentials")
        (execute! connection "DROP TABLE account_permissions")
        (execute! connection "DROP TABLE sessions")
        (execute! connection "DROP TABLE audit_events"))
      (is equal (list (format nil "not verified: no table account_permissions, audit_events, password_credentials, sessions~%")
                      2)
          (answer path)))))
