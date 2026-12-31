(in-package #:konbini.service.koseki.tests)

;;;; Every check of the invariant verifier reports a database that breaks it.

(defun invariant-phc (parameters)
  "A well-formed hash of no password, under PARAMETERS."
  (format nil "$argon2id$v=19$~A$MDEyMzQ1Njc4OWFiY2RlZg$~A" parameters
          (make-string 43 :initial-element #\A)))

(defparameter *invariant-sound-rows*
  (list
    "INSERT INTO accounts VALUES ('s-1', 'hana', 'Hana', 'active', 1, 1, 1)"
    "INSERT INTO accounts VALUES ('s-2', 'taro', 'Taro', 'disabled', 4, 1, 9)"
    "INSERT INTO accounts VALUES ('s-3', 'yuki', 'Yuki', 'deletion-pending', 2, 1, 9)"
    "INSERT INTO account_permissions VALUES ('s-1', 'admin')"
    (format nil "INSERT INTO password_credentials VALUES ('s-1', '~A', 1)"
            (invariant-phc "m=65536,t=3,p=4"))
    (format nil "INSERT INTO password_credentials VALUES ('s-2', '~A', 3)"
            (invariant-phc "m=65536,t=2,p=1"))
    "INSERT INTO idempotency_records VALUES ('s-1', 'POST', '/subjects', 'o', 'k', zeroblob(32), 1, 201, '[]', NULL, NULL)")
  "Rows that break nothing.")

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
    ("no-active-admin" () "UPDATE accounts SET state = 'disabled' WHERE subject = 's-1'")
    ("no-active-admin" () "DELETE FROM account_permissions")
    ("no-active-admin" () "UPDATE account_permissions SET permission = 'reader'")
    ("no-active-admin" () "DELETE FROM password_credentials WHERE subject = 's-1'"))
  "Each a check, the subjects it must name and the statement that breaks it.")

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
    (is equal '() (verify-invariants path))))

(define-test each-check-reports-what-breaks-it-and-no-other-does
  (dolist (plant *invariant-plants*)
    (destructuring-bind (name subjects statement) plant
      (let ((findings (invariant-findings-after statement)))
        (is equal (list name) (mapcar #'finding-name findings) "after ~A" statement)
        (is equal subjects (finding-subjects (first findings)) "after ~A" statement)
        (is = (max 1 (length subjects)) (finding-count (first findings)))
        (is eq (if (string= name "no-active-admin") :warning :violation)
            (finding-severity (first findings)))))))

(define-test every-check-has-a-violation-planted
  ;; WP34 adds its check to the list and its plant here
  (is equal '()
      (set-exclusive-or (mapcar #'invariant-name *koseki-invariants*)
                        (mapcar #'first *invariant-plants*) :test #'string=))
  (is = (length *koseki-invariants*)
      (length (remove-duplicates *koseki-invariants* :key #'invariant-name :test #'string=))))

(define-test two-faults-are-two-findings
  (is equal '("account-state-known" "permission-has-account")
      (mapcar #'finding-name
              (invariant-findings-after
               "UPDATE accounts SET state = 'x' WHERE subject = 's-2'"
               "INSERT INTO account_permissions VALUES ('s-9', 'admin')"))))

(define-test an-account-without-a-subject-hides-no-orphan
  ;; NOT IN answers NULL, not true, once the list holds a NULL
  (dolist (orphan '(("permission-has-account"
                     "INSERT INTO account_permissions VALUES ('s-9', 'reader')")
                    ("password-has-account"
                     "INSERT INTO password_credentials SELECT 's-9', phc, 1 FROM password_credentials WHERE subject = 's-1'")
                    ("idempotency-record-has-account"
                     "UPDATE idempotency_records SET subject = 's-9'")))
    (is equal (list "account-has-subject" (first orphan))
        (mapcar #'finding-name
                (invariant-findings-after
                 "INSERT INTO accounts VALUES (NULL, 'other', 'Other', 'active', 1, 1, 1)"
                 (second orphan))))))

(define-test the-verifier-names-at-most-five-subjects-and-counts-them-all
  (let ((finding (first (apply #'invariant-findings-after
                               (mapcar (lambda (number)
                                         (format nil "INSERT INTO account_permissions VALUES ('x-~D', 'p')" number))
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
        (execute! connection "DROP TABLE account_permissions"))
      (is equal (list (format nil "not verified: no table account_permissions, password_credentials~%")
                      2)
          (answer path)))))
