(in-package #:konbini.service.koseki.tests)

;;;; Asking for a deletion (WP34) and resuming one (WP35): src/deletion-admission.lisp.

(defun admission-request! (connection &key (subject +store-subject+) (operation +deletion-id+)
                                        (event-id +store-event-id+))
  "REQUEST-DELETION! in a transaction, its two values as a list."
  (multiple-value-list
   (with-write-transaction (connection)
     (request-deletion! connection :subject subject :participants +deletion-build+
                                   :actor +store-other-subject+ :operation operation
                                   :event-id event-id :request-id +store-request-id+
                                   :now +store-now+))))

(define-test one-transaction-ends-every-bearer-and-makes-one-operation
  ;; ADR 0012 AC 16; ADR 0014 AC 4. A setup token stands, as well as a session and an API token.
  ;; WATCHED: REVOKE-SETUP-TOKENS! left out
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys)))
        (store-account! connection :permissions '("admin"))
        (store-session! connection keys (store-credential))
        (store-api-token! connection keys (store-token-credential :api-token (invariant-uuid 1)))
        (store-setup-token! connection keys
                            (store-token-credential :setup-token (invariant-uuid 2))))
      (is equal (list :accepted +deletion-id+) (admission-request! connection))
      (is equal '(("deletion-pending" 2))
          (query-rows connection "SELECT state, revision FROM accounts"))
      (is equal '() (deletion-table connection "account_permissions"))
      (dolist (table '("sessions" "api_tokens" "password_setup_tokens"))
        (is = 0 (query-value connection
                             (format nil "SELECT count(*) FROM ~A WHERE revoked_at_ms IS NULL" table))
            "~A" table))
      (is equal (list "pending" 0 0 0 +store-now+ nil nil nil) (deletion-row connection))
      (is equal '(("archives" "unacknowledged" 0 nil) ("reader" "unacknowledged" 0 nil))
          (deletion-participant-rows connection))
      (is equal (list (list "deletion_requested" "succeeded" +store-subject+ +deletion-id+
                            +store-other-subject+ +store-request-id+ +store-now+))
          (store-audit-rows connection)))))

(define-test a-second-request-is-told-of-the-first-operation-and-writes-nothing
  ;; ADR 0012 AC 15; ADR 0014 AC 51.
  ;; WATCHED: the operation that is there not looked for, which the UNIQUE of the table turns into an
  ;; error; the same in a table without that constraint, where a second operation is made
  (with-deletion-database (connection)
    (deletion-add! connection)
    (is equal (list :existing-operation +deletion-id+)
        (admission-request! connection :operation (invariant-uuid 9)))
    (is equal '() (store-audit-rows connection))
    (is = 1 (query-value connection "SELECT count(*) FROM deletion_operations"))))

(define-test a-resumption-clears-the-failures-and-keeps-what-was-confirmed
  ;; DEL-06; ADR 0012 AC 19; the owner's answer 17A.
  ;; WATCHED: the acknowledgements cleared with the failures
  (with-deletion-database (connection)
    (deletion-add! connection :state "blocked" :attempts 12 :finalization-failures 3
                              :process-recoveries 1
                              :participants '(("archives" "acknowledged" 2 5)
                                              ("reader" "unacknowledged" 10)))
    (flet ((resume! ()
             (multiple-value-list
              (with-write-transaction (connection)
                (resume-deletion! connection :operation +deletion-id+ :actor +store-other-subject+
                                             :event-id +store-event-id+
                                             :request-id +store-request-id+ :now +store-now+)))))
      (is equal (list :resumed +deletion-id+) (resume!))
      (is equal (list "pending" 12 0 1 +store-now+ nil nil nil) (deletion-row connection))
      (is equal '(("archives" "acknowledged" 0 5) ("reader" "unacknowledged" 0 nil))
          (deletion-participant-rows connection))
      (is equal (list :not-blocked +deletion-id+) (resume!))
      (is = 1 (length (store-audit-rows connection))))))

;;; What the tests below are made of. The helpers are prefixed ADMISSION-.

(defun admission-rows (connection &key (without '()))
  "Every row of every table but those named WITHOUT, as (TABLE ROWS)."
  (mapcar (lambda (row)
            (list (first row) (query-rows connection (format nil "SELECT * FROM ~A" (first row)))))
          (remove-if (lambda (row) (member (first row) without :test #'string=))
                     (query-rows connection
                                 "SELECT name FROM sqlite_schema WHERE type = 'table' AND name NOT LIKE 'sqlite~_%' ESCAPE '~' ORDER BY name"))))

(defun admission-text (rows)
  "ROWS, of ADMISSION-ROWS, as one text, with each blob as the characters it may hold: the answer that is
stored for a key is one, and as a vector of numbers it would hide what it says."
  (labels ((shown (value)
             (typecase value
               (cons (mapcar #'shown value))
               ((vector (unsigned-byte 8)) (map 'string #'code-char value))
               (t value))))
    (prin1-to-string (shown rows))))

(defun admission-account! (connection keys number &key (subject +store-subject+) (login-name "hana")
                                                    (permissions '("admin")) phc)
  "An account with one live session, one API token and one setup token, NUMBER and the two after it."
  (store-account! connection :subject subject :login-name login-name :permissions permissions
                             :phc phc)
  (store-session! connection keys (store-credential (invariant-uuid number)) :subject subject)
  (store-api-token! connection keys
                    (store-token-credential :api-token (invariant-uuid (1+ number)))
                    :subject subject :permissions permissions)
  (store-setup-token! connection keys
                      (store-token-credential :setup-token (invariant-uuid (+ 2 number)))
                      :subject subject))

(defmacro with-admission-database ((connection) &body body)
  "BODY with CONNECTION to a database with the accounts of Hana and of Ada, each an administrator with a
password and every kind of bearer."
  (alexandria:with-gensyms (path)
    `(with-database (,path)
       (with-connection (,connection ,path)
         (admission-account! ,connection (store-keys) 1 :phc "a hash")
         (admission-account! ,connection (store-keys) 11 :subject +store-other-subject+
                                                         :login-name "ada" :phc "a hash")
         ,@body))))

(defun admission-of (connection subject)
  "What belongs to SUBJECT in each table of accounts and bearers."
  (mapcar (lambda (table)
            (query-rows connection (format nil "SELECT * FROM ~A WHERE subject = ?" table) subject))
          '("accounts" "account_permissions" "password_credentials" "sessions" "api_tokens"
            "password_setup_tokens")))

(define-test an-admission-keeps-the-name-the-password-and-every-other-account
  ;; KAC-07: "retain the login claim"; ADR 0012 AC 16, "reserves the name".
  ;; WATCHED: the password's row deleted; a revocation without its subject
  (with-admission-database (connection)
    (let ((others (admission-of connection +store-other-subject+)))
      (is equal (list :accepted +deletion-id+) (admission-request! connection))
      (is equalp others (admission-of connection +store-other-subject+))
      (is equal (list (list "hana" "hana" "deletion-pending" 2 1 +store-now+))
          (query-rows connection "SELECT login_name, display_name, state, revision, created_at_ms, updated_at_ms FROM accounts WHERE subject = ?"
                      +store-subject+))
      (is = 1 (query-value connection
                           "SELECT count(*) FROM password_credentials WHERE subject = ?"
                           +store-subject+))
      (dolist (table '("sessions" "api_tokens" "password_setup_tokens"))
        (is equal (list (list +store-now+))
            (query-rows connection
                        (format nil "SELECT revoked_at_ms FROM ~A WHERE subject = ?" table)
                        +store-subject+)
            "~A" table))
      (is equal (list (list "administrator" +store-now+))
          (query-rows connection "SELECT requested_by, created_at_ms FROM deletion_operations")))))

(alexandria:define-constant +admission-writes+
    '("UPDATE ON accounts" "DELETE ON account_permissions" "UPDATE ON sessions"
      "UPDATE ON api_tokens" "UPDATE ON password_setup_tokens" "INSERT ON deletion_operations"
      "INSERT ON deletion_participants"
      ;; the second of the two rows, once the first is written
      "INSERT ON deletion_participants WHEN NEW.participant = 'reader'"
      "INSERT ON audit_events")
  :test #'equal
  :documentation "Every write of an admission, as the event of a trigger.")

(define-test an-admission-whose-any-write-fails-leaves-nothing
  ;; ADR 0012 AC 16, "atomically". WATCHED: a commit before the event is appended
  (with-admission-database (connection)
    (let ((before (admission-rows connection)))
      (dolist (write +admission-writes+)
        (execute! connection (format nil "CREATE TRIGGER no_write BEFORE ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                                     write))
        (fail (admission-request! connection) 'konbini.lib.sqlite:database-error)
        (execute! connection "DROP TRIGGER no_write")
        (is equalp before (admission-rows connection) "~A" write))
      (is equal (list :accepted +deletion-id+) (admission-request! connection)))))

(define-test an-admission-takes-its-trigger-its-kind-and-its-actor-from-its-caller
  ;; KAC-11 has the same effects, another event, no principal and no request
  (with-admission-database (connection)
    (is equal '()
        (multiple-value-list
         (with-write-transaction (connection)
           (admit-deletion! connection
                            :account (find-account connection +store-subject+)
                            :operation +deletion-id+ :trigger :reconciliation :participants '()
                            :kind :deletion-readmitted :actor nil :event-id +store-event-id+
                            :request-id nil :now +store-now+))))
    (is equal (list (list "deletion_readmitted" "succeeded" +store-subject+ +deletion-id+ nil nil
                          +store-now+))
        (store-audit-rows connection))
    (is equal "reconciliation"
        (values (query-value connection "SELECT requested_by FROM deletion_operations")))
    (is equal '() (deletion-participant-rows connection))))

(define-test an-account-that-waits-for-its-deletion-is-not-admitted-again
  ;; WATCHED: the state not asked, so that the account is admitted again
  (with-deletion-database (connection)
    (let ((before (admission-rows connection)))
      (fail (with-write-transaction (connection)
              (admit-deletion! connection
                               :account (find-account connection +store-subject+)
                               :operation +deletion-id+ :trigger :owner :participants '()
                               :kind :deletion-requested :actor nil :event-id +store-event-id+
                               :request-id nil :now +store-now+))
          'type-error)
      (is equalp before (admission-rows connection)))))

(define-test each-request-for-a-deletion-has-its-outcome
  ;; KAC-07, KAC-10; ADR 0012 AC 14; ADR 0014 AC 17. Each row: what the database is told first, the
  ;; subject, and the outcome. WATCHED: the guard left out; an administrator without a
  ;; password counted; a disabled account refused
  (let ((ada "UPDATE accounts SET state = 'disabled' WHERE login_name = 'ada'"))
    (dolist (row (list (list "another administrator is there" '() +store-subject+ :accepted)
                       (list "the other is disabled" (list ada) +store-subject+ :last-admin)
                       (list "the other has no password"
                             (list (format nil "DELETE FROM password_credentials WHERE subject = '~A'"
                                           +store-other-subject+))
                             +store-subject+ :last-admin)
                       (list "the other is no administrator"
                             (list (format nil "DELETE FROM account_permissions WHERE subject = '~A'"
                                           +store-other-subject+))
                             +store-subject+ :last-admin)
                       ;; one that is not counted is not the last, whoever is there
                       (list "the one itself is disabled"
                             (list "UPDATE accounts SET state = 'disabled'") +store-subject+ :accepted)
                       (list "the one itself has no password" (list "DELETE FROM password_credentials")
                             +store-subject+ :accepted)
                       (list "the one itself is no administrator"
                             (list "DELETE FROM account_permissions") +store-subject+ :accepted)
                       (list "nobody has it" '() (invariant-uuid 99) :not-found)))
      (destructuring-bind (what statements subject outcome) row
        (with-admission-database (connection)
          (dolist (statement statements) (execute! connection statement))
          (let ((before (admission-rows connection)))
            (is equal (list outcome (and (eq :accepted outcome) +deletion-id+))
                (admission-request! connection :subject subject) "~A" what)
            (unless (eq :accepted outcome)
              (is equalp before (admission-rows connection) "~A" what))))))))

(define-test an-administrator-asks-for-the-deletion-of-their-own-account
  ;; The actor is the subject, and the other administrator is left
  (with-admission-database (connection)
    (is equal (list :accepted +deletion-id+)
        (admission-request! connection :subject +store-other-subject+))
    (is equal (list (list +store-other-subject+ +store-other-subject+))
        (query-rows connection "SELECT subject, actor FROM audit_events"))
    ;; and now Hana is the last
    (is equal '(:last-admin nil)
        (admission-request! connection :operation (invariant-uuid 9)
                                       :event-id (invariant-uuid 10)))))

(define-test a-request-is-told-of-the-operation-whatever-became-of-it
  ;; KAC-10; ADR 0014 AC 51. An operation that stands is found before the last administrator is
  ;; asked for. WATCHED: the operation looked for only while the account is there
  (dolist (state '("pending" "leased" "retry" "blocked" "completed"))
    (with-deletion-database (connection)
      (deletion-add! connection :state (if (string= "leased" state) "pending" state))
      (when (string= "leased" state) (deletion-lease! connection))
      (when (string= "completed" state)
        (execute! connection "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 5)"
                  +store-subject+ +deletion-id+)
        (execute! connection "DELETE FROM accounts"))
      (let ((before (admission-rows connection)))
        ;; twice: the answer is a stored fact
        (dotimes (index 2)
          (is equal (list :existing-operation +deletion-id+)
              (admission-request! connection :operation (invariant-uuid 9)) "~A" state))
        (is equalp before (admission-rows connection) "~A" state)))))

(define-test an-argument-of-an-admission-is-refused-and-not-shown-and-nothing-is-written
  ;; WATCHED: the participants asked once the first write has been committed; those of a request not asked
  ;; when nothing would be written
  (with-admission-database (connection)
    (let ((before (admission-rows connection))
          (account (find-account connection +store-subject+)))
      (flet ((admit! (&key (connection connection) (account account) (operation +deletion-id+)
                        (trigger :owner) (participants +deletion-build+) (kind :deletion-requested)
                        (actor +store-subject+) (event-id +store-event-id+)
                        (request-id +store-request-id+) (now +store-now+))
               (with-write-transaction (connection)
                 (admit-deletion! connection :account account :operation operation :trigger trigger
                                             :participants participants :kind kind :actor actor
                                             :event-id event-id :request-id request-id :now now)))
             (request! (&key (subject (invariant-uuid 99)) (participants +deletion-build+)
                          (actor +store-subject+) (operation +deletion-id+)
                          (event-id +store-event-id+) (request-id +store-request-id+)
                          (now +store-now+))
               (with-write-transaction (connection)
                 (request-deletion! connection :subject subject :participants participants
                                               :actor actor :operation operation :event-id event-id
                                               :request-id request-id :now now)))
             (resume! (&key (operation (invariant-uuid 99)) (actor +store-subject+)
                         (event-id +store-event-id+) (request-id +store-request-id+)
                         (now +store-now+))
               (with-write-transaction (connection)
                 (resume-deletion! connection :operation operation :actor actor :event-id event-id
                                              :request-id request-id :now now))))
        (redaction-each (admit! :account m) (admit! :account nil) (admit! :operation m)
                        (admit! :trigger m) (admit! :participants m)
                        (admit! :participants (list m m)) (admit! :kind m) (admit! :actor m)
                        (admit! :event-id m) (admit! :request-id m) (admit! :now m)
                        (request! :subject m) (request! :participants m) (request! :actor m)
                        (request! :actor nil) (request! :operation m) (request! :event-id m)
                        (request! :request-id m) (request! :now m)
                        (resume! :operation m) (resume! :actor m) (resume! :actor nil)
                        (resume! :event-id m) (resume! :request-id m) (resume! :now m)
                        (admit-deletion! m) (request-deletion! m) (resume-deletion! m)
                        ;; a connection in no write transaction
                        (admit-deletion! connection) (request-deletion! connection)
                        (resume-deletion! connection))
        (is equalp before (admission-rows connection))))))

;;; Resuming

(defun admission-resume! (connection &key (operation +deletion-id+) (now +store-now+))
  "RESUME-DELETION! in a transaction, its two values as a list."
  (multiple-value-list
   (with-write-transaction (connection)
     (resume-deletion! connection :operation operation :actor +store-other-subject+
                                  :event-id +store-event-id+ :request-id +store-request-id+
                                  :now now))))

(define-test only-a-blocked-operation-is-resumed
  ;; DEL-06; the state and event matrix. WATCHED: one in retry resumed
  (with-deletion-database (connection)
    (is equal '(:not-found nil) (admission-resume! connection))
    (is equal '() (store-audit-rows connection)))
  (dolist (state '("pending" "leased" "retry" "completed"))
    (with-deletion-database (connection)
      (deletion-add! connection :state (if (string= "leased" state) "pending" state)
                                :participants '(("archives" "unacknowledged" 3)))
      (when (string= "leased" state) (deletion-lease! connection))
      (let ((before (admission-rows connection)))
        (is equal (list :not-blocked +deletion-id+) (admission-resume! connection) "~A" state)
        (is equalp before (admission-rows connection) "~A" state)))))

(define-test a-resumption-names-the-account-and-its-administrator-and-touches-no-other
  ;; The owner's answer 17A. WATCHED: the actor as the subject; the failures of every
  ;; operation cleared
  (with-deletion-database (connection)
    (let ((other (invariant-uuid 40)))
      (deletion-add! connection :state "blocked" :finalization-failures 4
                                :participants '(("archives" "not_in_build" 3 8)))
      (deletion-add! connection :id other :subject +store-other-subject+ :state "blocked"
                                :finalization-failures 6
                                :participants '(("archives" "unacknowledged" 10)))
      (is equal (list :resumed +deletion-id+) (admission-resume! connection :now 77))
      (is equal (list "pending" 0 0 0 77 nil nil nil) (deletion-row connection))
      (is equal '(("archives" "not_in_build" 0 8)) (deletion-participant-rows connection))
      (is equal (list "blocked" 0 6 0 nil "database_unavailable" nil nil)
          (deletion-row connection other))
      (is equal '(("archives" "unacknowledged" 10 nil)) (deletion-participant-rows connection other))
      (is equal (list (list "deletion_resumed" "succeeded" +store-subject+ +deletion-id+
                            +store-other-subject+ +store-request-id+ 77))
          (store-audit-rows connection)))))

(define-test a-resumption-whose-any-write-fails-leaves-the-operation-blocked
  ;; WATCHED: a commit before the event is appended
  (with-deletion-database (connection)
    (deletion-add! connection :state "blocked" :participants '(("archives" "unacknowledged" 10)))
    (let ((before (admission-rows connection)))
      (dolist (write '("UPDATE ON deletion_operations" "UPDATE ON deletion_participants"
                       "INSERT ON audit_events"))
        (execute! connection (format nil "CREATE TRIGGER no_write BEFORE ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                                     write))
        (fail (admission-resume! connection) 'konbini.lib.sqlite:database-error)
        (execute! connection "DROP TRIGGER no_write")
        (is equalp before (admission-rows connection) "~A" write)))))

;;; Races. Each loser is forced to be second, and then two threads are let go at once

(defun admission-admit! (world subject &key (operation (invariant-uuid 50)))
  "The deletion of SUBJECT admitted beside the operation that a test is about, on the test's connection."
  (admission-request! (world-connection world) :subject subject :operation operation
                                               :event-id (invariant-uuid 51)))

(define-test a-deletion-that-is-admitted-during-a-sign-in-lets-nobody-in
  ;; ADR 0012 AC 2. The password was verified, and the transaction finds the account waiting.
  ;; WATCHED: the state of the account left as it was by the admission
  (with-sign-in-world (world)
    (world-account! world)
    (let ((connection (world-connection world)))
      (is eq :failed
          (sessions-interposed
           (lambda ()
             (is equal (list :accepted (invariant-uuid 50)) (admission-admit! world +store-subject+)))
           (lambda ()
             (sign-in-outcome (lambda () (world-attempt! world "hana" *store-password*))))))
      (is = 0 (query-value connection "SELECT count(*) FROM sessions"))
      ;; and nobody afterwards
      (is eq :failed (sign-in-outcome (lambda () (world-attempt! world "hana" *store-password*)))))))

(define-test a-sign-in-that-commits-before-an-admission-has-its-session-ended
  ;; the same race in the other order
  (with-sign-in-world (world)
    (world-account! world)
    (let ((connection (world-connection world)))
      (is equal (list :accepted +deletion-id+)
          (sessions-interposed
           (lambda ()
             (is eq :signed-in
                 (sign-in-outcome (lambda () (world-attempt! world "hana" *store-password*)))))
           (lambda () (admission-request! connection))))
      (is equal (list (list +store-now+))
          (query-rows connection "SELECT revoked_at_ms FROM sessions")))))

(define-test a-deletion-that-is-admitted-before-a-token-is-stored-leaves-none
  ;; TOK-01 asks for its session again in its own transaction
  (with-sign-in-world (world)
    (world-account! world)
    (let* ((connection (world-connection world))
           (keys (koseki-verifier-keys (world-service world))))
      (store-session! connection keys (store-credential (invariant-uuid 1)))
      (is eq :unauthorized
          (sessions-interposed
           (lambda () (admission-admit! world +store-subject+))
           (lambda ()
             (with-write-transaction (connection)
               (create-api-token! connection (store-token-credential :api-token (invariant-uuid 2))
                                  :keys keys :session-id (invariant-uuid 1)
                                  :subject +store-subject+ :label nil :permissions '()
                                  :expires-at nil :maximum 25 :event-id +store-event-id+
                                  :request-id +store-request-id+ :now +store-now+
                                  :absolute-ms 2592000000 :idle-ms 604800000)))))
      (is = 0 (query-value connection "SELECT count(*) FROM api_tokens")))))

(define-test a-deletion-that-is-admitted-during-a-redemption-gives-no-password
  ;; PST-04: the setup token is revoked, and the redemption's transaction finds it so
  (with-sign-in-world (world)
    (let* ((connection (world-connection world))
           (credential (store-token-credential :setup-token)))
      (store-account! connection)
      (store-setup-token! connection (koseki-verifier-keys (world-service world)) credential)
      (false (sessions-interposed
              (lambda () (admission-admit! world +store-subject+))
              (lambda ()
                (redemption-attempt! world (credential-text credential) "another password~~~"))))
      (is = 0 (query-value connection "SELECT count(*) FROM password_credentials"))
      (is equal (list nil +store-now+) (cddr (store-setup-token-times connection))))))

(defun admission-at-once (&rest functions)
  "What each of FUNCTIONS answers, as FAKE-ARGON2-FINISH says it, each on a thread of its own, once every one
of them stands before its first write transaction."
  (let ((arrived (sb-thread:make-semaphore))
        (release (sb-thread:make-semaphore))
        (waited (make-hash-table :test 'eq :synchronized t)))
    (sb-int:encapsulate
     'konbini.lib.sqlite:call-with-write-transaction 'admission-at-once
     (lambda (next &rest arguments)
       (let ((thread sb-thread:*current-thread*))
         (when (and (string= "argon2 test" (sb-thread:thread-name thread))
                    (not (gethash thread waited)))
           (setf (gethash thread waited) t)
           (sb-thread:signal-semaphore arrived)
           (sb-thread:wait-on-semaphore release :timeout *fake-argon2-limit-seconds*)))
       (apply next arguments)))
    (unwind-protect
         (let ((threads (mapcar #'fake-argon2-spawn functions)))
           (true (sb-thread:wait-on-semaphore arrived :n (length functions)
                                                      :timeout *fake-argon2-limit-seconds*))
           (sb-thread:signal-semaphore release (length functions))
           (mapcar #'fake-argon2-finish threads))
      (sb-int:unencapsulate 'konbini.lib.sqlite:call-with-write-transaction 'admission-at-once))))

(defun admission-pooled-request (world subject actor number)
  "A function that asks, as ACTOR and on a pooled connection, for the deletion of SUBJECT. The operation is
NUMBER and the event the one after it."
  (lambda ()
    (with-pooled-connection (connection (koseki-pool (world-service world)))
      (with-write-transaction (connection)
        (request-deletion! connection :subject subject :participants +deletion-build+ :actor actor
                                      :operation (invariant-uuid number)
                                      :event-id (invariant-uuid (1+ number))
                                      :request-id +store-request-id+ :now +store-now+)))))

(define-test of-two-requests-at-once-one-makes-the-operation-and-the-other-is-told-of-it
  ;; The model's races: "Two deletion requests for one subject"
  (with-sign-in-world (world)
    (world-account! world)
    (let* ((connection (world-connection world))
           (answers (admission-at-once
                     (admission-pooled-request world +store-subject+ +store-other-subject+ 60)
                     (admission-pooled-request world +store-subject+ +store-other-subject+ 70)))
           (id (values (query-value connection "SELECT id FROM deletion_operations"))))
      (is equal (list (list :accepted id) (list :existing-operation id))
          (sort (copy-list answers) #'string< :key #'first))
      (is = 1 (query-value connection "SELECT count(*) FROM deletion_operations"))
      (is = 2 (query-value connection "SELECT count(*) FROM deletion_participants"))
      (is = 2 (query-value connection "SELECT revision FROM accounts"))
      (is = 1 (length (store-audit-rows connection))))))

(define-test of-two-administrators-who-delete-each-other-one-stays
  ;; ADR 0012 AC 14; ADR 0014 AC 17. WATCHED: the guard asked outside the transaction
  (with-sign-in-world (world)
    (world-account! world :permissions '("admin"))
    (world-account! world :subject +store-other-subject+ :login-name "ada" :permissions '("admin"))
    (let* ((connection (world-connection world))
           (answers (admission-at-once
                     (admission-pooled-request world +store-other-subject+ +store-subject+ 60)
                     (admission-pooled-request world +store-subject+ +store-other-subject+ 70))))
      (is equal '(:accepted :last-admin) (sort (mapcar #'first answers) #'string<))
      (is equal '(("active") ("deletion-pending"))
          (query-rows connection "SELECT state FROM accounts ORDER BY state"))
      (is = 1 (query-value connection "SELECT count(*) FROM account_permissions")))))
