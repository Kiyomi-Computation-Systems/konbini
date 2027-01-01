(in-package #:konbini.service.koseki.tests)

;;;; The end of a deletion (WP36): src/deletion-finalization.lisp. The helpers are prefixed
;;;; FINALIZATION-. Hana is the person who is deleted, and Ada the administrator who stays.

(alexandria:define-constant +finalization-ada+ +store-other-subject+ :test #'string=)
(alexandria:define-constant +finalization-hash+ "canary~~~password-hash" :test #'string=)
(alexandria:define-constant +finalization-label+ "canary~~~token-label" :test #'string=)
(alexandria:define-constant +finalization-login-name+ "canary~~~login-name" :test #'string=)
(alexandria:define-constant +finalization-display-name+ "Canary~~~Display Name" :test #'string=)
(alexandria:define-constant +finalization-settled+ '(("archives" "acknowledged" 0 1)
                                                     ("reader" "acknowledged" 0 1))
  :test #'equal)

(defun finalization! (connection &key (operation +deletion-id+) (build +deletion-build+)
                                   (token +deletion-token+) (event-id +store-event-id+)
                                   (now (1+ +store-now+)))
  "FINALIZE-DELETION! of the operation of a test, in a transaction."
  (with-write-transaction (connection)
    (finalize-deletion! connection (deletion-test-policy)
                        :operation operation :build build :token token
                        :event-id event-id :now now)))

;;; What a database holds

(defun finalization-schema (path)
  "((TABLE COLUMN REFERS) ...): each column of each table at PATH, by name; REFERS is the table that its
foreign key names, or NIL. The library refuses a pragma, so the binding asks."
  (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
    (sqlite:with-open-database (database path)
      (sqlite:execute-to-list
       database
       "SELECT t.name, c.name, k.\"table\" FROM sqlite_schema AS t JOIN pragma_table_info(t.name) AS c LEFT JOIN pragma_foreign_key_list(t.name) AS k ON k.\"from\" = c.name WHERE t.type = 'table' AND t.name NOT LIKE 'sqlite\\_%' ESCAPE '\\' ORDER BY 1, 2"))))

(defun finalization-migrate! (path statement)
  "What a later migration does: the library lets no other caller alter a table."
  (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
    (sqlite:with-open-database (database path)
      (sqlite:execute-non-query database statement))))

(defun finalization-tables (path)
  (remove-duplicates (mapcar #'first (finalization-schema path)) :test #'string=))

(defun finalization-database (path connection)
  "Every row of every table at PATH, for a test that says that nothing has changed."
  (mapcar (lambda (table) (cons table (deletion-table connection table)))
          (finalization-tables path)))

(defun finalization-places (path connection text)
  "(TABLE COLUMN) of each column at PATH with a value that is TEXT or has it inside, as a record's path
and its stored answer do."
  (mapcar (lambda (entry) (list (first entry) (second entry)))
          (remove-if (lambda (entry)
                       (zerop (query-value
                               connection
                               (format nil "SELECT count(*) FROM \"~A\" WHERE instr(CAST(\"~A\" AS BLOB), CAST(? AS BLOB)) > 0"
                                       (first entry) (second entry))
                               text)))
                     (finalization-schema path))))

;;; A person with a row wherever there can be one

(defun finalization-record! (connection caller key path body about)
  "A record of CALLER with the answer BODY, about the account ABOUT unless that is NIL."
  (let ((name (make-record-name :subject caller :method "POST" :path path :operation "x.make" :key key)))
    (with-write-transaction (connection)
      (store-response! connection (make-keyed-request name :body (utf-8 "{}") :query nil) +store-now+
                       (make-stored-response 201 '() :media-type "application/json" :body (utf-8 body)))
      (when about
        (execute! connection
                  "INSERT INTO idempotency_record_subjects (about_subject, subject, method, path, operation, idempotency_key, stored_at_ms) VALUES (?, ?, 'POST', ?, 'x.make', ?, ?)"
                  about caller path key +store-now+)))))

(defun finalization-person! (connection subject login-name display-name phc label first state)
  "An account with a password, a permission, two sessions, two API tokens and two setup tokens, one of
each ended. FIRST is the number of its first credential."
  (let ((keys (store-keys)))
    (store-account! connection :subject subject :login-name login-name :state state
                               :permissions '("admin") :phc phc)
    (execute! connection "UPDATE accounts SET display_name = ? WHERE subject = ?" display-name subject)
    (dolist (ended '(nil 5))
      (flet ((id (place) (invariant-uuid (+ first place (if ended 1 0)))))
        (store-session! connection keys (store-credential (id 0)) :subject subject :revoked-at ended)
        (store-api-token! connection keys (store-token-credential :api-token (id 2))
                          :subject subject :label label :permissions '("admin") :revoked-at ended)
        (store-setup-token! connection keys (store-token-credential :setup-token (id 4))
                            :subject subject :revoked-at ended)))))

(defun finalization-events! (connection)
  "Hana as the subject of an event of Ada's, and as the one who acted in an event about Ada."
  (append-audit-event! connection :id (invariant-uuid 300) :kind :account-provisioned
                                  :subject +store-subject+ :actor +finalization-ada+ :now 1)
  (append-audit-event! connection :id (invariant-uuid 301) :kind :account-changed
                                  :subject +finalization-ada+ :actor +store-subject+ :now 2))

(defun finalization-arrange! (connection &key (participants +finalization-settled+))
  "Ada, and Hana whose deletion is leased, each with a row in every table that can name them."
  (finalization-person! connection +finalization-ada+ "ada" "Ada" (history-phc 1) "laptop" 100 "active")
  (finalization-person! connection +store-subject+ +finalization-login-name+
                        +finalization-display-name+ +finalization-hash+ +finalization-label+ 200
                        "deletion-pending")
  (flet ((creation (subject names) (format nil "{\"id\":\"~A\",\"names\":\"~A\"}" subject names)))
    (let ((hana (format nil "~A ~A" +finalization-login-name+ +finalization-display-name+)))
      ;; who sent it, and who it is about, in each pair; then one of each about nobody
      (finalization-record! connection +finalization-ada+ "a-h" "/subjects"
                            (creation +store-subject+ hana) +store-subject+)
      (finalization-record! connection +finalization-ada+ "a-h-2"
                            (format nil "/subjects/~A/password-setups" +store-subject+) "{}"
                            +store-subject+)
      (finalization-record! connection +store-subject+ "h-a" "/subjects"
                            (creation +finalization-ada+ "ada") +finalization-ada+)
      (finalization-record! connection +store-subject+ "h-h" "/subjects" (creation +store-subject+ hana)
                            +store-subject+)
      (finalization-record! connection +finalization-ada+ "a-a" "/subjects" "{}" +finalization-ada+)
      (finalization-record! connection +store-subject+ "h" "/api-tokens" (creation +store-subject+ hana)
                            nil)
      (finalization-record! connection +finalization-ada+ "a" "/api-tokens" "{}" nil)))
  (with-write-transaction (connection)
    (finalization-events! connection))
  (deletion-add! connection :participants participants :process-recoveries 1)
  (deletion-lease! connection))

(defmacro with-finalization ((path connection &rest options) &body body)
  "BODY with CONNECTION to the database at PATH, as FINALIZATION-ARRANGE! leaves it."
  `(with-database (,path)
     (with-connection (,connection ,path)
       (finalization-arrange! ,connection ,@options)
       ,@body)))

;;; The guard of a finalization

(define-test a-participant-of-the-build-that-has-not-confirmed-keeps-everything
  ;; ADR 0012 AC 17; FL-KOS-DEL-01. Three rows, two of them settled, and a build of two.
  ;; WATCHED: the settled rows counted and compared with the length of the build. A second:
  ;; an identifier of the build that the operation lacks is not looked for
  (dolist (participants '((("archives" "acknowledged" 0 1) ("gone" "acknowledged" 0 1) "reader")
                          (("archives" "acknowledged" 0 1))
                          ;; compiled in again since: DEL-02 has not set it back yet
                          (("archives" "acknowledged" 0 1) ("reader" "not_in_build" 0 1))
                          ("archives" "reader") ()))
    (with-finalization (path connection :participants participants)
      (let ((before (finalization-database path connection)))
        (is eq :not-permitted (finalization! connection) "~S" participants)
        (is equalp before (finalization-database path connection) "~S" participants)))))

(define-test an-operation-finalizes-once-nobody-of-the-build-is-left
  ;; ADR 0012, "Finalization guard"; AC 19. WATCHED: one that is not in the build waited for;
  ;; one that confirmed and was then dropped from the build waited for
  (dolist (row '((() ())
                 (() (("archives" "not_in_build" 0 1)))
                 (() (("archives" "acknowledged" 0 1)))
                 (("archives") (("archives" "acknowledged" 3 1) ("reader" "not_in_build" 2 1)))))
    (destructuring-bind (build participants) row
      (with-deletion-database (connection)
        (deletion-add! connection :participants participants)
        (deletion-lease! connection)
        (let ((before (deletion-participant-rows connection)))
          (is eq :completed (finalization! connection :build build) "~S" row)
          ;; what each confirmed stays to be read
          (is equal before (deletion-participant-rows connection)))))))

(define-test a-finalization-without-the-current-lease-writes-nothing
  ;; ADR 0012 AC 21; decision 31. WATCHED: the token not compared; the time not compared; the
  ;; time compared with "at or before"
  (with-finalization (path connection)
    (let ((expiry (+ +store-now+ 300000))
          (before (finalization-database path connection)))
      (dolist (options (list (list :token "another-token") (list :now expiry)
                             (list :now (1+ expiry)) (list :operation (invariant-uuid 9))))
        (is eq :stale-lease (apply #'finalization! connection options) "~S" options)
        ;; the lease is asked for before the participants are
        (is eq :stale-lease (apply #'finalization! connection :build '("another") options)
            "~S" options)
        (is equalp before (finalization-database path connection) "~S" options))
      (dolist (state '("pending" "retry" "blocked"))
        (execute! connection "UPDATE deletion_operations SET state = ?, next_due_ms = ?, reason = ?, lease_token = NULL, lease_expires_at_ms = NULL, lease_generation = NULL"
                  state (if (string= "blocked" state) nil +store-now+) (if (string= "blocked" state) "x" nil))
        (let ((before (finalization-database path connection)))
          (is eq :stale-lease (finalization! connection) "~A" state)
          (is equalp before (finalization-database path connection) "~A" state)))
      ;; the last millisecond of the lease is the holder's
      (deletion-lease! connection)
      (is eq :completed (finalization! connection :now (1- expiry))))))

;;; What goes

(alexandria:define-constant +finalization-keeps+
    '(;; AUD-01; ADR 0012, "Audit and disclosure": "An event may contain an opaque subject or resource ID",
      ;; and the model, KAC-08: "Audit events are not removed; they hold only the opaque subject ID"
      ("audit_events" "actor") ("audit_events" "subject")
      ;; ADR 0014, "Repeated deletion": "That identifier can always be read"
      ("deletion_operations" "subject")
      ;; ADR 0012, "Finalization": a tombstone "containing the subject ID"
      ("tombstones" "subject"))
  :test #'equal
  :documentation "(TABLE COLUMN) of each place that names a deleted account for good, and why it may: an
identifier is all that it holds.")

(alexandria:define-constant +finalization-names-nobody+
    '(;; by its token, whose own removal the foreign key refuses while a grant is there; its rows are
      ;; counted below
      "api_token_permissions"
      ;; by its operation, which stays
      "deletion_participants"
      ;; the keys of the instance and the history of the schema are no person's
      "schema_migrations" "verifier_key_generations")
  :test #'equal
  :documentation "The tables without a column that can name an account, and why each is right as it is.")

(defun finalization-findings (path connection finalize)
  "What is wrong with FINALIZE, a function that ends the deletion of Hana at PATH, whom
FINALIZATION-ARRANGE! has given her rows, judged by the schema as it stands there. No name of a column is
written here: one names an account when it refers to ACCOUNTS, or when a column of its name held exactly
Hana's identifier in some table.

  (:NOT-TRIED TABLE COLUMN)  the column can name an account, and the test has no row in which it does
  (:UNKNOWN TABLE)           no column can, and +FINALIZATION-NAMES-NOBODY+ does not know the table
  (:HELD TABLE COLUMN)       Hana is still there, and +FINALIZATION-KEEPS+ does not say why"
  (let* ((schema (finalization-schema path))
         (held (finalization-places path connection +store-subject+))
         (exact (remove-if (lambda (place)
                             (zerop (query-value connection
                                                 (format nil "SELECT count(*) FROM \"~A\" WHERE \"~A\" = ?"
                                                         (first place) (second place))
                                                 +store-subject+)))
                           held))
         (names (mapcar #'second exact))
         (naming (mapcar (lambda (entry) (list (first entry) (second entry)))
                         (remove-if-not (lambda (entry)
                                          (or (equal "accounts" (third entry))
                                              (member (second entry) names :test #'string=)))
                                        schema))))
    (funcall finalize)
    (append (mapcar (lambda (place) (cons :not-tried place))
                    (set-difference naming (append exact +finalization-keeps+) :test #'equal))
            (mapcar (lambda (table) (list :unknown table))
                    (set-difference (remove-duplicates (mapcar #'first schema) :test #'string=)
                                    (append (mapcar #'first naming) +finalization-names-nobody+)
                                    :test #'string=))
            (mapcar (lambda (place) (cons :held place))
                    (set-difference (finalization-places path connection +store-subject+)
                                    +finalization-keeps+ :test #'equal)))))

(define-test no-table-names-a-deleted-account-but-those-that-may
  ;; ADR 0012 AC 49; the plan, 1.4. WATCHED: each of the two statements about records left
  ;; out, which no foreign key holds; the sessions that are not revoked kept
  (with-finalization (path connection)
    (is equal '() (finalization-findings path connection
                                         (lambda () (is eq :completed (finalization! connection)))))
    ;; the grants of Ada's two tokens
    (is equal (list (invariant-uuid 102) (invariant-uuid 103))
        (mapcar #'first (query-rows connection "SELECT token FROM api_token_permissions ORDER BY 1")))))

(define-test a-table-of-a-later-migration-cannot-be-forgotten
  ;; The guard above, against tables that nobody has added to FINALIZE-DELETION!. WATCHED: the
  ;; foreign keys not read; the names not taken from what was held; an unknown table passed over
  (dolist (row '(("CREATE TABLE later (id TEXT, subject TEXT)" (:not-tried "later" "subject"))
                 ("CREATE TABLE later (id TEXT, about_subject TEXT)" (:not-tried "later" "about_subject"))
                 ("CREATE TABLE later (id TEXT, actor TEXT)" (:not-tried "later" "actor"))
                 ;; a name that no column has had yet
                 ("CREATE TABLE later (id TEXT, invited_by TEXT REFERENCES accounts (subject))"
                  (:not-tried "later" "invited_by"))
                 ("ALTER TABLE sessions ADD COLUMN opened_by TEXT REFERENCES accounts (subject)"
                  (:not-tried "sessions" "opened_by"))
                 ;; neither a key nor a name tells, so somebody has to say what it is
                 ("CREATE TABLE later (id TEXT, person TEXT)" (:unknown "later"))))
    (with-finalization (path connection)
      (finalization-migrate! path (first row))
      (is equal (rest row)
          (finalization-findings path connection (lambda () (finalization! connection)))
          "~A" (first row))))
  ;; and with a row in it the identifier is found
  (with-finalization (path connection)
    (finalization-migrate! path "CREATE TABLE later (id TEXT, subject TEXT)")
    (execute! connection "INSERT INTO later VALUES ('1', ?)" +store-subject+)
    (is equal '((:held "later" "subject"))
        (finalization-findings path connection (lambda () (finalization! connection))))))

(define-test a-finalization-touches-nothing-of-anybody-else
  ;; WATCHED: a statement without its subject
  (flet ((others (path connection)
           ;; every row of every table that does not name Hana, in a column or through her tokens
           (mapcar (lambda (entry)
                     (cons (first entry)
                           (remove-if (lambda (row)
                                        (or (member +store-subject+ row :test #'equal)
                                            (member (first row)
                                                    (list (invariant-uuid 202) (invariant-uuid 203))
                                                    :test #'equal)))
                                      (rest entry))))
                   (remove "deletion_participants" (finalization-database path connection)
                           :key #'first :test #'string=))))
    (with-finalization (path connection)
      (let ((before (others path connection)))
        (is eq :completed (finalization! connection))
        ;; the two records of Ada's that named Hana are all that she has lost
        (is equal '("a" "a-a")
            (mapcar #'first (query-rows connection
                                        "SELECT idempotency_key FROM idempotency_records ORDER BY 1")))
        (is equal '(("a-a"))
            (query-rows connection "SELECT idempotency_key FROM idempotency_record_subjects"))
        (flet ((but-the-records (tables)
                 (remove-if (lambda (entry) (alexandria:starts-with-subseq "idempotency" (first entry)))
                            tables)))
          (is equalp (but-the-records before) (but-the-records (others path connection))))))))

(define-test a-finalization-leaves-a-tombstone-a-completed-operation-and-one-event
  ;; DEL-08, KAC-08; ADR 0012, "Finalization". WATCHED: the recoveries kept; the time of the
  ;; request in the tombstone; an actor in the event; no event
  (with-finalization (path connection)
    (let ((events (store-audit-rows connection))
          (now (+ 7 +store-now+)))
      (is eq :completed (finalization! connection :now now))
      (is equal (list (list +store-subject+ +deletion-id+ now)) (deletion-table connection "tombstones"))
      (is equal (list "completed" 1 0 0 nil nil nil now) (deletion-row connection))
      (is equal '((nil nil))
          (query-rows connection "SELECT lease_expires_at_ms, lease_generation FROM deletion_operations"))
      (is equal (append events (list (list "deletion_finalized" "succeeded" +store-subject+ +deletion-id+
                                           nil nil now)))
          (store-audit-rows connection))
      (multiple-value-bind (deleted-at operation) (find-tombstone connection +store-subject+)
        (is eql now deleted-at)
        (is equal +deletion-id+ operation)))))

(define-test what-a-deletion-leaves-can-itself-not-be-removed
  ;; ADR 0014, "That identifier can always be read"; the tombstone's own form is held by REGISTRY-TESTS.
  ;; No defect was planted: the migration is fixed by its digest
  (with-finalization (path connection)
    (finalization! connection)
    (let ((before (finalization-database path connection)))
      (execute! connection "DELETE FROM deletion_participants")
      (fail (execute! connection "DELETE FROM deletion_operations WHERE id = ?" +deletion-id+)
          'database-constraint-violation)
      (fail (execute! connection "UPDATE deletion_operations SET id = ?" (invariant-uuid 9))
          'database-constraint-violation)
      ;; nor is there a second one for the subject
      (fail (execute! connection "INSERT INTO tombstones VALUES (?, ?, 1)" +store-subject+ +deletion-id+)
          'database-constraint-violation)
      (is equalp (remove "deletion_participants" before :key #'first :test #'string=)
          (remove "deletion_participants" (finalization-database path connection)
                  :key #'first :test #'string=)))
    (is equal '("deleted_at_ms" "operation" "subject")
        (mapcar #'second (remove "tombstones" (finalization-schema path)
                                 :key #'first :test-not #'string=)))))

;;; All of it or none, once

(define-test a-finalization-that-fails-at-any-statement-has-changed-nothing
  ;; ADR 0012, "Koseki finalizes the account and operation atomically". The failpoint stands before each
  ;; statement in turn. Of all that fails here, a part
  ;; that commits alone is what it would show; WITH-WRITE-TRANSACTION does not nest, so none was planted
  (with-finalization (path connection)
    (let ((before (finalization-database path connection)))
      (nlet next ((count 0))
        (let ((outcome (handler-case
                           (replacement-failing-after count (lambda () (finalization! connection)))
                         (operation-aborted () :aborted))))
          (cond ((eq :aborted outcome)
                 (is equalp before (finalization-database path connection) "before statement ~D" count)
                 (next (1+ count)))
                (t
                 (is eq :completed outcome)
                 ;; two or more for the records, seven for the account, the tombstone, the operation
                 ;; and the event
                 (true (<= 12 count) "~D statements" count))))))))

(define-test a-storage-error-of-a-finalization-passes-and-the-next-try-is-whole
  ;; the event's identifier is taken, so the last insert fails. WATCHED: the error handled
  (with-finalization (path connection)
    (let ((before (finalization-database path connection)))
      (fail (finalization! connection :event-id (invariant-uuid 300)) 'database-constraint-violation)
      (is equalp before (finalization-database path connection))
      (is eq :completed (finalization! connection)))))

(define-test a-table-that-was-forgotten-stops-the-finalization-and-loses-nothing
  ;; The running system, where the guard above was passed by: the foreign key refuses the account's removal.
  ;; WATCHED: a statement whose error is handled, so that the operation completes and the account stays
  (with-finalization (path connection)
    (finalization-migrate! path "CREATE TABLE later (id TEXT, subject TEXT REFERENCES accounts (subject))")
    (execute! connection "INSERT INTO later VALUES ('1', ?)" +store-subject+)
    (let ((before (finalization-database path connection)))
      (fail (finalization! connection) 'database-constraint-violation)
      (is equalp before (finalization-database path connection)))))

(define-test a-second-finalization-finds-the-first-and-changes-nothing
  ;; A process that dies after the commit: everything is asked again from the start, on a new connection.
  ;; WATCHED: the lease left on the completed operation
  (with-database (path)
    (with-connection (connection path)
      (finalization-arrange! connection)
      (is eq :completed (finalization! connection)))
    (with-connection (connection path)
      (let ((before (finalization-database path connection)))
        (is eq :stale-lease (finalization! connection :event-id (invariant-uuid 9)))
        (is equal '() (recover-deletions! connection (deletion-test-policy) :build +deletion-build+
                                                                            :generation "generation-2"
                                                                            :now (+ 400000 +store-now+)))
        (is eq nil (with-write-transaction (connection)
                     (claim-deletion! connection (deletion-test-policy)
                                      :build +deletion-build+ :token "t" :generation "generation-2"
                                      :now (+ 400000 +store-now+) :claims-open? (constantly t))))
        (is equalp before (finalization-database path connection))))))

;;; What keeps failing

(define-test a-finalization-that-fails-too-often-blocks-and-a-resumption-completes-it
  ;; ADR 0012 AC 26; ADR 0014 AC 24. Each participant has failures of its own and has confirmed.
  ;; WATCHED: the failure charged to a participant
  (with-finalization (path connection :participants '(("archives" "acknowledged" 1 1)
                                                      ("reader" "acknowledged" 1 1)))
    (let ((policy (deletion-test-policy :limit 2))
          (participants (deletion-participant-rows connection)))
      (flet ((fail-it! (now)
               (fail (finalization! connection :event-id (invariant-uuid 300) :now now)
                   'database-constraint-violation)
               (with-write-transaction (connection)
                 (fail-deletion! connection policy :operation +deletion-id+ :build +deletion-build+
                                                   :reason "finalization_failed"
                                                   :token +deletion-token+ :now now)))
             (claim! (now)
               (with-write-transaction (connection)
                 (claim-deletion! connection policy :build +deletion-build+ :token +deletion-token+
                                                    :generation "generation-1" :now now
                                                    :claims-open? (constantly t)))))
        (is eq :retry (fail-it! +store-now+))
        (is equal (list "retry" 1 1 0 (+ 60000 +store-now+) "finalization_failed" nil nil)
            (deletion-row connection))
        (is equal +deletion-id+ (claim! (+ 60000 +store-now+)))
        (is eq :blocked (fail-it! (+ 60001 +store-now+)))
        ;; what an administrator reads: the state and the reason. Nobody has got in again
        (is equal (list "blocked" 2 2 0 nil "finalization_failed" nil nil) (deletion-row connection))
        (is equal participants (deletion-participant-rows connection))
        (is eq :deletion-pending (konbini.service.koseki:account-state
                                  (find-account connection +store-subject+)))
        (is eq :resumed
            (with-write-transaction (connection)
              (resume-deletion! connection :operation +deletion-id+ :actor +finalization-ada+
                                           :event-id (invariant-uuid 310)
                                           :request-id +store-request-id+ :now (+ 60002 +store-now+))))
        (is equal +deletion-id+ (claim! (+ 60002 +store-now+)))
        (is eq :completed (finalization! connection :now (+ 60003 +store-now+)))
        (is equal (list "completed" 3 0 0 nil nil nil (+ 60003 +store-now+))
            (deletion-row connection))))))

;;; Nothing of the person is left

(defun finalization-canaries ()
  "The names, the hash, the label and each stored verifier of Hana, and the secret that they are of."
  (append (list (make-canary "login-name" +finalization-login-name+)
                (make-canary "display-name" +finalization-display-name+)
                (make-canary "password-hash" +finalization-hash+)
                (make-canary "token-label" +finalization-label+))
          (remove "password" (koseki-canaries) :key #'canary-name :test-not #'string=)))

(defun finalization-part (verifier)
  "The longest run of VERIFIER without the two octets that no canary may have."
  (reduce (lambda (one other) (if (< (length one) (length other)) other one))
          (serapeum:split-sequence-if (lambda (octet) (member octet '(34 92))) verifier)))

(defun finalization-verifiers (connection)
  "A canary for each verifier that is stored for Hana."
  (alexandria:mappend
   (lambda (table)
     (mapcar (lambda (row)
               (make-canary (format nil "verifier of ~A" table) (finalization-part (first row))))
             (query-rows connection (format nil "SELECT verifier FROM ~A WHERE subject = ?" table)
                         +store-subject+)))
   '("sessions" "api_tokens" "password_setup_tokens")))

(define-test nothing-of-a-deleted-person-is-in-a-table-or-in-the-file
  ;; ADR 0012 AC 49: the names, the hash, every verifier and the stored answer of the creation, in every
  ;; column, in the file's freed pages and in its log. The library's SQLite overwrites what it frees
  ;; (SECURE_DELETE). Until a checkpoint the log still has the pages as they were.
  ;; WATCHED: the records about the person kept
  (with-database (path)
    (let ((search nil))
      (with-connection (connection path)
        (finalization-arrange! connection)
        (setf search (make-canary-search (append (finalization-verifiers connection)
                                                 (finalization-canaries)))))
      ;; the search finds them: two names, the hash, the label, in tables and in the file
      (let ((found (remove-duplicates (mapcar #'second (search-database search path)) :test #'string=)))
        (is equal '()
            (set-difference '("login-name" "display-name" "password-hash" "token-label"
                              "verifier of sessions" "verifier of api_tokens"
                              "verifier of password_setup_tokens")
                            found :test #'string=)))
      (with-connection (connection path)
        (is eq :completed (finalization! connection)))
      ;; the last connection to close has moved the log into the file
      (false (store-log-held? path))
      (is equal '() (search-database search path)))))

(define-test the-pinned-sqlite-overwrites-what-it-frees
  ;; What the test above rests on, by the option that the library was built with: Konbini sets no pragma.
  (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
    (sqlite:with-open-database (database ":memory:")
      (is eql 1 (sqlite:execute-single database "SELECT sqlite_compileoption_used('SECURE_DELETE')")))))

;;; The name is free, and the new holder is somebody else

(defun finalization-provision! (connection number)
  "An account with Hana's login name and the subject NUMBER."
  (provision-account! connection :subject (invariant-uuid number)
                                 :login-name +finalization-login-name+ :display-name "Someone"
                                 :permissions '() :phc nil :event-id (invariant-uuid (1+ number))
                                 :now (+ 9 +store-now+)))

(define-test a-login-name-is-free-from-the-finalization-on-and-its-new-holder-is-nobody-known
  ;; ADR 0012 AC 50. WATCHED: the account's row left
  (with-finalization (path connection)
    (is eq :login-name-conflict (finalization-provision! connection 400))
    (finalization! connection)
    (is eq :created (finalization-provision! connection 400))
    (let ((new (invariant-uuid 400)))
      (is eq nil (find-tombstone connection new))
      (is eq nil (find-subject-deletion connection new))
      (is equal '(:account-provisioned)
          (mapcar #'audit-event-kind (list-audit-events connection :subject new :limit 9)))
      (is equal (list new "Someone" '() :active 1)
          (let ((account (find-account connection new)))
            (list (konbini.service.koseki:account-subject account)
                  (konbini.service.koseki:account-display-name account)
                  (konbini.service.koseki:account-permissions account)
                  (konbini.service.koseki:account-state account)
                  (konbini.service.koseki:account-revision account))))
      (is eq nil (candidate-phc (find-sign-in-candidate connection +finalization-login-name+)))
      (is = 0 (query-value connection "SELECT count(*) FROM sessions WHERE subject = ?" new))
      (is = 0 (query-value connection "SELECT count(*) FROM api_tokens WHERE subject = ?" new))
      (is equal (list +store-subject+) (mapcar #'first (deletion-table connection "tombstones"))))))

;;; Races

(defun finalization-beside (path connection function)
  "What FUNCTION, of a connection of its own to PATH, answers in another thread that comes to its write
transaction while the finalization on CONNECTION has written everything and has not committed."
  (let ((arrived (sb-thread:make-semaphore))
        (thread nil))
    (with-write-transaction (connection)
      (is eq :completed
          (finalize-deletion! connection (deletion-test-policy)
                              :operation +deletion-id+ :build +deletion-build+ :token +deletion-token+
                              :event-id +store-event-id+ :now (1+ +store-now+)))
      ;; this transaction is open by now, so only the other thread meets the barrier
      (sb-int:encapsulate 'konbini.lib.sqlite:call-with-write-transaction 'finalization-barrier
                          (lambda (next &rest arguments)
                            (sb-thread:signal-semaphore arrived)
                            (apply next arguments)))
      (unwind-protect
           (progn (setf thread (fake-argon2-spawn
                                (lambda ()
                                  (with-connection (other path) (funcall function other)))))
                  (true (fake-argon2-reached? arrived)))
        (sb-int:unencapsulate 'konbini.lib.sqlite:call-with-write-transaction 'finalization-barrier)))
    (fake-argon2-finish thread)))

(define-test a-login-name-taken-while-its-deletion-finalizes-is-free-only-after-the-commit
  ;; The model: "Name is claimed until KAC-08; reuse gets a new subject". The other order is the test of
  ;; the free name. No defect was planted: the claim is
  ;; PROVISION-ACCOUNT!'s, whose own tests hold it
  (with-finalization (path connection)
    (is equal '(:created)
        (finalization-beside path connection (lambda (other) (finalization-provision! other 400))))
    (is equal (list (list (invariant-uuid 400)))
        (query-rows connection "SELECT subject FROM accounts WHERE login_name = ?"
                    +finalization-login-name+))))

(define-test no-finalization-beside-a-demotion-leaves-nobody-to-administer
  ;; ADR 0014, "Last administrator". Hana's account has waited for its deletion and is not counted, though
  ;; its rows of admin and of a password are still there. So Ada is the last, before, during and after.
  ;; WATCHED: an account that waits for its deletion counted
  (flet ((demote! (connection)
           (with-write-transaction (connection)
             (values (replace-account! connection
                                       :subject +finalization-ada+ :changes '(:permissions ())
                                       :current? (constantly t) :actor +finalization-ada+
                                       :event-id (invariant-uuid 400) :request-id +store-request-id+
                                       :now +store-now+)))))
    (with-finalization (path connection)
      (is eq :last-admin (demote! connection))
      (is equal '(:last-admin) (finalization-beside path connection #'demote!))
      (is eq :last-admin (demote! connection))
      (is eq :present (active-administrator-check connection)))))

(define-test an-instance-whose-accounts-are-all-deleted-has-no-administrator-and-says-so
  ;; ADR 0014, "First administrator": "deleted included". WATCHED: no tombstone written
  (with-deletion-database (connection)
    (deletion-add! connection :participants '())
    (deletion-lease! connection)
    (is eq :completed (finalization! connection :build '()))
    (is equal '() (deletion-table connection "accounts"))
    (is eq :no-active-admin (active-administrator-check connection))))

;;; The arguments

(define-test a-finalization-refuses-what-is-wrong-before-it-writes-and-shows-none-of-it
  ;; The token is a secret. WATCHED: the event's identifier judged by APPEND-AUDIT-EVENT!
  ;; alone; the write transaction not asked for
  (with-finalization (path connection)
    (let ((before (finalization-database path connection)))
      (redaction-each
        (finalize-deletion! connection (deletion-test-policy)
                            :operation +deletion-id+ :build +deletion-build+ :token +deletion-token+
                            :event-id +store-event-id+ :now 1)
        (finalize-deletion! m (deletion-test-policy))
        (with-write-transaction (connection)
          (finalize-deletion! connection m :operation +deletion-id+ :build +deletion-build+
                                           :token +deletion-token+ :event-id +store-event-id+ :now 1))
        (finalization! connection :operation m)
        (finalization! connection :build m)
        (finalization! connection :token w)
        (finalization! connection :event-id m)
        (finalization! connection :now m))
      ;; also where nothing would be written
      (true (replacement-silent-type-error?
             (lambda () (finalization! connection :token "another" :event-id "x"))))
      (is equalp before (finalization-database path connection)))))
