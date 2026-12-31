(in-package #:konbini.lib.sqlite.tests)

;;;; The runner (ADR 0005 acceptance criteria 1, 2, 3, 5 second sentence, 22).

(defun migration-ids (registry)
  (mapcar #'migration-id (registry-migrations registry)))

(defun resolved-path (directory name)
  "The path of NAME in DIRECTORY with the directory resolved, as /proc shows it."
  (concatenate 'string (resolved-directory-name directory) name))

(defun migrate-outcome (path registry &rest keys)
  "What MIGRATE-DATABASE! gives for PATH, or the condition it signals."
  (handler-case (apply #'migrate-at! path registry keys)
    (database-error (condition) condition)))

;;; Acceptance criterion 1

(define-test a-fresh-path-is-created-and-migrated-and-a-second-run-changes-nothing
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db"))
          (registry (fixture-registry 3)))
      (false (probe-file path))
      (is equal (migration-ids registry) (migrate-at! path registry))
      (is equal (mapcar (lambda (migration)
                          (list (migration-id migration) (migration-digest migration)
                                *stamp* *revision*))
                        (registry-migrations registry))
          (history-of path))
      (is equal '("schema_migrations" "t1" "t2" "t3") (table-names-of path))
      (let ((schema (schema-of path))
            (history (history-of path)))
        (is equal '() (migrate-at! path registry :stamp "2030-01-01T00:00:00Z" :revision "other"))
        (is equal schema (schema-of path))
        (is equal history (history-of path))))))

(define-test the-history-table-has-the-documented-columns
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (fixture-registry 1))))
      (is equal '("id" "checksum" "applied_at" "application_revision")
          (mapcar #'second (raw-rows path "PRAGMA table_info(schema_migrations)")))
      (is equal '(1 0 0 0) (mapcar #'sixth (raw-rows path "PRAGMA table_info(schema_migrations)")))
      (is equal '(0 1 1 1) (mapcar #'fourth (raw-rows path "PRAGMA table_info(schema_migrations)"))
          "the three data columns are NOT NULL"))))

(define-test an-empty-registry-creates-the-history-table-and-applies-nothing
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      (is equal '() (migrate-at! path (registry-of)))
      (is equal '("schema_migrations") (table-names-of path))
      (is equal '() (history-of path)))))

(define-test the-clock-is-asked-for-each-migration-and-its-value-is-stored
  (with-temporary-directory (directory)
    (let* ((path (database-path-in directory "app.db"))
           (stamps (list "2026-01-01T00:00:01Z" "2026-01-01T00:00:02Z"))
           (calls 0))
      (migrate-database! (acquire-database-lock! path) (fixture-registry 2)
                         (lambda ()
                           (prog1 (nth calls stamps) (incf calls)))
                         "rev-9")
      (is = 2 calls)
      (is equal stamps (mapcar #'third (history-of path)))
      (is equal '("rev-9" "rev-9") (mapcar #'fourth (history-of path))))))

(define-test a-clock-that-answers-a-non-string-is-a-type-error-and-leaves-nothing
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      (fail (migrate-database! (acquire-database-lock! path) (fixture-registry 2)
                               (lambda () 42) "rev")
          'type-error)
      (is equal '("schema_migrations") (table-names-of path))
      (is equal '() (open-descriptors-of (resolved-path directory "app.db"))))))

(define-test the-arguments-of-migrate-database-are-checked
  (with-temporary-directory (directory)
    (let ((lock (acquire-database-lock! (database-path-in directory "app.db")))
          (registry (fixture-registry 1))
          (clock (lambda () *stamp*)))
      (fail (migrate-database! "app.db" registry clock "r") 'type-error)
      (fail (migrate-database! lock '() clock "r") 'type-error)
      (fail (migrate-database! lock registry "now" "r") 'type-error)
      (fail (migrate-database! lock registry clock 'rev) 'type-error)
      (false (probe-file (database-path-in directory "app.db"))))))

;;; Acceptance criterion 2

(defun raw-rows-if-table (path)
  "Every row of schema_migrations in insertion order, whatever its columns,
or NIL when there is no such table."
  (and (member "schema_migrations" (table-names-of path) :test #'string=)
       (raw-rows path "SELECT * FROM schema_migrations ORDER BY rowid")))

(defun check-refused-before-ddl (path registry reason id)
  "Assert that migrating PATH to REGISTRY signals the mismatch REASON at ID
and leaves sqlite_schema and the history as they were."
  (let ((schema (schema-of path))
        (history (raw-rows-if-table path))
        (condition (runner-mismatch-of path registry)))
    (true condition "a mismatch was signalled")
    (when condition
      (is eq reason (migration-history-mismatch-reason condition))
      (is equal id (migration-history-mismatch-id condition))
      (is string= path (database-error-path condition))
      (true (check-clean-report-text condition)))
    (is equal schema (schema-of path) "no DDL ran")
    (is equal history (raw-rows-if-table path))))

(define-test an-applied-migration-with-other-statements-is-refused-before-ddl
  (with-temporary-directory (directory)
    (let* ((path (migrated-path directory (fixture-registry 3)))
           (changed (registry-of (fixture-migration "0001-m1" "CREATE TABLE other (y)")
                                 (fixture-migration "0002-m2" "CREATE TABLE t2 (x)")
                                 (fixture-migration "0003-m3" "CREATE TABLE t3 (x)")
                                 (fixture-migration "0004-m4" "CREATE TABLE t4 (x)"))))
      (check-refused-before-ddl path changed :checksum "0001-m1"))))

(define-test a-history-row-with-a-wrong-checksum-is-refused-before-ddl
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (fixture-registry 3))))
      (raw-run! path "UPDATE schema_migrations SET checksum = 'abc' WHERE id = '0002-m2'")
      (check-refused-before-ddl path (fixture-registry 4) :checksum "0002-m2"))))

(define-test an-unknown-id-in-the-database-is-refused-before-ddl
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (fixture-registry 3))))
      (raw-run! path "INSERT INTO schema_migrations VALUES ('0009-zzz', 'x', 'y', 'z')")
      (check-refused-before-ddl path (fixture-registry 4) :unknown-id "0009-zzz"))))

(define-test a-gap-in-the-history-is-refused-before-ddl
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (fixture-registry 3))))
      (raw-run! path "DELETE FROM schema_migrations WHERE id = '0002-m2'")
      (check-refused-before-ddl path (fixture-registry 4) :gap "0002-m2"))))

(define-test an-out-of-order-history-is-refused-before-ddl
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (fixture-registry 2))))
      (raw-run! path
                "UPDATE schema_migrations SET id = 'tmp' WHERE id = '0001-m1'"
                "UPDATE schema_migrations SET id = '0001-m1' WHERE id = '0002-m2'"
                "UPDATE schema_migrations SET id = '0002-m2' WHERE id = 'tmp'")
      (check-refused-before-ddl path (fixture-registry 3) :out-of-order "0002-m2"))))

(define-test tables-without-a-history-are-refused-and-nothing-is-stamped
  (with-temporary-directory (directory)
    (let ((path (make-database directory "app.db" '("CREATE TABLE stranger (x)"))))
      (check-refused-before-ddl path (fixture-registry 2) :no-history nil)
      (is equal '("stranger") (table-names-of path)))))

(define-test a-history-table-of-the-wrong-shape-is-refused-as-malformed
  (with-temporary-directory (directory)
    (let ((path (make-database directory "app.db"
                               '("CREATE TABLE schema_migrations (id TEXT PRIMARY KEY, note TEXT)"))))
      (check-refused-before-ddl path (fixture-registry 2) :malformed nil))))

(define-test a-history-with-a-null-checksum-is-malformed-and-refused
  (with-temporary-directory (directory)
    (let ((path (make-database
                 directory "app.db"
                 '("CREATE TABLE schema_migrations (id TEXT PRIMARY KEY, checksum, applied_at TEXT NOT NULL, application_revision TEXT NOT NULL)"
                   "INSERT INTO schema_migrations VALUES ('0001-m1', NULL, 'a', 'b')"))))
      (check-refused-before-ddl path (fixture-registry 2) :malformed "0001-m1"))))

;;; Acceptance criterion 3

(defun failing-registry ()
  "Three migrations; the second creates a table and then inserts into a
table that does not exist."
  (registry-of (fixture-migration "0001-m1" "CREATE TABLE t1 (x)")
               (fixture-migration "0002-m2" "CREATE TABLE t2 (x)"
                                  "INSERT INTO missing VALUES (1)")
               (fixture-migration "0003-m3" "CREATE TABLE t3 (x)")))

(defun check-failed-at (condition id index cause)
  (true (typep condition 'migration-failed) "the migration failed")
  (when (typep condition 'migration-failed)
    (is string= id (migration-failed-id condition))
    (is equal index (migration-failed-statement-index condition))
    (is eq cause (migration-failed-cause condition))
    (true (check-clean-report-text condition))))

(define-test a-failing-statement-rolls-its-migration-back-and-keeps-the-earlier-ones
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      (check-failed-at (migrate-outcome path (failing-registry))
                       "0002-m2" 1 'database-statement-failed)
      (is equal '("schema_migrations" "t1") (table-names-of path))
      (is equal '("0001-m1") (mapcar #'first (history-of path)))
      (is equal '() (open-descriptors-of (resolved-path directory "app.db")))
      ;; A restart resumes only at the last committed migration.
      (check-failed-at (migrate-outcome path (failing-registry))
                       "0002-m2" 1 'database-statement-failed)
      (is equal '("schema_migrations" "t1") (table-names-of path))
      (is equal '("0001-m1") (mapcar #'first (history-of path)))
      (is equal '() (migrate-at! path (registry-of (first (registry-migrations (failing-registry))))))
      (is equal '("0001-m1") (mapcar #'first (history-of path))))))

(define-test the-first-statement-failing-is-index-zero
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      (check-failed-at (migrate-outcome path (registry-of (fixture-migration "0001-a" "CREATE TABLE a (")))
                       "0001-a" 0 'database-statement-failed)
      (is equal '("schema_migrations") (table-names-of path)))))

(define-test a-string-with-two-sql-statements-fails-its-migration-and-runs-neither
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      (check-failed-at (migrate-outcome
                        path (registry-of (fixture-migration "0001-a" "CREATE TABLE a (x); CREATE TABLE b (x)")))
                       "0001-a" 0 'database-statement-failed)
      (is equal '("schema_migrations") (table-names-of path))
      (is equal '() (history-of path)))))

(define-test a-statement-of-transaction-control-fails-its-migration
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      (check-failed-at (migrate-outcome
                        path (registry-of (fixture-migration "0001-a" "CREATE TABLE a (x)" "COMMIT")))
                       "0001-a" 1 'connection-misuse)
      (is equal '("schema_migrations") (table-names-of path)))))

(define-test a-constraint-violation-in-a-statement-is-named-as-the-cause
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      (check-failed-at (migrate-outcome
                        path (registry-of (fixture-migration "0001-a" "CREATE TABLE a (x NOT NULL)"
                                                             "INSERT INTO a VALUES (NULL)")))
                       "0001-a" 1 'database-constraint-violation))))

(define-test a-failing-history-row-has-no-statement-index-and-rolls-the-statements-back
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      ;; The statement writes the very row the runner then writes.
      (check-failed-at (migrate-outcome
                        path (registry-of
                              (fixture-migration "0001-a" "CREATE TABLE a (x)")
                              (fixture-migration
                               "0002-b" "CREATE TABLE b (x)"
                               "INSERT INTO schema_migrations VALUES ('0002-b', 'x', 'y', 'z')")))
                       "0002-b" nil 'database-constraint-violation)
      (is equal '("a" "schema_migrations") (table-names-of path))
      (is equal '("0001-a") (mapcar #'first (history-of path))))))

(define-test a-statement-that-drops-the-history-table-fails-on-the-history-row
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      (check-failed-at (migrate-outcome
                        path (registry-of (fixture-migration "0001-a" "CREATE TABLE a (x)"
                                                             "DROP TABLE schema_migrations")))
                       "0001-a" nil 'database-statement-failed)
      (is equal '("schema_migrations") (table-names-of path)))))

;;; Acceptance criterion 5, second sentence

(define-test a-writer-outside-the-library-makes-the-run-migration-locked
  (with-temporary-directory (directory)
    (let* ((path (migrated-path directory (fixture-registry 1)))
           (schema (schema-of path))
           (history (history-of path))
           (holder (raw-connect path)))
      (unwind-protect
           (progn
             (sqlite:execute-non-query holder "BEGIN IMMEDIATE")
             (multiple-value-bind (outcome milliseconds)
                 (call-timed (lambda () (migrate-outcome path (fixture-registry 3))))
               (true (typep outcome 'migration-locked) "migration-locked")
               (false (typep outcome 'database-busy))
               (true (<= 4000 milliseconds 8000) "it waited about the busy timeout: ~D ms" milliseconds)
               (when (typep outcome 'migration-locked)
                 (is string= path (database-error-path outcome))))
             (sqlite:execute-non-query holder "ROLLBACK")
             (is equal schema (schema-of path))
             (is equal history (history-of path))
             (sqlite:execute-non-query holder "BEGIN IMMEDIATE")
             (sqlite:execute-non-query holder "COMMIT")
             (is equal '("0002-m2" "0003-m3") (migrate-at! path (fixture-registry 3))))
        (sqlite:disconnect holder)))))

;;; Acceptance criterion 22

(define-test a-database-newer-than-the-registry-is-refused-as-unknown
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (fixture-registry 3))))
      (check-refused-before-ddl path (fixture-registry 2) :unknown-id "0003-m3"))))

(define-test a-database-behind-the-registry-is-pending
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (fixture-registry 2))))
      (with-connection (connection path :verifier)
        (multiple-value-bind (state pending) (database-history-state connection (fixture-registry 3))
          (is eq :pending state)
          (is equal '("0003-m3") (mapcar #'migration-id pending)))))))

(define-test the-history-state-names-each-state
  (with-temporary-directory (directory)
    (let ((registry (fixture-registry 2)))
      ;; :fresh
      (with-connection (connection (make-database directory "fresh.db") :verifier)
        (multiple-value-bind (state pending) (database-history-state connection registry)
          (is eq :fresh state)
          (is equal (migration-ids registry) (mapcar #'migration-id pending))))
      ;; :current
      (with-connection (connection (migrated-path directory registry "current.db") :verifier)
        (multiple-value-bind (state pending) (database-history-state connection registry)
          (is eq :current state)
          (is equal '() pending)))
      ;; :pending
      (with-connection (connection (migrated-path directory (fixture-registry 1) "pending.db") :verifier)
        (is eq :pending (database-history-state connection registry)))
      ;; an empty history table is pending, too
      (with-connection (connection (migrated-path directory (registry-of) "empty.db") :verifier)
        (is eq :pending (database-history-state connection registry))))))

(define-test the-history-state-signals-with-the-path-of-the-connection
  (with-temporary-directory (directory)
    (let ((registry (fixture-registry 2)))
      (let ((path (make-database directory "none.db" '("CREATE TABLE stranger (x)"))))
        (with-connection (connection path :verifier)
          (let ((condition (condition-of (lambda () (database-history-state connection registry)))))
            (is eq 'migration-history-mismatch (type-of condition))
            (is eq :no-history (migration-history-mismatch-reason condition))
            (is string= path (database-error-path condition)))))
      (let ((path (make-database directory "bad.db"
                                 '("CREATE TABLE schema_migrations (id, checksum)"))))
        (with-connection (connection path :verifier)
          (let ((condition (condition-of (lambda () (database-history-state connection registry)))))
            (is eq 'migration-history-mismatch (type-of condition))
            (is eq :malformed (migration-history-mismatch-reason condition))
            (is string= path (database-error-path condition))))))))

(define-test the-history-state-writes-nothing-and-leaves-no-transaction
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (fixture-registry 2))))
      (let ((schema (schema-of path)) (history (history-of path)))
        (with-connection (connection path :verifier)
          (database-history-state connection (fixture-registry 3))
          (false (connection-in-transaction? connection))
          (is = 0 (connection-busy-statement-count connection)))
        (is equal schema (schema-of path))
        (is equal history (history-of path))))))

(define-test the-history-state-reads-in-insertion-order-not-id-order
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (fixture-registry 2))))
      (raw-run! path
                "UPDATE schema_migrations SET id = 'tmp' WHERE id = '0001-m1'"
                "UPDATE schema_migrations SET id = '0001-m1' WHERE id = '0002-m2'"
                "UPDATE schema_migrations SET id = '0002-m2' WHERE id = 'tmp'")
      (with-connection (connection path :verifier)
        (is eq :out-of-order
            (migration-history-mismatch-reason
             (condition-of (lambda () (database-history-state connection (fixture-registry 2))))))))))

(define-test the-connection-is-closed-after-success-and-after-every-failure
  (with-temporary-directory (directory)
    (let ((resolved (resolved-path directory "app.db"))
          (path (database-path-in directory "app.db")))
      ;; success
      (migrate-at! path (fixture-registry 1))
      (is equal '() (open-descriptors-of resolved))
      ;; mismatch
      (raw-run! path "UPDATE schema_migrations SET checksum = 'abc'")
      (true (typep (migrate-outcome path (fixture-registry 2)) 'migration-history-mismatch))
      (is equal '() (open-descriptors-of resolved))
      ;; a failing migration in a database of its own
      (let ((other (database-path-in directory "other.db")))
        (true (typep (migrate-outcome other (failing-registry)) 'migration-failed))
        (is equal '() (open-descriptors-of (resolved-path directory "other.db"))))
      (is equal '() (open-descriptors-of resolved)))))

(define-test a-condition-of-the-runner-holds-no-sql-text
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      (let ((condition (migrate-outcome path (registry-of (fixture-migration "0001-a" "CREATE TABLE secret_table_name ("
                                                                           )))))
        (true (typep condition 'migration-failed))
        (false (text-contains? "secret_table_name" (report-of condition)))
        (false (text-contains? "syntax" (report-of condition)))
        (true (check-clean-report-text condition))))))

(define-test migrating-a-foreign-rollback-journal-database-changes-no-octet-of-it
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "foreign.db")))
      (make-delete-mode-database path)
      (let ((before (read-octets path))
            (condition (migrate-outcome path (fixture-registry 2))))
        (true (typep condition 'database-setting-rejected))
        (when (typep condition 'database-setting-rejected)
          (is eq :journal-mode (database-setting-rejected-setting condition)))
        (true (equalp before (read-octets path)) "the file was not rewritten")
        (is equal '(1 1) (list (aref (read-octets path) 18) (aref (read-octets path) 19)))
        (is equal '() (open-descriptors-of (resolved-path directory "foreign.db")))))))

;;; Other schema objects, not only other tables

(defparameter *history-table-sql*
  "CREATE TABLE schema_migrations (id TEXT PRIMARY KEY, checksum TEXT NOT NULL, applied_at TEXT NOT NULL, application_revision TEXT NOT NULL)"
  "The history table of the runner, as a foreign file may hold it.")

(define-test other-tables-with-an-empty-well-shaped-history-are-refused
  (with-temporary-directory (directory)
    (let* ((path (make-database directory "app.db"
                                (list "CREATE TABLE customers (id INTEGER PRIMARY KEY)"
                                      *history-table-sql*)))
           (schema (schema-of path)))
      (check-refused-before-ddl path (fixture-registry 2) :no-history nil)
      (is equal schema (schema-of path))
      (is equal '() (history-of path))
      (with-connection (connection path :verifier)
        (is eq :no-history
            (migration-history-mismatch-reason
             (condition-of (lambda () (database-history-state connection (fixture-registry 2)))))))
      (is eq :no-history (verification-report-history (verify-database path (fixture-registry 2)))))))

(define-test every-kind-of-other-schema-object-counts
  (dolist (statements
           '(("CREATE VIEW v AS SELECT 1 AS x")
             ("CREATE TABLE a (x)" "CREATE INDEX a_x ON a (x)")
             ("CREATE TABLE a (x)" "CREATE TRIGGER a_t AFTER INSERT ON a BEGIN SELECT 1; END")))
    (with-temporary-directory (directory)
      (let* ((path (make-database directory "app.db" statements))
             (schema (schema-of path)))
        (check-refused-before-ddl path (fixture-registry 2) :no-history nil)
        (is equal schema (schema-of path) "~A" statements)))
    (with-temporary-directory (directory)
      (let* ((path (make-database directory "app.db" (append statements (list *history-table-sql*))))
             (schema (schema-of path)))
        (check-refused-before-ddl path (fixture-registry 2) :no-history nil)
        (is equal schema (schema-of path) "~A with an empty history" statements)))))

(define-test an-index-on-the-history-table-is-another-object
  (with-temporary-directory (directory)
    (let ((path (make-database directory "app.db"
                               (list *history-table-sql*
                                     "CREATE INDEX history_by_time ON schema_migrations (applied_at)"))))
      (check-refused-before-ddl path (fixture-registry 2) :no-history nil))))

(define-test the-sequence-table-of-a-migration-does-not-count
  (with-temporary-directory (directory)
    (let* ((registry (registry-of (fixture-migration
                                   "0001-seq"
                                   "CREATE TABLE seq (id INTEGER PRIMARY KEY AUTOINCREMENT, x)")))
           (path (migrated-path directory registry)))
      (is equal '("schema_migrations" "seq" "sqlite_sequence") (table-names-of path))
      (is equal '() (migrate-at! path registry))
      (with-connection (connection path :verifier)
        (is eq :current (database-history-state connection registry)))
      (is eq :current (verification-report-history (verify-database path registry))))))

(define-test a-history-table-with-no-row-and-nothing-else-is-still-pending
  (with-temporary-directory (directory)
    (let ((path (make-database directory "app.db" (list *history-table-sql*)))
          (registry (fixture-registry 2)))
      (with-connection (connection path :verifier)
        (is eq :pending (database-history-state connection registry)))
      (is equal '("0001-m1" "0002-m2") (migrate-at! path registry))
      (is equal '("0001-m1" "0002-m2") (mapcar #'first (history-of path))))))

;;; An outside writer while the migration connection opens

(define-test an-outside-exclusive-writer-while-the-connection-opens-is-migration-locked
  (with-temporary-directory (directory)
    (let* ((path (migrated-path directory (fixture-registry 1)))
           (schema (schema-of path))
           (history (history-of path))
           (holder (raw-connect path)))
      (unwind-protect
           (progn
             (sqlite:execute-non-query holder "PRAGMA locking_mode=EXCLUSIVE")
             (sqlite:execute-non-query holder "BEGIN IMMEDIATE")
             (sqlite:execute-non-query holder "INSERT INTO schema_migrations VALUES ('x', 'y', 'z', 'w')")
             (let ((outcome (migrate-outcome path (fixture-registry 3))))
               (true (typep outcome 'migration-locked) "migration-locked, not ~S" (type-of outcome))))
        (sqlite:execute-non-query holder "ROLLBACK")
        (sqlite:disconnect holder))
      (is equal schema (schema-of path))
      (is equal history (history-of path))
      (is equal '() (open-descriptors-of (resolved-path directory "app.db"))))))

;;; The shape of the history table is exact

(define-test a-history-table-with-an-extra-column-is-malformed
  (dolist (extra '(", extra TEXT"
                   ", extra TEXT GENERATED ALWAYS AS (id) VIRTUAL"
                   ", extra TEXT GENERATED ALWAYS AS (id) STORED"))
    (with-temporary-directory (directory)
      (let ((path (make-database
                   directory "app.db"
                   (list (format nil "CREATE TABLE schema_migrations (id TEXT PRIMARY KEY, checksum TEXT NOT NULL, applied_at TEXT NOT NULL, application_revision TEXT NOT NULL~A)" extra)))))
        (check-refused-before-ddl path (fixture-registry 2) :malformed nil)
        (with-connection (connection path :verifier)
          (is eq :malformed
              (migration-history-mismatch-reason
               (condition-of (lambda () (database-history-state connection (fixture-registry 2)))))
              "~A" extra))
        (is eq :malformed (verification-report-history (verify-database path (fixture-registry 2))))))))

(define-test a-history-table-without-rowid-is-malformed
  (with-temporary-directory (directory)
    (let ((path (make-database
                 directory "app.db"
                 (list (concatenate 'string *history-table-sql* " WITHOUT ROWID")))))
      (let ((schema (schema-of path))
            (condition (runner-mismatch-of path (fixture-registry 2))))
        (true (typep condition 'migration-history-mismatch))
        (when condition
          (is eq :malformed (migration-history-mismatch-reason condition)))
        (is equal schema (schema-of path)))
      (with-connection (connection path :verifier)
        (let ((condition (condition-of (lambda () (database-history-state connection (fixture-registry 2))))))
          (is eq 'migration-history-mismatch (type-of condition))
          (is eq :malformed (migration-history-mismatch-reason condition))))
      (is eq :malformed (verification-report-history (verify-database path (fixture-registry 2)))))))

;;; Round two of the adversarial review.

(defun forged-history-database (directory forging-sql)
  "A database migrated to two fixture migrations whose history is then changed
by FORGING-SQL, a statement run round the library."
  (let ((path (migrated-path directory (fixture-registry 2))))
    (raw-run! path forging-sql)
    path))

(define-test a-nul-in-a-history-id-or-checksum-is-malformed-and-not-current
  (dolist (forging '("UPDATE schema_migrations SET id = id || char(0) || 'forged' WHERE id = '0002-m2'"
                     "UPDATE schema_migrations SET checksum = checksum || char(0) || 'forged' WHERE id = '0001-m1'"))
    (with-temporary-directory (directory)
      (let* ((registry (fixture-registry 2))
             (path (forged-history-database directory forging))
             (schema (schema-of path)))
        (with-connection (connection path :verifier)
          (let ((condition (condition-of (lambda () (database-history-state connection registry)))))
            (is eq 'migration-history-mismatch (type-of condition) "~A" forging)
            (when condition
              (is eq :malformed (migration-history-mismatch-reason condition)))))
        (is eq :malformed (verification-report-history (verify-database path registry)))
        (let ((condition (runner-mismatch-of path registry)))
          (true (typep condition 'migration-history-mismatch))
          (when condition
            (is eq :malformed (migration-history-mismatch-reason condition))))
        (is equal schema (schema-of path))))))

(define-test a-view-named-schema-migrations-is-another-object-and-not-a-history
  (with-temporary-directory (directory)
    (let* ((path (make-database directory "app.db" '("CREATE VIEW schema_migrations AS SELECT 'x' AS id")))
           (schema (schema-of path)))
      (check-refused-before-ddl path (fixture-registry 2) :no-history nil)
      (is equal schema (schema-of path) "nothing was created")
      (with-connection (connection path :verifier)
        (is eq :no-history
            (migration-history-mismatch-reason
             (condition-of (lambda () (database-history-state connection (fixture-registry 2)))))))
      (is eq :no-history (verification-report-history (verify-database path (fixture-registry 2)))))))

(define-test a-virtual-table-named-schema-migrations-is-another-object-and-not-a-history
  (with-temporary-directory (directory)
    (let ((path (make-database directory "app.db")))
      (when (handler-case (progn (raw-run! path "CREATE VIRTUAL TABLE schema_migrations USING fts5(id)")
                                 t)
              (sqlite:sqlite-error () nil))
        (let ((schema (schema-of path)))
          (check-refused-before-ddl path (fixture-registry 2) :no-history nil)
          (is equal schema (schema-of path)))))))

(define-test a-temp-table-named-schema-migrations-cannot-stand-in-for-the-history
  (with-temporary-directory (directory)
    (let* ((registry (fixture-registry 2))
           (path (migrated-path directory registry)))
      (with-connection (connection path :verifier)
        ;; Build the shadow as the library's own statement: a caller cannot make one.
        (let ((konbini.lib.sqlite::*library-statement?* t))
          (execute! connection
                    "CREATE TEMP TABLE schema_migrations (id TEXT PRIMARY KEY, checksum TEXT NOT NULL, applied_at TEXT NOT NULL, application_revision TEXT NOT NULL)")
          (execute! connection "INSERT INTO temp.schema_migrations VALUES ('0001-m1', 'x', 'y', 'z')"))
        (let ((condition (condition-of (lambda () (database-history-state connection registry)))))
          (is eq 'migration-history-mismatch (type-of condition))
          (when condition
            (is eq :malformed (migration-history-mismatch-reason condition))))))))

(define-test the-statements-of-a-migration-run-as-calling-code-even-under-the-librarys-own-authority
  (with-temporary-directory (directory)
    (let* ((path (database-path-in directory "app.db"))
           (registry (registry-of (fixture-migration "0001-temp" "CREATE TEMP TABLE sneaky (n)")))
           (condition (let ((konbini.lib.sqlite::*library-statement?* t))
                        (handler-case (migrate-at! path registry)
                          (migration-failed (condition) condition)))))
      (true (typep condition 'migration-failed))
      (when condition
        (is eq 'connection-misuse (migration-failed-cause condition))
        (is eql 0 (migration-failed-statement-index condition)))
      (is equal '() (history-of-if-table path)))))

(defun history-of-if-table (path)
  (and (member "schema_migrations" (table-names-of path) :test #'string=)
       (history-of path)))

;;; An orphan log: a write-ahead log whose main file is absent (MD-LIF-110)

(cffi:defcfun ("utime" %ol-utime) :int
  (path :string) (times :pointer))

(defun ol-backdate! (path)
  "Give the file PATH the times of 2001-09-09, so that any write shows."
  (cffi:with-foreign-object (times :long 2)
    (setf (cffi:mem-aref times :long 0) 1000000000
          (cffi:mem-aref times :long 1) 1000000000)
    (is = 0 (%ol-utime path times))))

(defun ol-state (path)
  "The octets, the inode and the time of the last write of the file PATH, or NIL
when it is absent."
  (multiple-value-bind (ok device inode) (sb-unix:unix-stat path)
    (declare (ignore device))
    (and ok (list (read-octets path) inode (file-write-date path)))))

(defun ol-files-of-a-killed-writer (directory)
  "The octets of the main file, the log and its index of an items database whose
writer has the row only-in-the-log in the log alone."
  (let ((path (migrated-path (sub-directory directory "writer") (items-registry))))
    (with-connection (writer path :worker)
      (execute! writer "INSERT INTO items (label, qty) VALUES ('only-in-the-log', 1)")
      (mapcar (lambda (suffix) (read-octets (concatenate 'string path suffix)))
              '("" "-wal" "-shm")))))

(defun ol-check-refused (directory path description)
  "Check that MIGRATE-DATABASE! refuses PATH for its orphan log and that every
file of DIRECTORY stays as it was; the lock file is the only one it may add."
  (acquire-database-lock! path)
  (let ((names (directory-names directory))
        (log-file (concatenate 'string path "-wal"))
        (index-file (concatenate 'string path "-shm")))
    (dolist (file (list log-file index-file))
      (when (probe-file file) (ol-backdate! file)))
    (let* ((before (list (ol-state log-file) (ol-state index-file)))
           (condition (condition-of (lambda () (migrate-at! path (items-registry))))))
      (is eq 'database-unavailable (type-of condition) "~A" description)
      (when (typep condition 'database-unavailable)
        (is eq :orphan-log (database-unavailable-reason condition) "~A" description)
        (is equal path (database-error-path condition) "~A" description)
        (true (text-contains? path (report-of condition)) "~A: the report names the path"
              description))
      (is equal names (directory-names directory) "~A: no file came or went" description)
      (true (equalp before (list (ol-state log-file) (ol-state index-file)))
            "~A: the files are the ones that were there" description))))

(define-test migrate-refuses-an-orphan-log-and-leaves-every-file
  (with-temporary-directory (directory)
    (destructuring-bind (main log-octets index-octets) (ol-files-of-a-killed-writer directory)
      (true (plusp (length log-octets)))
      (let* ((live (sub-directory directory "live"))
             (path (database-path-in live "app.db"))
             (log-file (concatenate 'string path "-wal"))
             (index-file (concatenate 'string path "-shm")))
        (write-octets! log-file log-octets)
        (ol-check-refused live path "a log alone")
        (write-octets! index-file index-octets)
        (ol-check-refused live path "a log and its index")
        ;; What the refusal is for: with its main file back, the commit is there
        (write-octets! path main)
        (is equal '() (migrate-at! path (items-registry)))
        (is equal '("only-in-the-log") (item-labels path))))))

(define-test migrate-refuses-an-orphan-log-that-is-empty-or-a-dangling-link
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "app.db")))
      (write-octets! (concatenate 'string path "-wal") (octet-vector))
      (ol-check-refused directory path "an empty log"))
    (let* ((linked (database-path-in directory "linked.db"))
           (log-file (concatenate 'string linked "-wal")))
      (is = 0 (make-symlink! (database-path-in directory "nowhere") log-file))
      (is eq :orphan-log (reason-of (lambda () (migrate-at! linked (items-registry)))))
      (true (sb-unix:unix-lstat log-file) "the link is there")
      (false (probe-file linked)))))

(define-test migrate-still-takes-a-path-whose-files-are-no-orphan-log
  (with-temporary-directory (directory)
    (let* ((path (database-path-in directory "app.db"))
           (log-file (concatenate 'string path "-wal"))
           (index-file (concatenate 'string path "-shm")))
      ;; an index without a log holds no commit
      (write-octets! index-file (octet-vector))
      (is equal '("0001-items") (migrate-at! path (items-registry)) "an index alone")
      ;; what a preflight leaves beside a database that was closed cleanly
      (true (verification-ok? (verify-database path (items-registry))))
      (is equalp (octet-vector) (read-octets log-file))
      (true (probe-file index-file))
      (is equal '() (migrate-at! path (items-registry)) "empty companions"))))

(define-test migrate-keeps-the-commits-of-a-killed-writers-log
  (with-temporary-directory (directory)
    (destructuring-bind (main log-octets index-octets) (ol-files-of-a-killed-writer directory)
      (declare (ignore index-octets))
      (let ((path (database-path-in (sub-directory directory "live") "app.db"))
            (longer (apply #'registry-of
                           (append (registry-migrations (items-registry))
                                   (list (fixture-migration "0002-more"
                                                            "CREATE TABLE more (x)"))))))
        (write-octets! path main)
        (write-octets! (concatenate 'string path "-wal") log-octets)
        (is equal '("0002-more") (migrate-at! path longer))
        (is equal '("only-in-the-log") (item-labels path))))))

(define-test a-raw-migration-open-refuses-an-orphan-log-and-leaves-it
  ;; The rule is OPEN-CONNECTION!'s, not the runner's alone.
  (with-temporary-directory (directory)
    (let* ((log-octets (second (ol-files-of-a-killed-writer directory)))
           (live (sub-directory directory "live"))
           (path (database-path-in live "app.db"))
           (log-file (concatenate 'string path "-wal")))
      (write-octets! log-file log-octets)
      (is eq :orphan-log
          (reason-of (lambda () (close-connection! (open-connection! path :migration)))))
      (is equal '("app.db-wal") (directory-names live))
      (true (equalp log-octets (read-octets log-file)) "the log is unchanged"))))

(define-test an-orphan-log-in-a-directory-that-cannot-be-written-is-read-only
  ;; The directory is judged first: no remedy for the log works before it is mended.
  (if (running-as-root?)
      (note-root! "an-orphan-log-in-a-directory-that-cannot-be-written-is-read-only")
      (with-temporary-directory (directory)
        (let ((path (database-path-in directory "app.db"))
              (directory-path (string-right-trim "/" directory)))
          (write-octets! (concatenate 'string path "-wal") (octet-vector 1))
          (unwind-protect
               (progn
                 (is = 0 (%chmod directory-path #o555))
                 (is eq :read-only (reason-of (lambda () (open-connection! path :migration)))))
            (%chmod directory-path #o755))))))
