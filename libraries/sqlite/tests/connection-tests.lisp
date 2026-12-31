(in-package #:konbini.lib.sqlite.tests)

;;; The package's first test (the Phase 1 plan, WP6, "Starts with"; ADR 0005
;;; AC 11).

(define-test a-worker-connection-reports-synchronous-full
  (with-temporary-directory (directory)
    (let* ((path (concatenate 'string directory "first.db"))
           (bootstrap (open-connection! path :migration)))
      (close-connection! bootstrap)
      (let ((worker (open-connection! path :worker)))
        (unwind-protect
             (is = 2 (getf (connection-settings worker) :synchronous))
          (close-connection! worker))))))

;;; AC 11: every role reports the contract settings.

(define-test every-role-reports-the-contract-settings
  (with-temporary-directory (directory)
    (let ((path (make-database directory)))
      (dolist (role +connection-roles+)
        (with-connection (connection path role)
          (let ((settings (connection-settings connection)))
            (is string= "wal" (getf settings :journal-mode) "journal mode of ~A" role)
            (is = 1 (getf settings :foreign-keys) "foreign keys of ~A" role)
            (is = 5000 (getf settings :busy-timeout) "busy timeout of ~A" role)
            (is = 2 (getf settings :synchronous) "synchronous of ~A" role)
            (true (connection-open? connection))
            (is eq role (connection-role connection))
            (is string= path (connection-path connection))))))))

(define-test the-busy-timeout-constant-is-five-seconds
  (is = 5000 +busy-timeout-ms+))

(define-test the-migration-role-creates-and-sets-wal
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "new.db")))
      (with-connection (connection path :migration)
        (is string= "wal" (getf (connection-settings connection) :journal-mode)))
      (true (probe-file path)))))

;;; The file rules.

(define-test a-non-migration-role-on-an-absent-file-creates-nothing
  (dolist (role (remove :migration +connection-roles+))
    (with-temporary-directory (directory)
      (let ((path (database-path-in directory "absent.db")))
        (is eq :absent (reason-of (lambda () (open-connection! path role)))
            "role ~A" role)
        (true (directory-empty? directory) "role ~A left a file" role)))))

(define-test the-condition-for-an-absent-file-names-the-path
  (with-temporary-directory (directory)
    (let* ((path (database-path-in directory "absent.db"))
           (condition (condition-of (lambda () (open-connection! path :worker)))))
      (true (typep condition 'database-unavailable))
      (is string= path (database-error-path condition)))))

(define-test a-file-of-garbage-is-not-a-database
  (dolist (role '(:worker :migration :request :verifier))
    (with-temporary-directory (directory)
      (let ((path (database-path-in directory "garbage.db")))
        (with-open-file (stream path :direction :output)
          (write-string "this is definitely not a SQLite database file, just text, long enough"
                        stream))
        (is eq :not-a-database (reason-of (lambda () (open-connection! path role)))
            "role ~A" role)))))

(defun make-delete-mode-database (path)
  "A database at PATH whose journal mode is delete, made round the library."
  (let ((raw (sqlite:connect path)))
    (unwind-protect (progn (sqlite:execute-non-query raw "CREATE TABLE t (x)")
                           (sqlite:execute-single raw "PRAGMA journal_mode=DELETE"))
      (sqlite:disconnect raw))))

(defun raw-journal-mode (path)
  (let ((raw (sqlite:connect path)))
    (unwind-protect (sqlite:execute-single raw "PRAGMA journal_mode")
      (sqlite:disconnect raw))))

(define-test a-worker-never-sets-the-journal-mode
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "delete.db")))
      (make-delete-mode-database path)
      (let ((condition (condition-of (lambda () (open-connection! path :worker)))))
        (true (typep condition 'database-setting-rejected))
        (is eq :journal-mode (database-setting-rejected-setting condition))
        (is string= path (database-error-path condition)))
      (is string= "delete" (raw-journal-mode path)))))

(define-test the-migration-role-does-not-convert-a-foreign-database
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "delete.db")))
      (make-delete-mode-database path)
      (let ((before (read-octets path)))
        (is equal '(1 1) (list (aref before 18) (aref before 19)) "a rollback-journal file")
        (let ((condition (condition-of (lambda () (open-connection! path :migration)))))
          (true (typep condition 'database-setting-rejected))
          (when condition
            (is eq :journal-mode (database-setting-rejected-setting condition))))
        (let ((after (read-octets path)))
          (is equal '(1 1) (list (aref after 18) (aref after 19)))
          (true (equalp before after) "no octet of the file changed"))
        (is string= "delete" (raw-journal-mode path))
        (is equal '() (open-descriptors-of path))))))

(define-test the-migration-role-sets-wal-on-an-empty-existing-file
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "empty.db")))
      (write-octets! path (octet-vector))
      (is = 0 (length (read-octets path)))
      (with-connection (connection path :migration)
        (is string= "wal" (getf (connection-settings connection) :journal-mode)))
      (is string= "wal" (raw-journal-mode path)))))

(define-test the-migration-role-reads-the-mode-of-a-database-that-is-already-wal
  (with-temporary-directory (directory)
    (let ((path (make-database directory "wal.db" '("CREATE TABLE t (x)"))))
      (with-connection (connection path :migration)
        (is string= "wal" (getf (connection-settings connection) :journal-mode))))))

(defun companions-of (path)
  "Make the -wal and -shm of PATH exist, empty, as a crashed writer leaves them."
  (write-octets! (concatenate 'string path "-wal") (octet-vector))
  (write-octets! (concatenate 'string path "-shm") (octet-vector)))

(defun note-root! (name)
  "Say that the test NAME asserts nothing when run as root."
  (format t "~&NOTE: running as root; ~A asserts nothing.~%" name))

(define-test a-read-only-file-is-read-only-for-every-role
  (if (running-as-root?)
      (note-root! "a-read-only-file-is-read-only-for-every-role")
      (dolist (companions? '(nil t))
        (with-temporary-directory (directory)
          (let ((path (make-database directory)))
            (when companions? (companions-of path))
            (unwind-protect
                 (progn
                   (is = 0 (%chmod path #o444))
                   (dolist (role +connection-roles+)
                     (is eq :read-only (reason-of (lambda () (open-connection! path role)))
                         "role ~A, companions ~A" role companions?)))
              (%chmod path #o644)))))))

(define-test a-directory-that-cannot-be-written-is-read-only-for-every-role
  (if (running-as-root?)
      (note-root! "a-directory-that-cannot-be-written-is-read-only-for-every-role")
      (dolist (companions? '(nil t))
        (with-temporary-directory (directory)
          (let ((path (make-database directory))
                (directory-path (string-right-trim "/" directory)))
            (when companions? (companions-of path))
            (unwind-protect
                 (progn
                   (is = 0 (%chmod directory-path #o555))
                   (dolist (role +connection-roles+)
                     (is eq :read-only (reason-of (lambda () (open-connection! path role)))
                         "role ~A, companions ~A" role companions?)))
              (%chmod directory-path #o755)))))))

(define-test an-absent-file-in-an-unwritable-directory-is-not-created-by-migration
  (if (running-as-root?)
      (note-root! "an-absent-file-in-an-unwritable-directory-is-not-created-by-migration")
      (with-temporary-directory (directory)
        (let ((directory-path (string-right-trim "/" directory)))
          (unwind-protect
               (progn
                 (is = 0 (%chmod directory-path #o555))
                 (is eq :read-only
                     (reason-of (lambda ()
                                  (open-connection! (database-path-in directory "x.db")
                                                    :migration))))
                 (is equal '() (directory-names directory)))
            (%chmod directory-path #o755))))))

(define-test a-migration-path-in-a-directory-that-does-not-exist-is-absent
  (with-temporary-directory (directory)
    (dolist (role +connection-roles+)
      (is eq :absent
          (reason-of (lambda ()
                       (open-connection! (database-path-in directory "missing/dir/x.db") role)))
          "role ~A" role))
    (is equal '() (directory-names directory))
    (true (directory-empty? directory))))

(define-test the-path-must-be-an-absolute-string
  (fail (open-connection! ":memory:" :worker) 'type-error)
  (fail (open-connection! "relative.db" :worker) 'type-error)
  (fail (open-connection! "" :worker) 'type-error)
  (fail (open-connection! nil :worker) 'type-error)
  (with-temporary-directory (directory)
    (fail (open-connection! (database-path-in directory "x.db") :nonsense) 'type-error)
    (true (directory-empty? directory))))

(define-test a-failed-open-leaves-no-open-handle-behind
  ;; A delete-mode database is not rewritten and can be removed and opened
  ;; again as a migration immediately.
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "delete.db")))
      (make-delete-mode-database path)
      (dotimes (i 5)
        (fail (open-connection! path :worker) 'database-setting-rejected)
        (fail (open-connection! path :migration) 'database-setting-rejected))
      (is equal '() (open-descriptors-of path))
      (true (uiop:delete-file-if-exists path)))))

;;; AC 12: constraints, and ATTACH.

(define-test a-foreign-key-violation-fails-on-every-role
  (with-temporary-directory (directory)
    (let ((path (make-database directory "fk.db" *family-schema*)))
      (dolist (role +connection-roles+)
        (with-connection (connection path role)
          (let ((condition (condition-of
                            (lambda ()
                              (execute! connection "INSERT INTO child (parent_id) VALUES (?)" 99)))))
            (true (typep condition 'database-constraint-violation) "role ~A" role)
            (is string= path (database-error-path condition))
            (is = 0 (connection-busy-statement-count connection))))))))

(define-test attach-is-refused-through-execute-on-every-role
  (with-temporary-directory (directory)
    (let ((path (make-database directory)))
      (dolist (role +connection-roles+)
        (with-connection (connection path role)
          (is eq :transaction-statement
              (reason-of (lambda ()
                           (execute! connection "ATTACH DATABASE ':memory:' AS other")))
              "role ~A" role)
          (is eq :transaction-statement
              (reason-of (lambda () (query-rows connection "  attach database ':memory:' as o"))))
          (is eq :transaction-statement
              (reason-of (lambda () (execute! connection "DETACH DATABASE other")))))))))

(define-test the-attach-limit-refuses-attach-through-the-raw-handle
  (with-temporary-directory (directory)
    (let ((path (make-database directory)))
      (dolist (role +connection-roles+)
        (with-connection (connection path role)
          (fail (raw-execute connection "ATTACH DATABASE ':memory:' AS other")
                'sqlite:sqlite-error)
          (is eql 0 (konbini.lib.sqlite::%sqlite3-limit
                     (konbini.lib.sqlite::%db-pointer connection) 7 -1)
              "role ~A" role))))))

;;; No condition carries SQL, a value or SQLite's text.

(define-test no-condition-report-holds-sql-a-parameter-or-a-row-value
  (with-temporary-directory (directory)
    (let ((path (make-database directory "leak.db" *items-schema*)))
      (with-connection (connection path :worker)
        (execute! connection "INSERT INTO items (label, qty) VALUES (?, ?)"
                  "marker-row-value-7731" 1)
        (execute! connection "INSERT INTO items (label) VALUES (?)"
                  "secret-parameter-4242 secret-parameter-4242")
        (let ((reports
                (list
                 (condition-of (lambda ()
                                 (execute! connection
                                           "INSERT INTO items (label, qty) VALUES (?, ?)"
                                           "marker-row-value-7731" 2)))
                 (condition-of (lambda ()
                                 (execute! connection "SELECT marker_column_9 FROM marker_table_9")))
                 (condition-of (lambda () (execute! connection "BEGIN marker_text_5")))
                 (condition-of (lambda () (query-rows connection "SELECT 1; SELECT 2")))
                 (condition-of (lambda ()
                                 (execute! connection
                                           "INSERT INTO items (label) VALUES (?)"
                                           "secret-parameter-4242 secret-parameter-4242"))))))
          (is = 5 (length (remove nil reports)))
          (dolist (condition (remove nil reports))
            (let ((report (report-of condition)))
              (dolist (forbidden '("marker-row-value-7731" "marker_column_9" "marker_table_9"
                                   "marker_text_5" "INSERT" "SELECT" "items" "secret-parameter"
                                   "UNIQUE" "no such"))
                (false (text-contains? forbidden report)
                       "report ~S holds ~S" report forbidden)))))))))

(define-test a-bound-secret-does-not-reach-the-report-of-a-failing-statement
  (with-temporary-directory (directory)
    (let ((path (make-database directory "secret.db" *items-schema*)))
      (with-connection (connection path :worker)
        (let ((secret "s3cr3t-token-do-not-log-9917")
              (code nil))
          (execute! connection "INSERT INTO items (id, label) VALUES (1, ?)" secret)
          (let ((condition (condition-of
                            (lambda ()
                              (execute! connection "INSERT INTO items (id, label) VALUES (1, ?)"
                                        secret)))))
            (true (typep condition 'database-constraint-violation))
            (setf code (report-of condition))
            (false (text-contains? secret code))
            (false (text-contains? secret (format nil "~S" condition)))
            (false (text-contains? secret (with-output-to-string (stream)
                                            (describe condition stream))))))))))

(define-test the-statement-failed-condition-carries-a-result-code-only
  (with-temporary-directory (directory)
    (let ((path (make-database directory)))
      (with-connection (connection path :worker)
        (let ((condition (condition-of (lambda () (execute! connection "NOT SQL AT ALL")))))
          (true (typep condition 'database-statement-failed))
          (is eq :error (database-statement-failed-code condition))
          (true (keywordp (database-statement-failed-code condition))))))))

;;; Statements.

(define-test every-parameter-type-round-trips
  (with-temporary-directory (directory)
    (let ((path (make-database directory "types.db"
                               '("CREATE TABLE v (i INTEGER, s TEXT, d REAL, b BLOB, n)"))))
      (with-connection (connection path :worker)
        (let ((blob (coerce '(0 1 2 255 128) '(simple-array (unsigned-byte 8) (*))))
              (text (format nil "caf~C ~C" (code-char 233) (code-char #x4E16))))
          (execute! connection "INSERT INTO v VALUES (?, ?, ?, ?, ?)"
                    9223372036854775807 text 2.5d0 blob nil)
          (let ((row (first (query-rows connection "SELECT i, s, d, b, n FROM v"))))
            (is = 9223372036854775807 (first row))
            (is string= text (second row))
            (is = 2.5d0 (third row))
            (is equalp blob (fourth row))
            (is eq nil (fifth row))))
        (execute! connection "DELETE FROM v")
        (let ((adjustable (make-array 3 :element-type '(unsigned-byte 8) :adjustable t
                                        :fill-pointer 3 :initial-contents '(7 8 9))))
          (execute! connection "INSERT INTO v (b) VALUES (?)" adjustable)
          (is equalp #(7 8 9) (query-value connection "SELECT b FROM v")))))))

(define-test a-parameter-of-another-type-is-a-parameter-misuse-and-nothing-runs
  (with-temporary-directory (directory)
    (let ((path (make-database directory "types.db" *items-schema*)))
      (with-connection (connection path :worker)
        (dolist (bad (list 'symbol 1.5f0 t 1/2 (expt 2 63) (- (1+ (expt 2 63))) (expt 2 64)
                           (list 1) #\a #(1 2) #(300)))
          (is eq :parameter
              (reason-of (lambda ()
                           (execute! connection "INSERT INTO items (label) VALUES (?)" bad)))
              "~S" bad)
          (is = 0 (query-value connection "SELECT count(*) FROM items")))
        (is eq :parameter (reason-of (lambda () (execute! connection nil))))
        (is eq :parameter (reason-of (lambda () (query-rows connection 'select))))
        (is eq :parameter (reason-of (lambda () (query-value connection 42))))
        (fail (execute! :not-a-connection "SELECT 1") 'type-error)))))

(define-test the-edges-of-a-signed-64-bit-integer-and-the-astral-plane-are-accepted
  (with-temporary-directory (directory)
    (let ((path (make-database directory "edges.db" '("CREATE TABLE v (i INTEGER, s TEXT)")))
          (astral (string (code-char #x1F600))))
      (with-connection (connection path :worker)
        (execute! connection "INSERT INTO v VALUES (?, ?)" (- (expt 2 63)) astral)
        (execute! connection "INSERT INTO v VALUES (?, ?)" (1- (expt 2 63))
                  (string (code-char #xD7FF)))
        (execute! connection "INSERT INTO v VALUES (?, ?)" 0 (string (code-char #xE000)))
        (is equal (list astral (string (code-char #xD7FF)) (string (code-char #xE000)))
            (mapcar #'first (query-rows connection "SELECT s FROM v ORDER BY rowid")))))))

(define-test a-string-with-a-nul-or-a-surrogate-is-a-parameter-misuse-and-nothing-runs
  (with-temporary-directory (directory)
    (let ((path (make-database directory "nul.db" *items-schema*)))
      (with-connection (connection path :worker)
        (dolist (bad (list (format nil "marker-text-31~Cafter" (code-char 0))
                           (string (code-char 0))
                           (format nil "marker-text-31~Cx" (code-char #xD800))
                           (string (code-char #xDC80))
                           (string (code-char #xDFFF))))
          (let ((condition (condition-of
                            (lambda ()
                              (execute! connection "INSERT INTO items (label) VALUES (?)" bad)))))
            (true (typep condition 'connection-misuse) "~S" bad)
            (is eq :parameter (connection-misuse-reason condition))
            (false (text-contains? "marker-text-31" (report-of condition)))
            (false (text-contains? "INSERT" (report-of condition)))
            (false (text-contains? "items" (report-of condition))))
          (is eq :parameter
              (reason-of (lambda () (query-rows connection "SELECT ?" bad))))
          (is = 0 (query-value connection "SELECT count(*) FROM items"))
          (true (zerop (connection-busy-statement-count connection))))))))

(define-test a-parameter-misuse-report-holds-neither-the-value-nor-the-sql
  (with-temporary-directory (directory)
    (let ((path (make-database directory "rep.db" *items-schema*)))
      (with-connection (connection path :worker)
        (dolist (condition
                 (list (condition-of (lambda ()
                                       (execute! connection "INSERT INTO items (label, qty) VALUES (?, ?)"
                                                 "ok" 'marker-symbol-77)))
                       (condition-of (lambda ()
                                       (execute! connection "INSERT INTO items (label, qty) VALUES (?, ?)"
                                                 "ok" (expt 2 70))))
                       (condition-of (lambda () (execute! connection 'marker-sql-symbol-88)))))
          (true (typep condition 'connection-misuse))
          (dolist (forbidden '("MARKER" "marker" "INSERT" "items" "1180591620717411303424"))
            (false (text-contains? forbidden (report-of condition)) "~S" forbidden)))))))

(define-test query-rows-and-query-value-return-fresh-results
  (with-temporary-directory (directory)
    (let ((path (make-database directory "q.db" *items-schema*)))
      (with-connection (connection path :worker)
        (dotimes (index 3)
          (execute! connection "INSERT INTO items (label, qty) VALUES (?, ?)"
                    (format nil "l~D" index) index))
        (is equal '((0 "l0") (1 "l1") (2 "l2"))
            (mapcar (lambda (row) (list (second row) (first row)))
                    (query-rows connection "SELECT label, qty FROM items ORDER BY qty")))
        (is equal '() (query-rows connection "SELECT label FROM items WHERE qty > ?" 10))
        (multiple-value-bind (value found?)
            (query-value connection "SELECT label FROM items ORDER BY qty DESC")
          (is string= "l2" value)
          (true found?))
        (multiple-value-bind (value found?)
            (query-value connection "SELECT label FROM items WHERE qty > 10")
          (is eq nil value)
          (false found?))
        (multiple-value-bind (value found?) (query-value connection "SELECT NULL")
          (is eq nil value)
          (true found?))
        (is = 0 (connection-busy-statement-count connection))
        (let ((rows (query-rows connection "SELECT qty FROM items ORDER BY qty")))
          (is eq nil (eq rows (query-rows connection "SELECT qty FROM items ORDER BY qty"))))))))

(define-test execute-with-two-statements-runs-neither
  (with-temporary-directory (directory)
    (let ((path (make-database directory "multi.db" *items-schema*)))
      (with-connection (connection path :worker)
        (dolist (sql '("INSERT INTO items (label) VALUES ('a'); INSERT INTO items (label) VALUES ('b')"
                       "INSERT INTO items (label) VALUES ('a'); SELECT 1"
                       "INSERT INTO items (label) VALUES ('a');INSERT INTO items (label) VALUES ('b');"))
          (let ((condition (condition-of (lambda () (execute! connection sql)))))
            (true (typep condition 'database-statement-failed) sql)
            (is = 0 (query-value connection "SELECT count(*) FROM items") sql)
            (is = 0 (connection-busy-statement-count connection))))
        (fail (query-rows connection "SELECT 1; SELECT 2") 'database-statement-failed)
        ;; One statement, with a semicolon and whitespace after it, is one statement.
        (execute! connection (format nil "INSERT INTO items (label) VALUES ('ok');~% "))
        (is = 1 (query-value connection "SELECT count(*) FROM items"))
        ;; The connection can still close: nothing is left prepared and unfinalized.
        (close-connection! connection)
        (false (connection-open? connection))))))

(define-test transaction-statements-are-refused-in-any-spelling
  (with-temporary-directory (directory)
    (let ((path (make-database directory "tx.db" *items-schema*)))
      (with-connection (connection path :worker)
        (dolist (sql (list "BEGIN" "begin immediate" "  Begin" (format nil "~C~Cbegin" #\Tab #\Newline)
                           "COMMIT" "END" "end transaction" "ROLLBACK" "rollback to x"
                           "SAVEPOINT a" "RELEASE a" "ATTACH 'x' AS y" "DETACH y"
                           "-- note
BEGIN" "/* note */ BEGIN"))
          (is eq :transaction-statement (reason-of (lambda () (execute! connection sql))) sql)
          (is eq :transaction-statement (reason-of (lambda () (query-rows connection sql))) sql)
          (is eq :transaction-statement (reason-of (lambda () (query-value connection sql))) sql))
        (false (connection-in-transaction? connection))
        ;; Words that only start like a keyword are statements.
        (execute! connection "INSERT INTO items (label) VALUES ('beginning')")
        (is = 1 (query-value connection "SELECT count(*) FROM items WHERE label = 'beginning'"))))))

(define-test after-a-failing-statement-the-connection-still-works
  (with-temporary-directory (directory)
    (let ((path (make-database directory "fail.db" *items-schema*)))
      (with-connection (connection path :worker)
        (execute! connection "INSERT INTO items (id, label) VALUES (1, 'a')")
        (dotimes (round 3)
          (fail (execute! connection "INSERT INTO items (id, label) VALUES (1, 'a')")
                'database-constraint-violation)
          (is = 0 (connection-busy-statement-count connection))
          (fail (execute! connection "SELECT * FROM missing_table") 'database-statement-failed)
          (is = 0 (connection-busy-statement-count connection))
          (is eq :parameter
              (reason-of (lambda ()
                           (execute! connection "INSERT INTO items (id, label) VALUES (?, ?)" 'x 5))))
          (is = 0 (connection-busy-statement-count connection)))
        (is = 1 (query-value connection "SELECT count(*) FROM items"))
        (is = 1 (query-value connection "SELECT 1"))
        (false (connection-in-transaction? connection))
        ;; A write by another connection is not blocked by a statement the
        ;; failures left open.
        (with-connection (other path :worker)
          (execute! other "INSERT INTO items (id, label) VALUES (2, 'b')"))
        (is = 2 (query-value connection "SELECT count(*) FROM items"))))))

(define-test the-busy-statement-count-sees-an-open-cursor
  (with-temporary-directory (directory)
    (let ((path (make-database directory "cur.db" *items-schema*)))
      (with-connection (connection path :worker)
        (execute! connection "INSERT INTO items (label) VALUES ('a'), ('b')")
        (is = 0 (connection-busy-statement-count connection))
        (let ((statement (sqlite:prepare-statement (raw-handle connection)
                                                   "SELECT label FROM items")))
          (sqlite:step-statement statement)
          (is = 1 (connection-busy-statement-count connection))
          (sqlite:finalize-statement statement))
        (is = 0 (connection-busy-statement-count connection))))))

(define-test a-closed-connection-is-misused
  (with-temporary-directory (directory)
    (let* ((path (make-database directory))
           (connection (open-connection! path :worker)))
      (close-connection! connection)
      (close-connection! connection)
      (false (connection-open? connection))
      (is eq :closed (reason-of (lambda () (connection-in-transaction? connection))))
      (is eq :closed (reason-of (lambda () (connection-busy-statement-count connection))))
      (is eq :closed (reason-of (lambda () (execute! connection "SELECT 1"))))
      (is eq :closed (reason-of (lambda () (query-rows connection "SELECT 1"))))
      (is eq :closed (reason-of (lambda () (query-value connection "SELECT 1"))))
      (is eq :closed (reason-of (lambda () (connection-settings connection))))
      (is eq :closed (reason-of (lambda () (execute! connection "BEGIN")))))))

(define-test closing-rolls-back-a-transaction-left-open
  (with-temporary-directory (directory)
    (let ((path (make-database directory "close.db" *items-schema*)))
      (let ((connection (open-connection! path :worker)))
        (raw-execute connection "BEGIN IMMEDIATE")
        (true (connection-in-transaction? connection))
        (execute! connection "INSERT INTO items (label) VALUES ('lost')")
        (close-connection! connection))
      (with-connection (other path :worker)
        (is = 0 (query-value other "SELECT count(*) FROM items"))
        ;; and the write lock is free
        (execute! other "INSERT INTO items (label) VALUES ('kept')")))))

(define-test the-printed-connection-shows-role-and-state-only
  (with-temporary-directory (directory)
    (let* ((path (make-database directory "print.db"))
           (connection (open-connection! path :worker)))
      (let ((open-text (princ-to-string connection)))
        (true (text-contains? "worker" open-text))
        (true (text-contains? "open" open-text))
        (false (text-contains? "print.db" open-text)))
      (close-connection! connection)
      (true (text-contains? "closed" (princ-to-string connection))))))

(define-test only-a-probe-lowers-its-busy-timeout
  (with-temporary-directory (directory)
    (let ((path (make-database directory)))
      (dolist (role (remove :probe +connection-roles+))
        (with-connection (connection path role)
          (fail (set-connection-busy-timeout! connection 100) 'type-error)
          (is = 5000 (getf (connection-settings connection) :busy-timeout))))
      (with-connection (probe path :probe)
        (is eq nil (multiple-value-list (set-connection-busy-timeout! probe 100)))
        (is = 100 (getf (connection-settings probe) :busy-timeout))
        (fail (set-connection-busy-timeout! probe 0) 'type-error)
        (fail (set-connection-busy-timeout! probe 5001) 'type-error)
        (fail (set-connection-busy-timeout! probe 1.5) 'type-error)
        (set-connection-busy-timeout! probe 5000)
        (is = 5000 (getf (connection-settings probe) :busy-timeout))
        (close-connection! probe)
        (is eq :closed (reason-of (lambda () (set-connection-busy-timeout! probe 10))))))))

;;; Ownership by one thread.

(define-test a-second-thread-is-refused-while-the-first-is-inside-a-call
  (with-temporary-directory (directory)
    (let ((path (make-database directory "own.db" *items-schema*)))
      (with-connection (holder path :worker)
        (with-connection (shared path :worker)
          ;; HOLDER takes the write lock; SHARED then waits for it inside a call.
          (raw-execute holder "BEGIN IMMEDIATE")
          (let ((first (spawn (lambda ()
                                (with-write-transaction (shared)
                                  (execute! shared "INSERT INTO items (label) VALUES ('first')")
                                  :done)))))
            (true (wait-until (lambda () (konbini.lib.sqlite::connection-user shared)))
                  "the first thread never entered the connection")
            (is eq :concurrent-use (reason-of (lambda () (query-rows shared "SELECT 1"))))
            (is eq :concurrent-use (reason-of (lambda () (execute! shared "SELECT 1"))))
            (is eq :concurrent-use (reason-of (lambda () (connection-settings shared))))
            (is eq :concurrent-use (reason-of (lambda () (close-connection! shared))))
            (is eq :concurrent-use
                (reason-of (lambda () (with-read-transaction (shared) 1))))
            (raw-execute holder "COMMIT")
            (is equal '(:ok :done) (finish first)))
          (is = 1 (query-value shared "SELECT count(*) FROM items"))
          (is eq nil (konbini.lib.sqlite::connection-user shared)))))))

(define-test the-same-thread-may-reenter-a-connection
  (with-temporary-directory (directory)
    (let ((path (make-database directory "own.db" *items-schema*)))
      (with-connection (connection path :worker)
        (with-write-transaction (connection)
          (execute! connection "INSERT INTO items (label) VALUES ('x')")
          (with-read-transaction (connection)
            (is = 1 (query-value connection "SELECT count(*) FROM items"))))
        (is eq nil (konbini.lib.sqlite::connection-user connection))))))

;;; AC 13: BEGIN IMMEDIATE and the busy wait.

(define-test a-write-transaction-waits-for-a-writer-that-commits-in-time
  (with-temporary-directory (directory)
    (let ((path (make-database directory "wait.db" *items-schema*))
          (held (sb-thread:make-semaphore))
          (release (sb-thread:make-semaphore)))
      (with-connection (writer-a path :worker)
        (with-connection (writer-b path :worker)
          (let ((a (spawn (lambda ()
                            (with-write-transaction (writer-a)
                              (execute! writer-a "INSERT INTO items (label) VALUES ('from-a')")
                              (sb-thread:signal-semaphore held)
                              (wait-for release)
                              :a-done)))))
            (await held "the holder")
            (let ((b (spawn (lambda ()
                              (multiple-value-bind (result ms)
                                  (call-timed
                                   (lambda ()
                                     (with-write-transaction (writer-b)
                                       (list (query-value writer-b "SELECT count(*) FROM items")
                                             (progn (execute! writer-b
                                                              "INSERT INTO items (label) VALUES ('from-b')")
                                                    :wrote)))))
                                (list result ms))))))
              (true (wait-until (lambda () (konbini.lib.sqlite::connection-user writer-b))))
              ;; B cannot finish while A holds the lock: let it wait a while.
              (sleep 0.3)
              (sb-thread:signal-semaphore release)
              (is equal '(:ok :a-done) (finish a))
              (destructuring-bind (status (result ms)) (finish b)
                (is eq :ok status)
                (is equal '(1 :wrote) result)
                (true (>= ms 250) "B finished after ~D ms, before A released" ms)
                (true (< ms 5000)))))
          (is = 2 (query-value writer-b "SELECT count(*) FROM items")))))))

(define-test a-write-transaction-fails-with-busy-after-the-timeout
  (with-temporary-directory (directory)
    (let ((path (make-database directory "busy.db" *items-schema*)))
      (with-connection (writer-a path :worker)
        (with-connection (writer-b path :worker)
          (raw-execute writer-a "BEGIN IMMEDIATE")
          (sqlite:set-busy-timeout (raw-handle writer-b) 300)
          (let ((condition nil))
            (multiple-value-bind (result ms)
                (call-timed (lambda ()
                              (setf condition
                                    (condition-of
                                     (lambda ()
                                       (with-write-transaction (writer-b)
                                         (execute! writer-b "INSERT INTO items (label) VALUES ('b')")))))
                              t))
              (declare (ignore result))
              (true (typep condition 'database-busy))
              (is string= path (database-error-path condition))
              (true (>= ms 250) "failed after ~D ms, not after the timeout" ms)
              (true (< ms 1300) "took ~D ms" ms)))
          (false (connection-in-transaction? writer-b))
          (is = 0 (connection-busy-statement-count writer-b))
          (raw-execute writer-a "ROLLBACK")
          (with-write-transaction (writer-b)
            (execute! writer-b "INSERT INTO items (label) VALUES ('b')"))
          (is = 1 (query-value writer-b "SELECT count(*) FROM items")))))))

(define-test a-deferred-begin-that-reads-then-writes-fails-at-once-but-the-library-does-not
  (with-temporary-directory (directory)
    (let ((path (make-database directory "snap.db" *items-schema*)))
      ;; Raw handles: the failure the contract exists to prevent.
      (with-connection (reader path :worker)
        (with-connection (other path :worker)
          (raw-execute reader "BEGIN")
          (sqlite:execute-single (raw-handle reader) "SELECT count(*) FROM items")
          (with-write-transaction (other)
            (execute! other "INSERT INTO items (label) VALUES ('other')"))
          (multiple-value-bind (code ms)
              (call-timed (lambda ()
                            (handler-case
                                (progn (raw-execute reader "INSERT INTO items (label) VALUES ('mine')")
                                       :no-error)
                              (sqlite:sqlite-error (condition)
                                (sqlite:sqlite-error-code condition)))))
            (is eq :busy code)
            (true (< ms 1000) "the stale snapshot failure took ~D ms" ms))
          (raw-execute reader "ROLLBACK")))
      ;; The same sequence through the library.
      (with-connection (reader path :worker)
        (with-connection (other path :worker)
          (with-write-transaction (other)
            (execute! other "INSERT INTO items (label) VALUES ('other2')"))
          (with-write-transaction (reader)
            (let ((count (query-value reader "SELECT count(*) FROM items")))
              (execute! reader "INSERT INTO items (label) VALUES ('mine')")
              (is = 2 count)))
          (is = 3 (query-value other "SELECT count(*) FROM items")))))))

(define-test a-database-locked-at-open-is-busy-and-not-a-bad-file
  ;; A WAL database in exclusive locking mode shuts every other connection
  ;; out, even from the first read of the open: SQLITE_BUSY, which is not
  ;; SQLITE_NOTADB. The open waits the full busy timeout.
  (with-temporary-directory (directory)
    (let ((path (make-database directory "locked.db" *items-schema*)))
      (with-connection (writer path :worker)
        (raw-execute writer "PRAGMA locking_mode=EXCLUSIVE")
        (raw-execute writer "BEGIN IMMEDIATE")
        (raw-execute writer "INSERT INTO items (label) VALUES ('held')")
        (let (condition)
          (multiple-value-bind (result ms)
              (call-timed (lambda ()
                            (setf condition (condition-of (lambda () (open-connection! path :worker))))
                            t))
            (declare (ignore result))
            (true (typep condition 'database-busy))
            (true (>= ms 4500) "gave up after ~D ms" ms)
            (true (< ms 8000) "took ~D ms" ms)))
        (raw-execute writer "ROLLBACK")))))

;;; Nothing accumulates.

(defun prepared-statement-count (connection)
  "How many statements the binding keeps for CONNECTION."
  (length (sqlite::sqlite-handle-statements (raw-handle connection))))

(define-test statements-are-released-and-reused-on-every-exit-path
  (with-temporary-directory (directory)
    (let ((path (make-database directory "reuse.db" *items-schema*)))
      (with-connection (connection path :worker)
        (execute! connection "INSERT INTO items (id, label) VALUES (1, 'a')")
        (flet ((round! ()
                 (ignore-errors-for-test
                   (execute! connection "INSERT INTO items (id, label) VALUES (1, 'a')"))
                 (ignore-errors-for-test (execute! connection "SELECT * FROM missing"))
                 (query-rows connection "SELECT count(*) FROM items")))
          (round!)
          (let ((after-one (prepared-statement-count connection)))
            (dotimes (i 60) (round!))
            (is = after-one (prepared-statement-count connection))))))))

(defun open-descriptor-count ()
  (length (uiop:directory-files "/proc/self/fd/")))

(define-test a-failed-open-closes-its-handle
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "delete.db")))
      (make-delete-mode-database path)
      (let ((before (open-descriptor-count)))
        (dotimes (i 20)
          (fail (open-connection! path :worker) 'database-setting-rejected))
        (is = before (open-descriptor-count))))))

;;; The statement filter looks at the first keyword of the first real
;;; statement: whitespace, comments and semicolons come before it.

(defparameter *refused-statements*
  (list ";BEGIN" " ; ; COMMIT" "/* x */;ROLLBACK" ";;SAVEPOINT a" (format nil "-- note~%;END")
        "PRAGMA foreign_keys=OFF" "pragma synchronous=OFF" "  PRAGMA wal_checkpoint(TRUNCATE)"
        ";PRAGMA busy_timeout=1" "VACUUM" "vacuum" "/* c */ ; VACUUM")
  "Statements execute! and the query functions refuse.")

(defun refusals-of (connection sql)
  "The reasons execute!, query-rows and query-value give for SQL."
  (list (reason-of (lambda () (execute! connection sql)))
        (reason-of (lambda () (query-rows connection sql)))
        (reason-of (lambda () (query-value connection sql)))))

(define-test a-leading-semicolon-pragma-or-vacuum-is-a-transaction-statement
  (with-temporary-directory (directory)
    (let ((path (make-database directory "filter.db" *items-schema*)))
      (with-connection (connection path :worker)
        (let ((settings (connection-settings connection)))
          (dolist (sql *refused-statements*)
            (is equal '(:transaction-statement :transaction-statement :transaction-statement)
                (refusals-of connection sql) "outside a transaction: ~S" sql)
            (is equal settings (connection-settings connection) "settings after ~S" sql)
            (false (connection-in-transaction? connection))
            (with-write-transaction (connection)
              (is equal '(:transaction-statement :transaction-statement :transaction-statement)
                  (refusals-of connection sql) "inside a transaction: ~S" sql)
              (true (connection-in-transaction? connection))
              (is equal settings (connection-settings connection) "settings after ~S" sql))
            (false (connection-in-transaction? connection))))))))

(define-test a-statement-after-comments-and-semicolons-that-is-not-control-still-runs
  (with-temporary-directory (directory)
    (let ((path (make-database directory "filter2.db" *items-schema*)))
      (with-connection (connection path :worker)
        (execute! connection "/* c */ INSERT INTO items (label) VALUES ('begin')")
        (is = 1 (query-value connection "-- note
SELECT count(*) FROM items WHERE label = 'begin'"))))))

;;; Text in the database that is not UTF-8.

(defun invalid-text-database (directory name)
  "A database whose table bad holds one TEXT value of the single octet FF."
  (let ((path (make-database directory name '("CREATE TABLE bad (id INTEGER PRIMARY KEY, s TEXT)"))))
    (raw-run! path "INSERT INTO bad (s) VALUES (CAST(X'FF' AS TEXT))")
    path))

(define-test text-without-refuses-an-empty-part
  (is string= "ac" (text-without "b" "abcb"))
  ;; With no refusal the loop over an empty part never ends.
  (is eq :refused
      (handler-case (sb-ext:with-timeout 5 (text-without "" "abc") :returned)
        (sb-ext:timeout () :looped)
        (simple-error () :refused))))

(define-test text-that-is-not-utf-8-is-a-statement-failure-with-the-text-encoding-code
  (with-temporary-directory (directory)
    (let ((path (invalid-text-database directory "FF-enc.db")))
      (let ((connection (open-connection! path :worker)))
        (dolist (function (list (lambda () (query-rows connection "SELECT s FROM bad"))
                                (lambda () (query-value connection "SELECT s FROM bad"))
                                (lambda () (query-rows connection "SELECT id, s FROM bad"))))
          (let ((condition (condition-of function)))
            (true (typep condition 'database-statement-failed))
            (when condition
              (is eq :text-encoding (database-statement-failed-code condition))
              (is string= path (database-error-path condition))
              ;; The report names the database, and its path is the test's own:
              ;; the directory's name is random and the file's holds FF on
              ;; purpose. What must not be there is the value's octet.
              (let ((rest (string-downcase (text-without path (report-of condition)))))
                (false (text-contains? "ff" rest))
                (false (text-contains? "255" rest))))))
        (is = 0 (connection-busy-statement-count connection))
        (is = 1 (query-value connection "SELECT count(*) FROM bad"))
        (true (clean? connection))
        (close-connection! connection)
        (false (connection-open? connection))
        (is equal '() (open-descriptors-of path))))))

(define-test a-column-name-that-cannot-be-decoded-leaks-no-statement
  (with-temporary-directory (directory)
    (let* ((path (make-database directory "name.db" '("CREATE TABLE ok (x)")))
           (connection (open-connection! path :worker))
           (sql (format nil "SELECT 1 AS \"~A\"" (code-char #xDC80)))
           (condition (condition-of (lambda () (query-rows connection sql)))))
      (true (typep condition 'database-statement-failed))
      (when condition
        (is eq :text-encoding (database-statement-failed-code condition)))
      (is = 0 (connection-busy-statement-count connection))
      (is = 1 (query-value connection "SELECT 1"))
      (close-connection! connection)
      (false (connection-open? connection))
      (is equal '() (open-descriptors-of path)))))

(define-test a-failed-close-keeps-the-handle-and-a-later-close-succeeds
  (with-temporary-directory (directory)
    (let* ((path (make-database directory "close.db" '("CREATE TABLE ok (x)")))
           (connection (open-connection! path :worker))
           ;; A statement that the library did not prepare, so SQLite refuses to close.
           (foreign (cffi:with-foreign-string (text "SELECT 1")
                      (cffi:with-foreign-objects ((pointer :pointer) (tail :pointer))
                        (konbini.lib.sqlite::%sqlite3-prepare
                         (konbini.lib.sqlite::%db-pointer connection) text -1 pointer tail)
                        (cffi:mem-ref pointer :pointer)))))
      (is = 1 (query-value connection "SELECT count(*) + 1 FROM ok"))
      (dotimes (round 2)
        (true (typep (condition-of (lambda () (close-connection! connection))) 'database-busy))
        (true (connection-open? connection) "the handle is kept")
        (is = 1 (query-value connection "SELECT count(*) + 1 FROM ok")))
      (is = 0 (konbini.lib.sqlite::%sqlite3-finalize foreign) "nobody finalized it before")
      (close-connection! connection)
      (false (connection-open? connection))
      (is equal '() (open-descriptors-of path)))))

(define-test the-statement-cache-after-a-refused-close-is-bounded-and-finalizes-what-it-drops
  (with-temporary-directory (directory)
    (let ((path (make-database directory "cache.db" '("CREATE TABLE ok (x)"))))
      (flet ((held-after-many-texts (connection)
               (dotimes (index 40)
                 (query-value connection (format nil "SELECT ~D" index)))
               (native-statement-count connection)))
        (let ((usual (with-connection (connection path :worker)
                       (held-after-many-texts connection)))
              (connection (open-connection! path :worker)))
          (let ((foreign (cffi:with-foreign-string (text "SELECT 1")
                           (cffi:with-foreign-objects ((pointer :pointer) (tail :pointer))
                             (konbini.lib.sqlite::%sqlite3-prepare
                              (konbini.lib.sqlite::%db-pointer connection) text -1 pointer tail)
                             (cffi:mem-ref pointer :pointer)))))
            (true (typep (condition-of (lambda () (close-connection! connection))) 'database-busy))
            (konbini.lib.sqlite::%sqlite3-finalize foreign))
          (true (< usual 40) "the cache is bounded")
          (is = usual (held-after-many-texts connection))
          (is eq nil (condition-of (lambda () (close-connection! connection))))
          (is equal '() (open-descriptors-of path)))))))

;;; The state functions take the use guard.

(define-test the-state-functions-refuse-another-threads-concurrent-use
  (with-temporary-directory (directory)
    (let ((path (make-database directory "guard.db" *items-schema*))
          (inside (sb-thread:make-semaphore))
          (leave (sb-thread:make-semaphore)))
      (with-connection (connection path :worker)
        (let ((holder (spawn (lambda ()
                               (with-write-transaction (connection)
                                 (sb-thread:signal-semaphore inside)
                                 (wait-for leave)
                                 :held)))))
          (when (await inside "the holder")
            (is eq :concurrent-use (reason-of (lambda () (connection-in-transaction? connection))))
            (is eq :concurrent-use
                (reason-of (lambda () (connection-busy-statement-count connection)))))
          (sb-thread:signal-semaphore leave)
          (is equal '(:ok :held) (finish holder)))
        (false (connection-in-transaction? connection))
        (is = 0 (connection-busy-statement-count connection))))))

(define-test the-state-functions-of-a-closed-connection-are-a-closed-misuse
  (with-temporary-directory (directory)
    (let* ((path (make-database directory "closed.db" *items-schema*))
           (connection (open-connection! path :worker)))
      (false (connection-in-transaction? connection))
      (close-connection! connection)
      (is eq :closed (reason-of (lambda () (connection-in-transaction? connection))))
      (is eq :closed (reason-of (lambda () (connection-busy-statement-count connection)))))))

;;; Pins

(define-test the-report-of-database-unavailable-names-the-path-and-the-reason
  (with-temporary-directory (directory)
    (let* ((path (database-path-in directory "absent.db"))
           (condition (condition-of (lambda () (open-connection! path :worker))))
           (report (report-of condition)))
      (true (text-contains? path report) "~A" report)
      (true (text-contains? "absent" report) "~A" report))))

(define-test sqlites-own-readonly-and-notadb-codes-at-open-map-to-our-reasons
  ;; After the up-front access(2) check the READONLY code is reached only by a
  ;; race, so the translation is tested directly.
  (flet ((reason-for (code)
           (database-unavailable-reason
            (condition-of (lambda ()
                            (konbini.lib.sqlite::%signal-for-code code "/x/y.db" :open))))))
    (is eq :read-only (reason-for :readonly))
    (is eq :not-a-database (reason-for :notadb))
    (is eq :not-a-database (reason-for :corrupt))
    (is eq :cannot-open (reason-for :cantopen))
    (is eq :cannot-open (reason-for :ioerr))))

(defun native-statement-count (connection)
  "How many native statements SQLite holds for CONNECTION, the binding's
cache included."
  (let ((db (konbini.lib.sqlite::%db-pointer connection)))
    (serapeum:nlet next ((statement (konbini.lib.sqlite::%sqlite3-next-stmt db (cffi:null-pointer)))
                         (count 0))
      (if (cffi:null-pointer-p statement)
          count
          (next (konbini.lib.sqlite::%sqlite3-next-stmt db statement) (1+ count))))))

(define-test a-statement-whose-column-name-cannot-be-decoded-is-finalized-at-once
  (with-temporary-directory (directory)
    (let* ((path (make-database directory "orphan.db" '("CREATE TABLE ok (x)")))
           (connection (open-connection! path :worker))
           (before (native-statement-count connection))
           (sql (format nil "SELECT 1 AS \"~A\"" (code-char #xDC80))))
      (dotimes (round 3)
        (true (typep (condition-of (lambda () (query-rows connection sql)))
                     'database-statement-failed)))
      (is = before (native-statement-count connection) "no native statement was left behind")
      (close-connection! connection))))

(define-test a-close-that-sqlite-refuses-leaves-the-connection-open-and-can-be-retried
  (with-temporary-directory (directory)
    (let* ((path (make-database directory "busyclose.db" '("CREATE TABLE ok (x)")))
           (connection (open-connection! path :worker)))
      (with-encapsulation ('sqlite:disconnect 'refuse-once
                           (let ((refused? nil))
                             (lambda (function handle)
                               (cond (refused? (funcall function handle))
                                     (t (setf refused? t)
                                        (error 'sqlite:sqlite-error :format-control "refused"
                                                                    :error-code :busy))))))
        (true (typep (condition-of (lambda () (close-connection! connection))) 'database-busy))
        (true (connection-open? connection) "the handle is kept")
        (is = 1 (query-value connection "SELECT 1"))
        (close-connection! connection)
        (false (connection-open? connection))))))

;;; Round two of the adversarial review.

;;; Floating-point traps never reach into SQLite.

(defun trap-enabled? (trap)
  "True when TRAP is enabled in the current thread."
  (and (member trap (getf (sb-int:get-floating-point-modes) :traps)) t))

(define-test an-overflow-inside-sqlite-is-a-value-and-signals-nothing
  (with-temporary-directory (directory)
    ;; The traps the process had are compared, not assumed: the arm64 runners
    ;; have none enabled, because their processors cannot trap.
    (let ((path (make-database directory "fp.db"))
          (before (mapcar #'trap-enabled? '(:overflow :invalid :divide-by-zero))))
      (with-connection (connection path :worker)
        (let ((rows (query-rows connection "SELECT 1e308 * 10")))
          (is = 1 (length rows))
          (true (and (floatp (first (first rows)))
                     (sb-ext:float-infinity-p (first (first rows))))))
        (let ((rows (query-rows connection "SELECT -1e308 * 10")))
          (true (sb-ext:float-infinity-p (first (first rows)))))
        (is equal '((nil)) (query-rows connection "SELECT (1e308 * 10) - (1e308 * 10)"))
        (is equal '((nil)) (query-rows connection "SELECT 1.0 / 0"))
        (is equal before (mapcar #'trap-enabled? '(:overflow :invalid :divide-by-zero))
            "the traps outside the library are as they were")))))

(define-test another-thread-can-use-the-connection-after-an-overflow-inside-sqlite
  (with-temporary-directory (directory)
    (let* ((path (make-database directory "fp2.db"))
           (connection (open-connection! path :worker))
           (hung? nil))
      (unwind-protect
           (let ((*wait-limit-seconds* 5))
             (let ((first (finish (spawn (lambda ()
                                           (handler-case (query-rows connection "SELECT 1e308 * 10")
                                             (arithmetic-error () :trapped)))))))
               (true (and (eq :ok (first first)) (listp (second first)))
                     "the overflow was a value, not a trap: ~S" (first first)))
             (let ((second (finish (spawn (lambda () (query-value connection "SELECT 41 + 1"))))))
               (setf hung? (equal second '(:timed-out)))
               (is equal '(:ok 42) second "a second thread answers within 5 seconds")))
        ;; A connection whose SQLite mutex is stuck cannot be closed either.
        (unless hung?
          (close-connection! connection))))))

;;; Non-finite doubles are not parameters.

(define-test a-non-finite-double-is-a-parameter-misuse-and-nothing-runs
  (with-temporary-directory (directory)
    (let ((path (make-database directory "inf.db" *items-schema*))
          (nan (nan-double)))
      (with-connection (connection path :worker)
        (is = 3 (length (list nan sb-ext:double-float-positive-infinity
                              sb-ext:double-float-negative-infinity)))
        (dolist (bad (list sb-ext:double-float-positive-infinity
                           sb-ext:double-float-negative-infinity nan))
          (is eq :parameter
              (reason-of (lambda ()
                           (execute! connection "INSERT INTO items (label, qty) VALUES ('x', ?)" bad))))
          (is eq :parameter (reason-of (lambda () (query-rows connection "SELECT ? * 0" bad))))
          (is eq :parameter (reason-of (lambda () (query-value connection "SELECT ?" bad)))))
        (is = 0 (query-value connection "SELECT count(*) FROM items"))
        (is = 0 (connection-busy-statement-count connection))
        ;; The largest finite double still binds.
        (is = most-positive-double-float
            (query-value connection "SELECT ?" most-positive-double-float))))))

;;; The statement filter and the authorizer.

(defparameter *feff* (string (code-char #xFEFF)))

(defun with-feff (sql)
  (concatenate 'string *feff* sql))

(define-test the-byte-order-mark-in-front-of-a-statement-is-blank-to-the-filter
  (with-temporary-directory (directory)
    (let ((path (make-database directory "bom.db" *items-schema*)))
      (with-connection (connection path :worker)
        ;; The filter itself, apart from the authorizer behind it.
        (dolist (sql (list (with-feff "COMMIT") (with-feff "BEGIN") (with-feff "EXPLAIN SELECT 1")
                           (format nil "~A~A -- c~%~APRAGMA x" *feff* *feff* *feff*)))
          (true (konbini.lib.sqlite::%transaction-statement? sql)))
        (let ((settings (connection-settings connection)))
          (dolist (sql (list (with-feff "COMMIT") (with-feff "BEGIN")
                             (with-feff "PRAGMA foreign_keys=OFF")
                             (format nil "~C~A~CCOMMIT" #\Return *feff* #\Page)
                             (format nil "-- note~%~CBEGIN" (code-char #xFEFF))
                             (format nil "~CPRAGMA synchronous=OFF" (code-char #xFEFF))))
            (is equal '(:transaction-statement :transaction-statement :transaction-statement)
                (refusals-of connection sql))
            (false (connection-in-transaction? connection)))
          (is equal settings (connection-settings connection))
          ;; The row before a refused COMMIT does not survive the failed form.
          (is eq :transaction-statement
              (reason-of (lambda ()
                           (with-write-transaction (connection)
                             (execute! connection "INSERT INTO items (label) VALUES ('before')")
                             (execute! connection (with-feff "COMMIT"))))))
          (is = 0 (query-value connection "SELECT count(*) FROM items"))
          (false (connection-in-transaction? connection)))))))

(define-test explain-of-anything-is-refused
  (with-temporary-directory (directory)
    (let ((path (make-database directory "explain.db" *items-schema*)))
      (with-connection (connection path :worker)
        (let ((settings (connection-settings connection)))
          (dolist (sql (list "EXPLAIN PRAGMA foreign_keys=OFF" "explain pragma synchronous=OFF"
                             "EXPLAIN PRAGMA writable_schema=ON" "EXPLAIN PRAGMA query_only=ON"
                             "EXPLAIN PRAGMA ignore_check_constraints=ON"
                             "EXPLAIN QUERY PLAN PRAGMA synchronous=OFF"
                             "EXPLAIN SELECT 1" "  /* c */ EXPLAIN QUERY PLAN SELECT * FROM items"
                             (with-feff "EXPLAIN SELECT 1")))
            (is equal '(:transaction-statement :transaction-statement :transaction-statement)
                (refusals-of connection sql) "~S" sql))
          (is equal settings (connection-settings connection))
          (dolist (sql (list (format nil "~CCOMMIT" #\Return) (format nil "~CCOMMIT" #\Page)))
            (is eq :transaction-statement (reason-of (lambda () (execute! connection sql))))))))))

(define-test the-authorizer-refuses-what-the-text-filter-cannot-see
  (with-temporary-directory (directory)
    (let ((path (make-database directory "auth.db" *items-schema*)))
      (with-connection (connection path :worker)
        (let ((settings (connection-settings connection)))
          (dolist (sql (list "SELECT * FROM pragma_foreign_keys"
                             "WITH x AS (SELECT 1) SELECT * FROM pragma_table_info('items')"
                             "SELECT * FROM pragma_optimize(65538)"
                             "CREATE TEMP TABLE x (n)"
                             "CREATE TEMPORARY VIEW v AS SELECT 1"
                             "CREATE TEMP TRIGGER g AFTER INSERT ON main.items BEGIN DELETE FROM main.items; END"))
            (is equal '(:statement-refused :statement-refused :statement-refused)
                (refusals-of connection sql) "~S" sql))
          (is equal settings (connection-settings connection))
          (is = 0 (connection-busy-statement-count connection))
          (false (connection-in-transaction? connection))
          (is equal '() (query-rows connection "SELECT name FROM sqlite_temp_schema")))))))

(define-test each-denied-action-code-is-refused-by-the-authorizer-alone
  (with-temporary-directory (directory)
    (let ((path (make-database directory "codes.db" *items-schema*)))
      (with-connection (connection path :worker)
        ;; A temporary table to hang a temporary index on, made as the library's own.
        (let ((konbini.lib.sqlite::*library-statement?* t))
          (execute! connection "CREATE TEMP TABLE scratch (n)"))
        (dolist (case '((3 "CREATE INDEX temp.scratch_n ON scratch (n)")
                        (4 "CREATE TEMP TABLE other (n)")
                        (5 "CREATE TEMP TRIGGER g AFTER INSERT ON main.items BEGIN SELECT 1; END")
                        (6 "CREATE TEMP VIEW w AS SELECT 1")
                        (19 "PRAGMA foreign_keys=OFF")
                        (22 "BEGIN")
                        (24 "ATTACH ':memory:' AS other")
                        (25 "DETACH other")
                        (32 "SAVEPOINT a")))
          (is eq :statement-refused (unfiltered-reason-of connection (second case))
              "action ~D: ~A" (first case) (second case))
          (false (connection-in-transaction? connection)))))))

;; "CREATE TABLE temp.x" is reported to the authorizer as an ordinary CREATE
;; TABLE whose database is temp, not as one of the temporary actions.
(define-test a-temporary-object-spelled-with-the-temp-schema-is-refused-too
  (with-temporary-directory (directory)
    (let ((path (make-database directory "tempschema.db" *items-schema*)))
      (with-connection (connection path :worker)
        (dolist (sql '("CREATE TABLE temp.zz (n)"
                       "CREATE VIEW temp.vv AS SELECT 1"
                       "CREATE TRIGGER temp.gg AFTER INSERT ON items BEGIN DELETE FROM items; END"))
          (is eq :statement-refused (unfiltered-reason-of connection sql) "~A" sql)
          (is eq :statement-refused
              (handler-case (progn (execute! connection sql) :ran)
                (connection-misuse (condition) (connection-misuse-reason condition)))
              "through execute!: ~A" sql))
        (is = 0 (query-value connection "SELECT count(*) FROM sqlite_temp_master"))
        ;; Reading the temporary schema is still allowed.
        (is equal '() (query-rows connection "SELECT name FROM sqlite_temp_master"))))))

(define-test a-borrower-cannot-change-the-settings-or-leave-a-trigger-for-the-next
  (with-temporary-directory (directory)
    (let ((path (make-database directory "borrow.db" *items-schema*)))
      (let ((pool (make-pool! path 1 1000)))
        (unwind-protect
             (let ((settings (with-pooled-connection (connection pool)
                               (connection-settings connection))))
               (with-pooled-connection (connection pool)
                 (dolist (sql (list (with-feff "PRAGMA foreign_keys=OFF")
                                    "EXPLAIN PRAGMA synchronous=OFF"
                                    "EXPLAIN PRAGMA writable_schema=ON"
                                    "EXPLAIN PRAGMA query_only=ON"
                                    "EXPLAIN PRAGMA ignore_check_constraints=ON"
                                    "EXPLAIN QUERY PLAN PRAGMA synchronous=OFF"))
                   (is eq :transaction-statement (reason-of (lambda () (execute! connection sql)))
                       "~S" sql))
                 (dolist (sql '("SELECT * FROM pragma_foreign_keys"
                                "CREATE TEMP TRIGGER g AFTER INSERT ON main.items BEGIN DELETE FROM main.items; END"))
                   (is eq :statement-refused (reason-of (lambda () (execute! connection sql)))
                       "~S" sql)))
               (with-pooled-connection (connection pool)
                 (is equal settings (connection-settings connection))
                 (execute! connection "INSERT INTO items (label) VALUES ('mine')")
                 (execute! connection "INSERT INTO items (label) VALUES ('also')")
                 (is = 2 (query-value connection "SELECT count(*) FROM items"))
                 (is equal '() (query-rows connection "SELECT name FROM sqlite_temp_schema"))))
          (close-pool! pool))))))

(define-test pragma-optimize-in-a-read-form-writes-nothing
  (with-temporary-directory (directory)
    (let ((path (make-database directory "optimize.db" *items-schema*)))
      (with-connection (connection path :worker)
        (dotimes (index 20)
          (execute! connection "INSERT INTO items (label, qty) VALUES (?, ?)"
                    (format nil "l~D" index) index))
        (is eq :statement-refused
            (reason-of (lambda ()
                         (with-read-transaction (connection)
                           (query-rows connection "SELECT * FROM pragma_optimize(65538)")))))
        (false (connection-in-transaction? connection)))
      (is equal '() (raw-rows path "SELECT name FROM sqlite_schema WHERE name = 'sqlite_stat1'")))))

(define-test the-statements-a-caller-needs-still-work-under-the-authorizer
  (with-temporary-directory (directory)
    (let ((path (make-database directory "allowed.db" *items-schema*)))
      (with-connection (connection path :worker)
        (execute! connection "INSERT INTO items (label, qty) VALUES ('a', 1)")
        (execute! connection "UPDATE items SET qty = 2 WHERE label = 'a'")
        (is = 2 (query-value connection "SELECT qty FROM items WHERE label = 'a'"))
        (execute! connection "CREATE TABLE other (n INTEGER)")
        (execute! connection "CREATE INDEX other_n ON other (n)")
        (execute! connection "CREATE VIEW other_view AS SELECT n FROM other")
        (execute! connection "CREATE TRIGGER other_t AFTER INSERT ON other BEGIN SELECT 1; END")
        (execute! connection "INSERT INTO other (n) VALUES (1)")
        (execute! connection "DROP TRIGGER other_t")
        (execute! connection "DROP VIEW other_view")
        (execute! connection "DROP INDEX other_n")
        (execute! connection "DROP TABLE other")
        (execute! connection "DELETE FROM items WHERE label = 'a'")
        (is = 0 (query-value connection "SELECT count(*) FROM items"))
        ;; INSERT OR ROLLBACK and RAISE(ROLLBACK) prepare.
        (execute! connection "INSERT OR ROLLBACK INTO items (label) VALUES ('r')")
        (execute! connection "CREATE TRIGGER boom BEFORE INSERT ON items WHEN NEW.label = 'boom' BEGIN SELECT RAISE(ROLLBACK, 'no'); END")
        (true (typep (condition-of (lambda () (execute! connection "INSERT INTO items (label) VALUES ('boom')")))
                     'database-error))
        (is = 1 (query-value connection "SELECT count(*) FROM items"))
        ;; The library's own transactions and settings are not refused.
        (with-write-transaction (connection)
          (with-write-transaction (connection)
            (execute! connection "INSERT INTO items (label) VALUES ('nested')")))
        (is = 2 (query-value connection "SELECT count(*) FROM items"))
        (true (getf (connection-settings connection) :journal-mode))))))

(define-test a-statement-prepared-again-after-a-schema-change-still-runs
  (with-temporary-directory (directory)
    (let ((path (make-database directory "schema.db" *items-schema*)))
      (with-connection (first path :worker)
        (with-connection (second path :worker)
          (execute! first "INSERT INTO items (label) VALUES ('a')")
          (is equal '(("a")) (query-rows first "SELECT label FROM items"))
          (execute! second "ALTER TABLE items ADD COLUMN extra TEXT")
          (is equal '(("a")) (query-rows first "SELECT label FROM items"))
          ;; A statement of the library's own that needs the pragma action when SQLite
          ;; prepares it again inside the step.
          (flet ((table-info ()
                   (konbini.lib.sqlite::with-connection-guard (first)
                     (length (konbini.lib.sqlite::%exec first "PRAGMA table_info(items)" '() t
                                                        :library? t)))))
            (is = 4 (table-info))
            (execute! second "ALTER TABLE items ADD COLUMN more TEXT")
            (is = 5 (table-info))))))))

;;; Every statement the library runs for itself is refused to a caller by the
;;; text filter, or needs no action the authorizer denies.

(defvar *recorded-library-texts* nil)

(defun record-library-texts (function &rest arguments)
  "Wrapper for %EXEC: remember the text of a statement that runs as the library's own."
  (destructuring-bind (connection sql &rest rest) arguments
    (declare (ignore connection))
    (destructuring-bind (parameters collect? &key library? &allow-other-keys) rest
      (declare (ignore parameters collect?))
      (when (or library? konbini.lib.sqlite::*library-statement?*)
        (pushnew sql *recorded-library-texts* :test #'string=))))
  (apply function arguments))

(defun library-texts-of-a-full-flow (directory)
  "The texts the library runs with its own authority while it opens every
role, runs transactions, migrates, verifies, backs up, probes and pools."
  (let ((*recorded-library-texts* '()))
    (with-encapsulation ('konbini.lib.sqlite::%exec 'record #'record-library-texts)
      (let* ((registry (items-registry))
             (path (migrated-path directory registry)))
        (dolist (role +connection-roles+)
          (with-connection (connection path role)
            (connection-settings connection)))
        (with-connection (connection path :worker)
          (with-write-transaction (connection)
            (with-write-transaction (connection)
              (execute! connection "INSERT INTO items (label) VALUES ('x')")))
          (ignore-errors-for-test
            (with-write-transaction (connection)
              (with-write-transaction (connection)
                (execute! connection "INSERT INTO items (label) VALUES ('x')")))))
        (with-connection (connection path :worker)
          (with-write-transaction (connection)
            (handler-case (with-write-transaction (connection) (error 'database-busy))
              (database-error () nil))))
        (let ((pool (make-pool! path 1 1000)))
          (unwind-protect
               (with-pooled-connection (connection pool)
                 (konbini.lib.sqlite::with-connection-guard (connection)
                   (konbini.lib.sqlite::%exec connection "BEGIN" '() nil :library? t)))
            (close-pool! pool)))
        (verify-database path registry)
        (backup-database! path (database-path-in (sub-directory directory "copy") "b.db")
                          registry)
        (let ((probe (open-readiness-probe! path))
              (pool (make-pool! path 1 1000)))
          (unwind-protect (check-database-readiness pool probe 1000 1000)
            (close-pool! pool)
            (close-readiness-probe! probe)))
        (migrate-at! (database-path-in directory "second.db") registry)))
    *recorded-library-texts*))

(define-test every-text-the-library-runs-for-itself-is-refused-to-a-caller-or-needs-no-denied-action
  (with-temporary-directory (directory)
    (let ((texts (library-texts-of-a-full-flow directory)))
      (true (> (length texts) 8) "texts were recorded: ~D" (length texts))
      (dolist (needle '("BEGIN" "COMMIT" "ROLLBACK" "SAVEPOINT konbini_sp_2" "RELEASE konbini_sp_2"
                        "ROLLBACK TO konbini_sp_2" "PRAGMA journal_mode" "PRAGMA foreign_keys=ON"
                        "PRAGMA table_xinfo"))
        (true (some (lambda (text) (text-contains? needle text)) texts) "~A was run" needle))
      (let ((scratch (make-database (sub-directory directory "scratch") "scratch.db" '())))
        (with-connection (connection scratch :worker)
          (dolist (text texts)
            (cond ((konbini.lib.sqlite::%transaction-statement? text)
                   (is equal '(:transaction-statement :transaction-statement :transaction-statement)
                       (refusals-of connection text) "~A" text))
                  (t
                   ;; Not caught by the filter: it must need no denied action, so that
                   ;; a caller's identical text is no bypass whatever the cache holds.
                   (false (eq :statement-refused (unfiltered-reason-of connection text))
                          "~A" text)
                   (true (zerop (connection-busy-statement-count connection)))))))))))

;;; NUL in the SQL text

(define-test sql-with-a-nul-is-a-parameter-misuse-and-nothing-runs
  (with-temporary-directory (directory)
    (let ((path (make-database directory "nulsql.db" *items-schema*)))
      (with-connection (connection path :worker)
        (execute! connection "INSERT INTO items (label, qty) VALUES ('a', 1), ('b', 1)")
        (let ((sql (format nil "UPDATE items SET qty = 0~C WHERE label = 'a'" (code-char 0))))
          (is equal '(:parameter :parameter :parameter) (refusals-of connection sql)))
        (is eq :parameter (reason-of (lambda () (execute! connection (string (code-char 0))))))
        (is equal '((1) (1)) (query-rows connection "SELECT qty FROM items ORDER BY id"))
        (is = 0 (connection-busy-statement-count connection))))))

(define-test a-migration-statement-with-a-nul-is-an-invalid-registry
  (let ((statement (format nil "CREATE TABLE t (x)~C; DROP TABLE y" (code-char 0))))
    (let ((condition (handler-case (make-migration "0001-nul" (list statement)
                                                   (make-string 64 :initial-element #\0))
                       (migration-registry-invalid (condition) condition))))
      (true (typep condition 'migration-registry-invalid))
      (when condition
        (is eq :empty-statement (migration-registry-invalid-reason condition))
        (is string= "0001-nul" (migration-registry-invalid-id condition))))
    ;; With the true digest it is still refused, and before the digest is looked at.
    (let ((condition (handler-case (make-migration "0001-nul" (list statement)
                                                   (compute-migration-digest "0001-nul" (list statement)))
                       (migration-registry-invalid (condition) condition))))
      (true (typep condition 'migration-registry-invalid)))))

;;; The parameter count

(define-test a-parameter-count-that-differs-from-the-statements-is-a-parameter-misuse
  (with-temporary-directory (directory)
    (let ((path (make-database directory "count.db" *items-schema*)))
      (with-connection (connection path :worker)
        (execute! connection "INSERT INTO items (label, qty) VALUES ('a', 1)")
        (is eq :parameter (reason-of (lambda () (query-rows connection "SELECT ?, ?" 1))))
        (is eq :parameter (reason-of (lambda () (query-rows connection "SELECT ?" 1 2))))
        (is eq :parameter (reason-of (lambda () (query-rows connection "SELECT 1" 1))))
        (is eq :parameter (reason-of (lambda () (query-rows connection "SELECT ?"))))
        (is eq :parameter (reason-of (lambda () (query-value connection "SELECT ?3" 1 2))))
        (is eq :parameter
            (reason-of (lambda () (execute! connection "UPDATE items SET qty = ? WHERE label = ?" 9))))
        (is eq :parameter
            (reason-of (lambda () (execute! connection "UPDATE items SET qty = 9 WHERE label = ?"))))
        (is = 1 (query-value connection "SELECT qty FROM items"))
        (is = 0 (connection-busy-statement-count connection))
        (is equal '((1 2)) (query-rows connection "SELECT ?, ?" 1 2))
        (is equal '((3)) (query-rows connection "SELECT ?3" 1 2 3))
        (is equal '((1)) (query-rows connection "SELECT 1"))))))

;;; Paths with a NUL

(defun path-with-nul (directory)
  (format nil "~Aapp~Cevil.db" directory (code-char 0)))

(define-test a-database-path-with-a-nul-is-a-type-error-everywhere-and-opens-nothing
  (with-temporary-directory (directory)
    (let ((bad (path-with-nul directory))
          (good (migrated-path directory (items-registry) "good.db"))
          (registry (items-registry)))
      (let ((before (directory-names directory)))
        (fail (open-connection! bad :worker) 'type-error)
        (fail (open-connection! bad :migration) 'type-error)
        (fail (acquire-database-lock! bad) 'type-error)
        (fail (verify-database bad registry) 'type-error)
        (fail (backup-database! bad (database-path-in directory "d1.db") registry) 'type-error)
        (fail (backup-database! good (path-with-nul directory) registry) 'type-error)
        (fail (backup-database! good (format nil "~Ad~C.db" directory (code-char 0)) registry)
              'type-error)
        (is equal before (directory-names directory) "nothing was created")))))

(define-test an-empty-existing-file-is-not-converted-to-wal-by-any-other-role
  (dolist (role (remove :migration +connection-roles+))
    (with-temporary-directory (directory)
      (let ((path (database-path-in directory "empty.db")))
        (write-octets! path (octet-vector))
        (let ((condition (condition-of (lambda () (open-connection! path role)))))
          (is eq 'database-setting-rejected (type-of condition) "role ~A" role)
          (when condition
            (is eq :journal-mode (database-setting-rejected-setting condition))))
        (is = 0 (length (read-octets path)) "role ~A left the file empty" role)
        (is equal '("empty.db") (directory-names directory))))))

(define-test sqlite-locked-is-a-failed-statement-and-not-busy
  "SQLITE_LOCKED (6) is a conflict inside one connection or a shared cache, not
a wait that another try would end: it is not DATABASE-BUSY."
  (let ((condition (handler-case (konbini.lib.sqlite::%signal-for-code :locked "/x/y.db" :statement)
                     (database-error (condition) condition))))
    (true (typep condition 'database-statement-failed))
    (false (typep condition 'database-busy))
    (is eq :locked (database-statement-failed-code condition))))
