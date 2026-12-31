(in-package #:konbini.lib.sqlite.tests)

;;;; Full-text search (FL-APP-21). An FTS5 table prepares statements of its own on the
;;;; connection, inside the steps of a caller's statement: the authorizer must allow them, and the
;;;; library must leave them to the table when it finalizes its own.

(defmacro with-fts-directory ((directory) &body body)
  "BODY with DIRECTORY bound to the one directory of this file's tests, emptied of databases."
  `(call-with-reused-directory "fts" (lambda (,directory) ,@body)))

(defparameter *fts-statements*
  '("CREATE TABLE notes (id INTEGER PRIMARY KEY, title TEXT NOT NULL, body TEXT NOT NULL) STRICT"
    "CREATE VIRTUAL TABLE f USING fts5(title, body)"
    "CREATE VIRTUAL TABLE notes_text USING fts5(title, body, content='notes', content_rowid='id')"
    "CREATE TRIGGER notes_added AFTER INSERT ON notes BEGIN INSERT INTO notes_text (rowid, title, body) VALUES (NEW.id, NEW.title, NEW.body); END"
    "CREATE TRIGGER notes_removed AFTER DELETE ON notes BEGIN INSERT INTO notes_text (notes_text, rowid, title, body) VALUES ('delete', OLD.id, OLD.title, OLD.body); END"
    "CREATE TRIGGER notes_changed AFTER UPDATE ON notes BEGIN INSERT INTO notes_text (notes_text, rowid, title, body) VALUES ('delete', OLD.id, OLD.title, OLD.body); INSERT INTO notes_text (rowid, title, body) VALUES (NEW.id, NEW.title, NEW.body); END")
  "A full-text table f, and a table with an index over it that its triggers keep, as a service
would have. Never modified.")

(defparameter *fts-rows*
  '(("red apple" "an apple is a fruit") ("green pear" "a pear with one apple")
    ("grey stone" "no fruit at all"))
  "The rows that FTS-PATH puts into f, with the rowids 1 to 3. Never modified.")

(defun fts-migration ()
  "The migration that runs *FTS-STATEMENTS*."
  (apply #'fixture-migration "0001-text" *fts-statements*))

(defun fts-registry ()
  "The registry with FTS-MIGRATION alone."
  (registry-of (fts-migration)))

(defun fts-insert-rows! (connection)
  "Insert *FTS-ROWS* into f through CONNECTION."
  (dolist (row *fts-rows*)
    (execute! connection "INSERT INTO f (title, body) VALUES (?, ?)" (first row) (second row))))

(defun fts-path (directory)
  "The path of a database that FTS-REGISTRY made in DIRECTORY, resolved, with *FTS-ROWS* in f."
  (let ((path (resolved-path directory "app.db")))
    (migrate-at! path (fts-registry))
    (with-connection (connection path :worker)
      (fts-insert-rows! connection))
    path))

(defun fts-matches (connection query)
  "The rowids of f that match QUERY, best first."
  (mapcar #'first (query-rows connection "SELECT rowid FROM f WHERE f MATCH ? ORDER BY rank" query)))

(defun fts-shadow-of (path)
  "What the shadow tables of f hold in the database at PATH."
  (mapcar (lambda (table) (raw-rows path (format nil "SELECT * FROM ~A ORDER BY 1, 2" table)))
          '("f_data" "f_idx" "f_content" "f_docsize" "f_config")))

(defun fts-check-closes (connection path)
  "Assert that CONNECTION, of the database at PATH, is usable, that it closes, and that nothing of
it stays open."
  (is equal '(1 2) (fts-matches connection "apple"))
  (is = 0 (connection-busy-statement-count connection))
  (is eq nil (condition-of (lambda () (close-connection! connection))))
  (false (connection-open? connection))
  (is equal '() (open-descriptors-of path)))

;;; A migration

(define-test a-migration-creates-a-full-text-table-and-the-process-lives
  (with-fts-directory (directory)
    (let ((path (resolved-path directory "app.db")))
      ;; Before FL-APP-21 was corrected the close inside this call ended the process.
      (is equal '("0001-text") (migrate-at! path (fts-registry)))
      (is equal '() (open-descriptors-of path))
      (is equal '("app.db" "app.db.lock") (directory-names directory) "the log is gone at close")
      (is equal '("f" "f_config" "f_content" "f_data" "f_docsize" "f_idx" "notes" "notes_text"
                  "notes_text_config" "notes_text_data" "notes_text_docsize" "notes_text_idx"
                  "schema_migrations")
          (table-names-of path))
      (is equal '() (migrate-at! path (fts-registry)))
      (true (verification-ok? (verify-database path (fts-registry)))))))

(define-test a-migration-fills-renames-and-drops-a-full-text-table
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (second (fixture-migration "0002-more"
                                      "INSERT INTO f (title, body) VALUES ('blue', 'apple')"
                                      "INSERT INTO f (f) VALUES ('rebuild')"
                                      "ALTER TABLE f RENAME TO g"))
           (third (fixture-migration "0003-drop" "DROP TABLE g" "DROP TABLE notes_text")))
      (is equal '("0002-more") (migrate-outcome path (registry-of (fts-migration) second)))
      (with-connection (connection path :worker)
        (is = 3 (query-value connection "SELECT count(*) FROM g WHERE g MATCH 'apple'")))
      (is equal '("0003-drop") (migrate-outcome path (registry-of (fts-migration) second third)))
      (is equal '("notes" "schema_migrations") (table-names-of path))
      (is equal '() (open-descriptors-of path)))))

(define-test a-migration-that-fails-after-a-full-text-table-leaves-nothing-of-it
  (dolist (case '((1 connection-misuse "CREATE VIRTUAL TABLE t USING fts5(x)" "PRAGMA data_version")
                  (2 database-statement-failed "CREATE VIRTUAL TABLE t USING fts5(x)"
                   "INSERT INTO t VALUES ('a')" "SELECT * FROM missing")
                  (2 database-constraint-violation "CREATE VIRTUAL TABLE t USING fts5(x)"
                   "INSERT INTO t (rowid, x) VALUES (1, 'a')" "INSERT INTO t (rowid, x) VALUES (1, 'b')")
                  (0 database-statement-failed "CREATE VIRTUAL TABLE t USING fts5(x, nope=1)")
                  (1 database-statement-failed "CREATE TABLE t_data (x)"
                   "CREATE VIRTUAL TABLE t USING fts5(x)")))
    (destructuring-bind (index cause &rest statements) case
      (with-fts-directory (directory)
        (let* ((path (fts-path directory))
               (tables (table-names-of path))
               (second (apply #'fixture-migration "0002-fails" statements)))
          (check-failed-at (migrate-outcome path (registry-of (fts-migration) second))
                           "0002-fails" index cause)
          (is equal tables (table-names-of path))
          (is equal '() (open-descriptors-of path)))))))

;;; What each role may do

(define-test every-role-searches-and-ranks
  (with-fts-directory (directory)
    (let ((path (fts-path directory)))
      (dolist (role +connection-roles+)
        (with-connection (connection path role)
          (flet ((search! ()
                   (is equal '(1 2) (fts-matches connection "apple") "~A" role)
                   (is equal '() (fts-matches connection "plum") "~A" role)
                   (is equal '(3) (fts-matches connection "title : stone NOT pear") "~A" role)
                   (is equal '(("red [apple]" "an [apple] is..." 1) ("green pear" "...with one [apple]" 1))
                       (query-rows connection
                                   "SELECT highlight(f, 0, '[', ']'), snippet(f, 1, '[', ']', '...', 3), bm25(f, 10.0, 1.0) < 0 FROM f WHERE f MATCH 'apple' ORDER BY rank")
                       "~A" role)))
            (search!)
            (with-read-transaction (connection) (search!))
            (is = 0 (connection-busy-statement-count connection))))))))

(define-test every-role-that-writes-a-table-writes-a-full-text-table
  (dolist (role '(:request :worker :supervisor :migration))
    (with-fts-directory (directory)
      (let ((path (fts-path directory)))
        (with-connection (connection path role)
          (execute! connection "INSERT INTO f (title, body) VALUES ('plum', 'plum plum')")
          (is equal '(4) (fts-matches connection "plum") "~A" role)
          (with-write-transaction (connection)
            (execute! connection "UPDATE f SET body = 'plum' WHERE rowid = 1")
            (execute! connection "DELETE FROM f WHERE f MATCH 'pear'")
            (is equal '(4 1) (fts-matches connection "plum") "~A" role))
          (is equal '() (fts-matches connection "pear") "~A" role)
          ;; a table and the triggers that keep its index
          (execute! connection "INSERT INTO notes VALUES (1, 'a', 'one'), (2, 'b', 'two')")
          (execute! connection "UPDATE notes SET body = 'three' WHERE id = 1")
          (execute! connection "DELETE FROM notes WHERE id = 2")
          (is equal '((1)) (query-rows connection
                                       "SELECT rowid FROM notes_text WHERE notes_text MATCH 'one OR two OR three'"))
          (dolist (table '("f" "notes_text"))
            (dolist (command '("rebuild" "optimize" "integrity-check"))
              (is eq nil (condition-of
                          (lambda ()
                            (execute! connection (format nil "INSERT INTO ~A (~:*~A) VALUES (?)" table)
                                      command)))
                  "~A of ~A on ~A" command table role))))
        (is equal '() (open-descriptors-of path))
        (true (verification-ok? (verify-database path (fts-registry))))))))

(defparameter *fts-writes*
  '("INSERT INTO f (title, body) VALUES ('x', 'y')" "UPDATE f SET body = 'x'"
    "DELETE FROM f WHERE rowid = 1" "DELETE FROM f WHERE f MATCH 'apple'"
    "REPLACE INTO f (rowid, title) VALUES (1, 'x')"
    "INSERT INTO f (f) VALUES ('rebuild')" "INSERT INTO f (f) VALUES ('optimize')"
    "INSERT INTO f (f) VALUES ('integrity-check')" "INSERT INTO f (f) VALUES ('flush')"
    "INSERT INTO f (f) VALUES ('delete-all')" "INSERT INTO f (f, rank) VALUES ('merge', 100)"
    "INSERT INTO f (f, rank) VALUES ('automerge', 0)" "INSERT INTO f (f, rank) VALUES ('crisismerge', 2)"
    "INSERT INTO f (f, rank) VALUES ('usermerge', 2)" "INSERT INTO f (f, rank) VALUES ('pgsz', 64)"
    "INSERT INTO f (f, rank) VALUES ('rank', 'bm25(1.0)')"
    "INSERT INTO f (f, rank) VALUES ('secure-delete', 1)"
    "INSERT INTO f (f, rowid, title, body) VALUES ('delete', 1, 'red apple', 'an apple is a fruit')"
    "INSERT INTO f (f) VALUES ('rebuild') RETURNING rowid"
    "INSERT INTO f_config VALUES ('pgsz', 64)" "UPDATE f_data SET block = NULL"
    "DELETE FROM f_idx" "DELETE FROM f_content" "DELETE FROM f_docsize")
  "Every way to write f or its shadow tables: rows, FTS5's commands, the tables themselves. Never
modified.")

(define-test a-read-transaction-writes-no-full-text-table-by-any-command
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (shadow (fts-shadow-of path)))
      (dolist (role +connection-roles+)
        (with-connection (connection path role)
          (with-read-transaction (connection)
            (dolist (sql *fts-writes*)
              (is eq :write-inside-read (reason-of (lambda () (query-rows connection sql)))
                  "~A on ~A" sql role))
            ;; the queries that FTS5 takes for commands write nothing
            (dolist (query '("*reads" "*id"))
              (is = 1 (length (query-rows connection "SELECT rowid FROM f WHERE f MATCH ?" query))))
            (is equal '(1 2) (fts-matches connection "apple")))))
      (is equalp shadow (fts-shadow-of path)))))

(define-test the-verifier-searches-and-does-not-checkpoint
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (wal (concatenate 'string path "-wal")))
      ;; frames left in the log and no connection open: the verifier's close is the last one
      (let ((writer (open-connection! path :worker)))
        (konbini.lib.sqlite::%forbid-checkpoint-on-close! writer)
        (execute! writer "INSERT INTO f (title, body) VALUES ('late', 'apple')")
        (close-connection! writer))
      (let ((octets (read-octets path))
            (log (read-octets wal)))
        (true (plusp (length log)) "frames were left in the log")
        (with-connection (verifier path :verifier)
          (is = 3 (length (fts-matches verifier "apple"))))
        (is equalp octets (read-octets path))
        (true (and (probe-file wal) (equalp log (read-octets wal))) "the log is as it was")))))

(define-test only-a-migration-connection-creates-or-drops-a-full-text-table
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (schema (schema-of path)))
      (dolist (role (remove :migration +connection-roles+))
        (with-connection (connection path role)
          (dolist (sql '("CREATE VIRTUAL TABLE t USING fts5(x)" "DROP TABLE f" "DROP TABLE main.f"
                         "CREATE VIRTUAL TABLE IF NOT EXISTS t USING fts5(x)" "DROP TABLE IF EXISTS f"
                         "ALTER TABLE f RENAME TO g"))
            (is eq :statement-refused (reason-of (lambda () (execute! connection sql)))
                "~A on ~A" sql role)
            (is eq :statement-refused
                (reason-of (lambda ()
                             (with-write-transaction (connection) (execute! connection sql))))
                "~A on ~A in a write transaction" sql role))
          (is equal '(1 2) (fts-matches connection "apple"))))
      (is equal schema (schema-of path))
      (with-connection (connection path :migration)
        (execute! connection "CREATE VIRTUAL TABLE t USING fts5(x)")
        (execute! connection "DROP TABLE t")
        (is equal schema (schema-of path))))))

(define-test no-other-module-makes-a-virtual-table
  (with-fts-directory (directory)
    (let ((path (fts-path directory)))
      ;; a table of another module, made past the library, to be dropped
      (raw-run! path "CREATE VIRTUAL TABLE words USING fts5vocab(f, row)")
      (let ((schema (schema-of path)))
        (with-connection (connection path :migration)
          (dolist (sql '("CREATE VIRTUAL TABLE t USING fts5vocab(f, row)"
                         "CREATE VIRTUAL TABLE t USING fts3(x)" "CREATE VIRTUAL TABLE t USING fts4(x)"
                         "CREATE VIRTUAL TABLE t USING rtree(a, b, c)"
                         "CREATE VIRTUAL TABLE t USING dbstat" "CREATE VIRTUAL TABLE t USING nosuch(x)"
                         "CREATE VIRTUAL TABLE t USING fts(x)" "CREATE VIRTUAL TABLE t USING fts55(x)"
                         "CREATE VIRTUAL TABLE t USING FTS5(x)" "CREATE VIRTUAL TABLE t USING Fts5(x)"
                         "CREATE VIRTUAL TABLE fts5 USING fts5vocab(f, row)"
                         "CREATE VIRTUAL TABLE temp.t USING fts5(x)"
                         "DROP TABLE words"))
            (is eq :statement-refused (reason-of (lambda () (execute! connection sql))) "~A" sql))
          ;; the same name, however it is quoted, is the same module
          (dolist (name '("\"fts5\"" "[fts5]" "`fts5`"))
            (execute! connection (format nil "CREATE VIRTUAL TABLE t USING ~A(x)" name))
            (execute! connection "DROP TABLE t")))
        (is equal schema (schema-of path))
        (is equal '() (raw-rows path "SELECT name FROM sqlite_schema WHERE name = 't'"))))))

;;; The pragma

(define-test a-callers-pragma-is-refused-on-every-role-as-before
  (with-fts-directory (directory)
    (let ((path (fts-path directory)))
      (dolist (role +connection-roles+)
        (with-connection (connection path role)
          (is equal '(1 2) (fts-matches connection "apple"))
          (dolist (sql '("PRAGMA data_version = 5" "PRAGMA data_version(5)" "PRAGMA main.data_version = 5"
                         "PRAGMA main.data_version(5)" "PRAGMA data_version" "PRAGMA temp.data_version"
                         "SELECT * FROM pragma_data_version" "PRAGMA main.user_version"
                         "PRAGMA main.schema_version" "PRAGMA main.page_size" "PRAGMA main.journal_mode"
                         "PRAGMA main.application_id = 5" "PRAGMA writable_schema = ON"
                         "PRAGMA main.quick_check" "PRAGMA main.wal_checkpoint"))
            (is eq :statement-refused (unfiltered-reason-of connection sql) "~A on ~A" sql role)
            (unless (eql 0 (search "SELECT" sql))
              (is eq :transaction-statement (reason-of (lambda () (query-rows connection sql)))
                  "~A on ~A" sql role)))
          ;; what FTS5 prepares passes the authorizer; the text filter keeps it from a caller
          (is eq :transaction-statement
              (reason-of (lambda () (query-rows connection "PRAGMA main.data_version"))))
          (is eq nil (unfiltered-reason-of connection "PRAGMA main.data_version")))))))

(defun fts-verdict (migration? action &rest details)
  "The answer, :OK or :DENY, for ACTION with DETAILS, as ALTER-VERDICT gives it, on a :MIGRATION
connection when MIGRATION?."
  (let ((konbini.lib.sqlite::*migration-statement?* migration?))
    (apply #'alter-verdict nil action details)))

(define-test the-authorizer-allows-what-a-full-text-table-needs-and-nothing-beside-it
  (let ((names '(nil "" "main" "temp" "other" "data_version" "data_versio" "data_version2"
                 "DATA_VERSION" "quick_check" "user_version" "fts5" "fts" "fts55" "FTS5" "fts5vocab"
                 "fts4" "f" "5"))
        (allowed '()))
    (dolist (migration? '(nil t))
      (dolist (action '(3 4 5 6 19 22 24 25 29 30 32))
        (dolist (detail-1 names)
          (dolist (detail-2 names)
            (dolist (database '(nil "" "main" "temp" "other" "MAIN" "main2"))
              (when (eq :ok (fts-verdict migration? action detail-1 detail-2 database))
                (push (list migration? action detail-1 detail-2 database) allowed)))))))
    (is equal (append '((nil 19 "data_version" nil "main") (t 19 "data_version" nil "main"))
                      (mapcan (lambda (action)
                                (mapcar (lambda (table) (list t action table "fts5" "main")) names))
                              '(29 30)))
        (nreverse allowed))))

(define-test a-full-text-table-asks-for-one-pragma
  ;; should another SQLite ask for more, this names it
  (with-fts-directory (directory)
    (let ((path (fts-path directory))
          (pragmas '()))
      (with-encapsulation ('konbini.lib.sqlite::%authorizer-verdict 'record
                           (lambda (function action &rest details)
                             (when (and (= action 19) (not konbini.lib.sqlite::*library-statement?*))
                               (pushnew (mapcar (lambda (detail)
                                                  (and (not (cffi:null-pointer-p detail))
                                                       (cffi:foreign-string-to-lisp detail)))
                                                details)
                                        pragmas :test #'equal))
                             (apply function action details)))
        (with-connection (connection path :migration)
          (fts-matches connection "apple")
          (fts-insert-rows! connection)
          (execute! connection "INSERT INTO f (f) VALUES ('rebuild')")
          (execute! connection "DROP TABLE f")))
      (is equal '(("data_version" nil "main")) pragmas))))

;;; The statements that belong to the table, and the library's own

(define-test a-connection-closes-after-each-failure-with-a-full-text-table-in-use
  (dolist (failure
           (list (cons "a column name that cannot be decoded"
                       (lambda (connection)
                         (query-rows connection
                                     (format nil "SELECT rowid AS \"~A\" FROM f WHERE f MATCH 'apple'"
                                             (code-char #xDC80)))))
                 (cons "a statement that does not prepare"
                       (lambda (connection) (query-rows connection "SELECT nope FROM f")))
                 (cons "a refused statement"
                       (lambda (connection) (execute! connection "DROP TABLE f")))
                 (cons "two statements"
                       (lambda (connection) (execute! connection "DELETE FROM f; DELETE FROM f")))
                 (cons "a query that FTS5 cannot parse"
                       (lambda (connection) (fts-matches connection "\"open")))
                 (cons "a constraint"
                       (lambda (connection)
                         (execute! connection "INSERT INTO f (rowid, title) VALUES (1, 'x')")))
                 (cons "a step that fails after a row"
                       (lambda (connection)
                         (query-rows connection
                                     "SELECT CASE rowid WHEN 2 THEN abs(-9223372036854775808) ELSE 1 END FROM f WHERE f MATCH 'apple'")))
                 (cons "a text that cannot be decoded"
                       (lambda (connection)
                         (query-rows connection "SELECT CAST(X'FF' AS TEXT) FROM f WHERE f MATCH 'apple'")))
                 (cons "a wrong count of parameters"
                       (lambda (connection) (query-rows connection "SELECT * FROM f WHERE f MATCH ?")))))
    (destructuring-bind (name . function) failure
      (with-fts-directory (directory)
        (let* ((path (fts-path directory))
               (connection (open-connection! path :worker)))
          (fts-matches connection "apple")
          (dotimes (round 3)
            (true (condition-of (lambda () (funcall function connection))) "~A" name)
            (is = 0 (connection-busy-statement-count connection) "~A" name))
          (true (condition-of (lambda ()
                                (with-write-transaction (connection)
                                  (execute! connection "INSERT INTO f (title) VALUES ('apple')")
                                  (funcall function connection))))
                "~A" name)
          (is equal '(1 2) (fts-matches connection "apple") "~A" name)
          ;; by now each text is in the binding's cache once, and the table has its own
          (let ((count (native-statement-count connection)))
            (dotimes (round 20)
              (condition-of (lambda () (funcall function connection))))
            (is = count (native-statement-count connection) "~A leaves no statement" name))
          (fts-check-closes connection path))))))

(define-test a-preparation-that-fails-finalizes-its-own-statement-only
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (connection (open-connection! path :worker))
           (finalized '()))
      (fts-matches connection "apple")
      (let ((before (native-statement-count connection)))
        (with-encapsulation ('konbini.lib.sqlite::%sqlite3-finalize 'record
                             (lambda (function statement)
                               (push statement finalized)
                               (funcall function statement)))
          (condition-of (lambda ()
                          (query-rows connection (format nil "SELECT 1 AS \"~A\"" (code-char #xDC80))))))
        (is = 1 (length finalized))
        (is = before (native-statement-count connection)))
      (fts-check-closes connection path))))

(define-test a-connection-closes-after-a-non-local-exit-inside-a-transaction
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (connection (open-connection! path :worker)))
      (is eq :left (catch 'leave
                     (with-write-transaction (connection)
                       (execute! connection "INSERT INTO f (title) VALUES ('apple')")
                       (with-write-transaction (connection)
                         (execute! connection "DELETE FROM f WHERE rowid = 1")
                         (is equal '(4 2) (fts-matches connection "apple"))
                         (throw 'leave :left)))))
      (false (connection-in-transaction? connection))
      (fts-check-closes connection path))))

(define-test a-connection-closes-with-a-transaction-left-open
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (connection (open-connection! path :worker)))
      (raw-execute connection "BEGIN IMMEDIATE")
      (execute! connection "INSERT INTO f (title) VALUES ('apple')")
      (is = 3 (length (fts-matches connection "apple")))
      (close-connection! connection)
      (is equal '() (open-descriptors-of path))
      (with-connection (next path :worker)
        (is equal '(1 2) (fts-matches next "apple"))))))

(define-test a-connection-closes-after-its-thread-is-terminated-inside-a-search
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (connection (open-connection! path :worker))
           (inside (sb-thread:make-semaphore))
           (go-on (sb-thread:make-semaphore)))
      (with-encapsulation ('sqlite:step-statement 'wait
                           (lambda (function statement)
                             ;; the search only: the row has been found and the cursor is open
                             (multiple-value-prog1 (funcall function statement)
                               (when (search "MATCH" (sqlite::sql statement))
                                 (sb-thread:signal-semaphore inside)
                                 (wait-for go-on)))))
        (let ((thread (spawn (lambda ()
                               (with-write-transaction (connection)
                                 (execute! connection "INSERT INTO f (title) VALUES ('apple')")
                                 (fts-matches connection "apple")
                                 (fts-matches connection "pear"))))))
          (await inside "the searching thread")
          (sb-thread:terminate-thread thread)
          (sb-thread:signal-semaphore go-on 100)
          (is eq :abnormal (nth-value 1 (join-outcome thread)))))
      (false (connection-in-transaction? connection))
      (fts-check-closes connection path))))

(define-test a-close-that-sqlite-refuses-can-be-retried-with-a-full-text-table-in-use
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (connection (open-connection! path :worker))
           (statement (progn (fts-matches connection "apple")
                             (cffi:with-foreign-string (text "SELECT 1")
                               (cffi:with-foreign-objects ((pointer :pointer) (tail :pointer))
                                 (konbini.lib.sqlite::%sqlite3-prepare
                                  (konbini.lib.sqlite::%db-pointer connection) text -1 pointer tail)
                                 (cffi:mem-ref pointer :pointer))))))
      (true (typep (condition-of (lambda () (close-connection! connection))) 'database-busy))
      (true (connection-open? connection))
      (is equal '(1 2) (fts-matches connection "apple"))
      (konbini.lib.sqlite::%sqlite3-finalize statement)
      (fts-check-closes connection path))))

(define-test a-pooled-connection-that-searched-goes-back-and-the-pool-closes
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (pool (make-pool! path 1 1000)))
      (dotimes (round 3)
        (with-pooled-connection (connection pool)
          (is equal '(1 2) (fts-matches connection "apple"))
          (execute! connection "UPDATE f SET body = body")))
      (is = 1 (pool-idle-count pool))
      (is = 0 (pool-lost-count pool))
      (close-pool! pool)
      (is equal '() (open-descriptors-of path)))))

(define-test a-large-index-is-searched-and-holds-no-snapshot-afterwards
  ;; many leaf pages, so that FTS5 reads them through its own handle
  (with-fts-directory (directory)
    (let ((path (fts-path directory)))
      (with-connection (writer path :worker)
        (with-write-transaction (writer)
          (dotimes (index 3000)
            (execute! writer "INSERT INTO f (title, body) VALUES (?, ?)"
                      (format nil "w~D" index) (format nil "plum z~D" (mod index 7)))))
        (with-connection (reader path :request)
          (is = 3000 (length (fts-matches reader "plum")))
          (is = 0 (connection-busy-statement-count reader))
          (execute! writer "INSERT INTO f (title) VALUES ('plum')")
          ;; the reader's next search sees the commit of another connection
          (is = 3001 (length (fts-matches reader "plum")))
          ;; busy, frames in the log, frames moved: nothing holds the log back
          (let ((row (first (konbini.lib.sqlite::%query-internal
                             writer "PRAGMA wal_checkpoint(TRUNCATE)"))))
            (is eql 0 (first row))))))))

(define-test a-search-prepared-again-after-a-migration-still-runs
  (with-fts-directory (directory)
    (let ((path (fts-path directory)))
      (with-connection (reader path :request)
        (is equal '(1 2) (fts-matches reader "apple"))
        (with-connection (migrator path :migration)
          (execute! migrator "CREATE VIRTUAL TABLE t USING fts5(x)")
          (is equal '(1 2) (fts-matches reader "apple"))
          (execute! migrator "DROP TABLE f"))
        (true (typep (condition-of (lambda () (fts-matches reader "apple")))
                     'database-statement-failed))
        (is = 1 (query-value reader "SELECT count(*) + 1 FROM t WHERE t MATCH 'x'"))))))

;;; Backup and restore

(define-test a-backup-of-a-full-text-table-is-searched-and-restored
  (with-fts-directory (directory)
    (let* ((path (fts-path directory))
           (copies (resolved-directory-name (sub-directory directory "copies")))
           (copy (concatenate 'string copies "copy.db"))
           (restored (concatenate 'string copies "restored.db")))
      (with-connection (writer path :worker)
        ;; in the log only
        (execute! writer "INSERT INTO f (title, body) VALUES ('late', 'apple')")
        (true (verification-ok? (backup-database! path copy (fts-registry)))))
      (is equal '("copy.db") (directory-names copies))
      (is equalp (fts-shadow-of path) (fts-shadow-of copy))
      (replace-database! (acquire-database-lock! restored) copy (fts-registry))
      (dolist (file (list copy restored))
        (with-connection (connection file :worker)
          (is = 3 (length (fts-matches connection "apple")) "~A" file)
          (is eq nil (condition-of
                      (lambda ()
                        (execute! connection "INSERT INTO f (f, rank) VALUES ('integrity-check', 1)")))
              "~A" file))
        (is equal '() (open-descriptors-of file))))))
