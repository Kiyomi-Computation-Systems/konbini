(in-package #:konbini.lib.sqlite.tests)

;;;; ALTER TABLE and the authorizer (FL-APP-20). While SQLite alters a table it runs a
;;;; quick_check of its own and updates its temporary schema. The authorizer allows a
;;;; migration exactly that, and a caller neither.

(defmacro with-alter-directory ((directory) &body body)
  "BODY with DIRECTORY bound to the one directory of this file's tests, emptied of databases."
  `(call-with-reused-directory "alter" (lambda (,directory) ,@body)))

(defun alter-fixture (strict? rows?)
  "The migration that creates a table with a child, an index, a view and a trigger that name its
columns; the tables STRICT when STRICT?, with one row each when ROWS?."
  (let ((suffix (if strict? " STRICT" "")))
    (apply #'fixture-migration "0001-tables"
           (append
            (list (format nil "CREATE TABLE a (id TEXT NOT NULL PRIMARY KEY, d TEXT, r INTEGER NOT NULL, CONSTRAINT rok CHECK (r >= 1))~A" suffix)
                  (format nil "CREATE TABLE kid (id TEXT NOT NULL PRIMARY KEY REFERENCES a (id))~A" suffix)
                  "CREATE INDEX a_r ON a (r)"
                  "CREATE VIEW v AS SELECT id, r FROM a"
                  "CREATE TRIGGER g AFTER INSERT ON a BEGIN UPDATE a SET r = NEW.r WHERE id = NEW.id; END")
            (when rows? '("INSERT INTO a VALUES ('s', 'd', 1)" "INSERT INTO kid VALUES ('s')"))))))

(defun alter-outcome (directory strict? rows? statement)
  "Two values: what a second migration that holds STATEMENT gives, :WORKS or the type of the
condition that stopped it, and the path of the database."
  (let* ((path (database-path-in directory "app.db"))
         (first (alter-fixture strict? rows?))
         (second (fixture-migration "0002-alter" statement)))
    (migrate-at! path (registry-of first))
    (let ((outcome (migrate-outcome path (registry-of first second))))
      (values (if (typep outcome 'migration-failed) (migration-failed-cause outcome) :works)
              path))))

(defun alter-check-outcome (statement strict? rows? expected)
  "Assert that STATEMENT, in a migration, gives EXPECTED, and leaves the rows and a sound schema."
  (with-alter-directory (directory)
    (multiple-value-bind (outcome path) (alter-outcome directory strict? rows? statement)
      (is eq expected outcome "~A, strict ~A, rows ~A" statement strict? rows?)
      (is = (if (eq expected :works) 2 1) (length (history-of path)) "~A" statement)
      (is equal (if rows? '(("s" 1)) '()) (raw-rows path "SELECT * FROM v") "~A" statement)
      (is equal (if rows? '(("s")) '()) (raw-rows path "SELECT id FROM kid") "~A" statement)
      (is equal '() (raw-rows path "PRAGMA foreign_key_check") "~A" statement)
      (is equal '(("ok")) (raw-rows path "PRAGMA integrity_check") "~A" statement))))

(defparameter *alter-forms*
  '(("ALTER TABLE a ADD COLUMN x TEXT")
    ("ALTER TABLE a ADD COLUMN x INTEGER NOT NULL DEFAULT 1")
    ("ALTER TABLE a ADD COLUMN x INTEGER DEFAULT 5 CHECK (x > 3)")
    ("ALTER TABLE a ADD COLUMN x TEXT GENERATED ALWAYS AS (upper(d)) VIRTUAL")
    ("ALTER TABLE a ADD COLUMN x TEXT GENERATED ALWAYS AS (upper(d)) VIRTUAL NOT NULL")
    ("ALTER TABLE a ADD COLUMN x TEXT REFERENCES kid (id)")
    ("ALTER TABLE a RENAME COLUMN d TO q")
    ("ALTER TABLE a RENAME COLUMN r TO q")
    ("ALTER TABLE a RENAME TO b")
    ("ALTER TABLE a DROP COLUMN d")
    ("ALTER TABLE a ALTER COLUMN d SET NOT NULL")
    ("ALTER TABLE a ALTER COLUMN r DROP NOT NULL")
    ("ALTER TABLE a ADD CONSTRAINT c CHECK (r < 9)")
    ("ALTER TABLE a DROP CONSTRAINT rok")
    ;; what SQLite itself refuses: the cause is no misuse
    ("ALTER TABLE a DROP COLUMN r" database-statement-failed database-statement-failed)
    ("ALTER TABLE a ADD COLUMN x INTEGER NOT NULL" database-statement-failed)
    ("ALTER TABLE a ADD COLUMN x INTEGER DEFAULT 0 CHECK (x > 3)" database-statement-failed)
    ("ALTER TABLE a ADD CONSTRAINT c CHECK (r > 9)" database-constraint-violation))
  "Each form of ALTER TABLE, then what stops it on a table with rows and on an empty one; it
works where nothing is named. Never modified.")

(define-test a-migration-alters-a-table-in-every-form-sqlite-has
  (dolist (form *alter-forms*)
    (destructuring-bind (statement &optional (with-rows :works) (empty :works)) form
      (dolist (strict? '(t nil))
        (alter-check-outcome statement strict? t with-rows)
        (alter-check-outcome statement strict? nil empty)))))

(define-test a-rename-reaches-the-child-the-view-and-the-trigger
  (with-alter-directory (directory)
    (multiple-value-bind (outcome path)
        (alter-outcome directory t t "ALTER TABLE a RENAME TO b")
      (is eq :works outcome)
      (with-connection (connection path :worker)
        (fail (execute! connection "INSERT INTO kid VALUES ('t')") 'database-constraint-violation)
        (execute! connection "INSERT INTO b VALUES ('t', NULL, 7)")
        (execute! connection "INSERT INTO kid VALUES ('t')")
        (is equal '(("s" 1) ("t" 7)) (query-rows connection "SELECT id, r FROM v ORDER BY id"))))))

(define-test an-alter-is-known-however-its-start-is-spelled
  (dolist (start '("ALTER" "alter" "Alter" " ;; ALTER" "/* c */ ALTER"))
    (with-alter-directory (directory)
      (is eq :works (alter-outcome directory t t (format nil "~A TABLE a RENAME TO b" start))
          "~S" start)))
  (with-alter-directory (directory)
    (is eq :works (alter-outcome directory t t (format nil "-- c~%ALTER TABLE a RENAME TO b")))))

(defparameter *alters-that-need-the-allowance*
  '("ALTER TABLE a ADD COLUMN x TEXT" "ALTER TABLE a RENAME COLUMN d TO q"
    "ALTER TABLE a DROP COLUMN d" "ALTER TABLE a RENAME TO b")
  "What the authorizer refuses on a STRICT table to every connection but a migration's. Never
modified.")

(define-test only-a-migration-connection-may-rename-or-drop-or-alter-a-strict-table
  (dolist (statement *alters-that-need-the-allowance*)
    (dolist (role +connection-roles+)
      (with-alter-directory (directory)
        (let ((path (migrated-path directory (registry-of (alter-fixture t t)))))
          (with-connection (connection path role)
            (let ((expected (if (eq role :migration) nil :statement-refused)))
              (unless (eq role :migration)
                (is eq expected (reason-of (lambda () (execute! connection statement)))
                    "~A on ~A" statement role))
              (is eq expected
                  (reason-of (lambda ()
                               (with-write-transaction (connection)
                                 (execute! connection statement))))
                  "~A on ~A in a write transaction" statement role))))))))

;;; What stays refused

(defparameter *alter-callers-refusals*
  '("SELECT * FROM pragma_quick_check" "SELECT * FROM pragma_quick_check('a')"
    "SELECT * FROM pragma_quick_check('a', 'main')" "SELECT * FROM pragma_integrity_check"
    "SELECT * FROM pragma_integrity_check('a', 'main')" "SELECT * FROM pragma_writable_schema"
    "SELECT * FROM pragma_journal_mode" "PRAGMA quick_check" "PRAGMA main.quick_check('a')"
    "PRAGMA writable_schema=ON" "PRAGMA foreign_keys=OFF"
    "BEGIN" "COMMIT" "END" "ROLLBACK" "SAVEPOINT s" "RELEASE s" "ROLLBACK TO s"
    "ATTACH ':memory:' AS o" "DETACH o"
    "CREATE TEMP TABLE t (n)" "CREATE TEMP VIEW t AS SELECT 1" "CREATE TABLE temp.t (n)"
    "CREATE TEMP TRIGGER t AFTER INSERT ON main.a BEGIN SELECT 1; END"
    "CREATE VIEW temp.t AS SELECT 1"
    "INSERT INTO sqlite_temp_master VALUES (1, 2, 3, 4, 5)"
    "INSERT INTO sqlite_temp_schema VALUES (1, 2, 3, 4, 5)"
    "EXPLAIN ALTER TABLE a RENAME TO b")
  "Statements the authorizer refuses to a caller, a migration too. Never modified.")

(define-test the-authorizer-alone-refuses-a-caller-on-a-migration-connection-too
  (with-alter-directory (directory)
    (let ((path (migrated-path directory (registry-of (alter-fixture t t)))))
      (dolist (role '(:migration :worker))
        (with-connection (connection path role)
          (let ((schema (schema-of path))
                (settings (connection-settings connection)))
            (dolist (sql *alter-callers-refusals*)
              (is eq :statement-refused (unfiltered-reason-of connection sql) "~A on ~A" sql role))
            (is equal schema (schema-of path))
            (is equal settings (connection-settings connection))
            (is = 0 (query-value connection "SELECT count(*) FROM sqlite_temp_schema"))))))))

(define-test a-migration-of-what-only-the-library-may-do-is-a-misuse
  (dolist (sql *alter-callers-refusals*)
    (with-alter-directory (directory)
      (is eq 'connection-misuse (alter-outcome directory t t sql) "~A" sql))))

(define-test the-schema-tables-are-written-by-nobody
  ;; SQLite refuses these itself and asks the authorizer nothing
  (dolist (table '("sqlite_schema" "sqlite_master" "sqlite_temp_schema" "sqlite_temp_master"
                   "temp.sqlite_schema"))
    (dolist (format '("UPDATE ~A SET sql = 'x'" "UPDATE ~A SET tbl_name = 'x'" "DELETE FROM ~A"
                      "INSERT INTO ~A VALUES (1, 2, 3, 4, 5)"))
      (with-alter-directory (directory)
        (let ((sql (format nil format table)))
          (true (member (alter-outcome directory t t sql)
                        '(connection-misuse database-statement-failed))
                "~A" sql))))))

(define-test an-alter-lends-its-allowance-to-no-other-statement
  (with-alter-directory (directory)
    (let ((path (migrated-path directory (registry-of (alter-fixture t t))))
          (check "SELECT * FROM pragma_quick_check('a', 'main')"))
      (with-connection (connection path :migration)
        (execute! connection "ALTER TABLE a ADD COLUMN x TEXT")
        (is eq :statement-refused (reason-of (lambda () (query-rows connection check))))
        ;; two statements in one text
        (true (typep (condition-of
                      (lambda ()
                        (execute! connection (format nil "ALTER TABLE a ADD COLUMN y TEXT; ~A" check))))
                     'database-statement-failed))
        (is equal '("id" "d" "r" "x")
            (mapcar #'second (raw-rows path "PRAGMA table_info(a)")))))))

(define-test a-check-that-a-migration-adds-runs-no-pragma
  ;; SQLite runs the expression of ADD CONSTRAINT over the rows as a query, before it refuses the
  ;; SELECT in it: a quick_check would run once for each row, on whatever its argument names
  (with-alter-directory (directory)
    (let ((path (migrated-path directory (registry-of (alter-fixture t t)))))
      (with-connection (connection path :migration)
        (let ((schema (schema-of path)))
          (dolist (source '("pragma_quick_check('a', 'main')" "pragma_quick_check(d, 'main')"
                            "pragma_quick_check(100, 'main')" "pragma_quick_check"
                            "pragma_foreign_key_check('a', 'main')"
                            "pragma_integrity_check('a', 'main')" "pragma_writable_schema"
                            "pragma_journal_mode" "pragma_foreign_keys"))
            (dolist (start '("ALTER TABLE a ADD CONSTRAINT c CHECK" "ALTER TABLE a ADD CHECK"
                             "ALTER TABLE \"a\" ADD/**/CONSTRAINT\"c\"CHECK"
                             "alter table main . a add -- c
check"))
              (let ((sql (format nil "~A ((SELECT count(*) + 1 FROM ~A))" start source)))
                (is eq :statement-refused (reason-of (lambda () (execute! connection sql)))
                    "~A" sql))))
          (is equal schema (schema-of path)))))))

(define-test the-table-that-an-alter-names-is-read-as-sqlite-reads-it
  ;; a STRICT table takes the column only when the statement is known to add one
  (dolist (names '(("\"add\"" "add") ("\"a b\"" "a b") ("\"a\"\"b\"" "a\"b") ("main.t" "t")
                   ("\"main\" . \"t\"" "t") ("main./* c */t" "t")
                   ("\"t ADD x\"" "t ADD x")))
    (destructuring-bind (spelled name) names
      (dolist (add '("ADD COLUMN x TEXT" "ADD x TEXT" "add \"check\" TEXT" "ADD/**/COLUMN x TEXT"))
        (with-alter-directory (directory)
          (let* ((create (format nil "CREATE TABLE ~A (y TEXT) STRICT" spelled))
                 (alter (format nil "ALTER TABLE ~A ~A" spelled add))
                 (check (format nil "ALTER TABLE ~A ADD CHECK ((SELECT 1 FROM pragma_quick_check('a', 'main')))"
                                spelled))
                 (path (make-database directory "names.db" (list create "CREATE TABLE a (n)"))))
            (with-connection (connection path :migration)
              (execute! connection (format nil "INSERT INTO ~A VALUES ('y')" spelled))
              (is eq :statement-refused (reason-of (lambda () (execute! connection check)))
                  "~A" check)
              (is eq nil (condition-of (lambda () (execute! connection alter))) "~A" alter)
              (is = 2 (query-value connection
                                   "SELECT count(*) FROM sqlite_schema WHERE type = 'table' AND name IN (?, 'a')"
                                   name)))))))))

(define-test the-kind-of-an-alter-that-cannot-be-read-has-no-pragma
  (dolist (case (list '("ALTER TABLE a ADD COLUMN x" :add-column) '("ALTER TABLE a ADD x" :add-column)
                      '("ALTER TABLE a ADD CONSTRAINT c CHECK (1)" :other)
                      '("ALTER TABLE a ADD CHECK (1)" :other) '("ALTER TABLE a RENAME TO b" :other)
                      '("ALTER TABLE a RENAME ADD TO b" :other)
                      '("ALTER TABLE [a] ADD x" :other) '("ALTER TABLE \"a ADD x" :other)
                      '("ALTER TABLE a$ ADD x" :other) '("ALTER TABLE" :other) '("ALTER" :other)
                      '("ALTER TABLE a.b.c ADD x" :other) '("ALTER VIEW a ADD x" :other)
                      '("ALTER TABLE `a` ADD x" :other) '("ALTER TABLE `a`` ADD y` ADD x" :other)
                      '("ALTER TABLE 'a' ADD x" :other) '("ALTER TABLE a ADD [x]" :other)
                      '("ALTER TABLE a ADD" :other) '("ALTER TABLE a ADD (x)" :other)
                      (list (format nil "ALTER TABLE ~C ADD x" (code-char #xE9)) :add-column)
                      (list (format nil "ALTER TABLE ~C ADD x" (code-char #x20AC)) :other)
                      '("SELECT 1" nil) '("" nil) '("\"ALTER\" TABLE a ADD x" nil)
                      ;; to SQLite the table is the one word before the second ADD
                      (list (format nil "ALTER TABLE a~CADD ADD CONSTRAINT c CHECK (1)" (code-char #xFEFF))
                            :other)))
    (is eq (second case) (konbini.lib.sqlite::%alter-kind (first case)) "~S" (first case))))

;;; The text that is read, and what SQLite makes of it. Where the two differ, a CHECK could pass
;;; for a column and have its quick_check run.

(defparameter *alter-hidden-select* "((SELECT count(*) FROM pragma_quick_check(~A, 'main')))"
  "The expression of a CHECK, which SQLite runs over the rows; its place is for the argument.")

(defun alter-tricky-tables ()
  "The schema of ALTER-FIXTURE, STRICT and with rows, and tables whose names look like an ADD."
  (append (migration-statements (alter-fixture t t))
          (mapcan (lambda (name)
                    (list (format nil "CREATE TABLE ~A (d TEXT)" name)
                          (format nil "INSERT INTO ~A VALUES ('a')" name)))
                  (list "[x ADD COLUMN y]" "[x\" ADD y]" "[x` ADD y]"
                        (format nil "[a~CADD]" (code-char #xA0))
                        (format nil "[a~CADD]" (code-char #xFEFF))))))

(define-test no-spelling-makes-a-check-pass-for-a-column
  (with-alter-directory (directory)
    (let ((path (make-database directory "tricky.db" (alter-tricky-tables)))
          (tab (code-char 11))
          (nbsp (code-char #xA0)))
      (with-connection (connection path :migration)
        (dolist (start (list
                        ;; SQLite takes a vertical tab after a blank for a blank
                        (format nil "ALTER TABLE a ADD ~CCHECK" tab)
                        (format nil "ALTER TABLE a ADD ~CCONSTRAINT q CHECK" tab)
                        (format nil "ALTER TABLE a ADD ~C CHECK" tab)
                        (format nil "ALTER ~CTABLE ~Ca ~CADD ~CCHECK" tab tab tab tab)
                        "ALTER TABLE \"x ADD COLUMN y\" ADD CONSTRAINT q CHECK"
                        "ALTER TABLE \"x ADD COLUMN y\" ADD CHECK"
                        "ALTER TABLE \"x\"\" ADD y\" ADD CHECK"
                        "ALTER TABLE `x`` ADD y` ADD CHECK"
                        (format nil "ALTER TABLE a~CADD ADD CHECK" nbsp)
                        (format nil "ALTER TABLE a~CADD ADD CHECK" (code-char #xFEFF))
                        ;; only a line feed ends this comment, and /*/ does not end itself
                        (format nil "ALTER TABLE a -- ~C ADD x~% ADD CHECK" #\Return)
                        "ALTER TABLE a /*/ ADD x */ ADD CHECK"
                        "ALTER TABLE a /* /* ADD x */ ADD CHECK"
                        "ALTER TABLE a ADD CHECK" "ALTER TABLE a ADD/**/CHECK"))
          (dolist (argument '("d" "100" "'a'"))
            (let ((sql (concatenate 'string start (format nil *alter-hidden-select* argument))))
              (is eq :statement-refused (reason-of (lambda () (execute! connection sql))) "~S" sql))))
        (execute! connection (format nil "ALTER TABLE a ADD ~Cx TEXT" tab))
        (is = 4 (length (raw-rows path "PRAGMA table_info(a)"))
            "a column after a vertical tab is one")))))

(defparameter *alter-sprinkles*
  (let ((controls (map 'vector (lambda (code) (string (code-char code)))
                       (append (alexandria:iota 31 :start 1) '(127 #xA0 #xFEFF)))))
    (list (cons 60 (vector " "))
          (cons 20 (vector (string #\Newline) (string #\Tab) (string #\Return) (string #\Page)))
          (cons 20 (vector "/**/" "/* ADD x */" "/*/ ADD x */" "/* /* ADD x */" "/***/"
                           (format nil "--~%") (format nil "-- ADD x~%")
                           (format nil "-- ~C ADD x~%" #\Return) (format nil "-- /*~%")))
          (cons 6 (vector (string (code-char 11))))
          (cons 4 controls)))
  "What may stand between two tokens, by weight. Never modified.")

(defun alter-draw-gap (source least)
  "A string of LEAST to three sprinkles; a space comes first in half of them."
  (apply #'concatenate 'string
         (if (zerop (draw-below source 2)) " " "")
         (mapcar (lambda (index)
                   (declare (ignore index))
                   (draw-choice source (draw-weighted source *alter-sprinkles*)))
                 (alexandria:iota (+ least (draw-below source (- 3 least)))))))

(defun alter-draw-check (source)
  "The tokens and gaps of an ALTER TABLE that adds a CHECK with a quick_check in it, a list of
strings."
  (flet ((gap (&optional (least 1)) (alter-draw-gap source least))
         (any (&rest choices) (draw-choice source choices)))
    (append
     (list (any "ALTER" "alter") (gap) (any "TABLE" "Table") (gap))
     (if (zerop (draw-below source 4)) (list (any "main" "\"main\"" "[main]") (gap 0) "." (gap 0)) '())
     (list (any "a" "A" "\"a\"" "[a]" "`a`" "'a'" "\"x ADD COLUMN y\"" "[x ADD COLUMN y]"
                "\"x\"\" ADD y\"" "`x`` ADD y`" (format nil "a~CADD" (code-char #xA0))
                (format nil "a~CADD" (code-char #xFEFF)))
           (gap) (any "ADD" "add") (gap))
     (if (zerop (draw-below source 2))
         (list (any "CONSTRAINT" "Constraint") (gap) (any "q" "\"q\"" "[q]" "x") (gap))
         '())
     (list (any "CHECK" "check" "Check") (gap 0)
           (format nil *alter-hidden-select* (any "d" "100" "'a'"))))))

(define-test no-check-however-it-is-written-is-given-a-quick-check
  (with-alter-directory (directory)
    (let ((path (make-database directory "fuzz.db" (alter-tricky-tables)))
          (parsed 0)
          (allowed? nil)
          (altered? nil))
      (with-connection (connection path :migration)
        (with-encapsulation ('konbini.lib.sqlite::%authorizer-verdict 'record
                             (lambda (function action &rest details)
                               (let ((verdict (apply function action details)))
                                 (when (= action 26) (setf altered? t))
                                 (when (and (= action 19) (zerop verdict)) (setf allowed? t))
                                 verdict)))
          (true (check-property
                 "no CHECK is given a quick_check" #'alter-draw-check
                 (lambda (&rest pieces)
                   (setf allowed? nil altered? nil)
                   (condition-of
                    (lambda ()
                      (execute! connection
                                (apply #'concatenate 'string (alexandria:flatten pieces)))))
                   ;; SQLite asks for the ALTER once it has read the statement and found the table
                   (when altered? (incf parsed))
                   (not allowed?))
                 :cases 3000))))
      (true (> parsed 1000) "SQLite read ~D of 3000 as an ALTER TABLE" parsed))))

(define-test a-column-that-a-migration-adds-runs-no-select-of-its-author
  ;; the reason why ADD COLUMN alone may have the pragma: SQLite refuses these before it runs one
  (with-alter-directory (directory)
    (let ((path (migrated-path directory (registry-of (alter-fixture t t))))
          (asked '()))
      (with-connection (connection path :migration)
        (with-encapsulation ('konbini.lib.sqlite::%authorizer-verdict 'record
                             (lambda (function action &rest details)
                               (push action asked)
                               (apply function action details)))
          (dolist (column '("DEFAULT ((SELECT 1 FROM pragma_quick_check('a', 'main')))"
                            "CHECK ((SELECT 1 FROM pragma_quick_check('a', 'main')))"
                            "CHECK (x IN (SELECT quick_check FROM pragma_quick_check('a', 'main')))"
                            "CHECK (x IN pragma_quick_check('a', 'main'))"
                            "CHECK (EXISTS (SELECT 1 FROM pragma_quick_check('a', 'main')))"
                            "GENERATED ALWAYS AS ((SELECT 1 FROM pragma_quick_check('a', 'main')))"))
            (let ((sql (format nil "ALTER TABLE a ADD COLUMN x TEXT ~A" column)))
              (is eq 'database-statement-failed
                  (type-of (condition-of (lambda () (execute! connection sql)))) "~A" sql)))
          (false (member 19 asked))
          ;; and the record does see SQLite's own
          (execute! connection "ALTER TABLE a ADD COLUMN x TEXT")
          (is = 1 (count 19 asked)))))))

(defparameter *alter-hidden-checks*
  '("WITH q AS (SELECT * FROM pragma_quick_check('a', 'main')) SELECT * FROM q"
    "CREATE TABLE z AS SELECT * FROM pragma_quick_check('a', 'main')"
    "INSERT INTO a (id, d, r) SELECT quick_check, 'x', 1 FROM pragma_quick_check('a', 'main')"
    "SELECT * FROM pragma_quick_check('a', 'main')")
  "Statements that are no ALTER and ask what SQLite asks in one. Never modified.")

(define-test no-other-statement-of-a-migration-runs-a-quick-check
  (dolist (sql *alter-hidden-checks*)
    (with-alter-directory (directory)
      (let ((path (migrated-path directory (registry-of (alter-fixture t t)))))
        (with-connection (connection path :migration)
          (is eq :statement-refused (reason-of (lambda () (execute! connection sql))) "~A" sql))))))

(define-test an-alter-in-a-migration-lends-nothing-to-the-next-statement
  (dolist (sql *alter-hidden-checks*)
    (with-alter-directory (directory)
      (let ((path (database-path-in directory "app.db"))
            (first (alter-fixture t t)))
        (check-failed-at
         (migrate-outcome path (registry-of first (fixture-migration
                                                   "0002-alter" "ALTER TABLE a ADD COLUMN x TEXT" sql)))
         "0002-alter" 1 'connection-misuse)
        (is equal '("0001-tables") (mapcar #'first (history-of path)))))))

(define-test a-temporary-table-of-the-librarys-is-altered-by-no-caller
  (with-alter-directory (directory)
    (let ((path (make-database directory)))
      (with-connection (connection path :migration)
        (let ((konbini.lib.sqlite::*library-statement?* t))
          (execute! connection "CREATE TEMP TABLE scratch (x, y)"))
        (dolist (sql '("ALTER TABLE scratch ADD COLUMN z" "ALTER TABLE temp.scratch RENAME TO other"
                       "ALTER TABLE scratch RENAME COLUMN x TO z" "ALTER TABLE scratch DROP COLUMN x"
                       "ALTER TABLE scratch ALTER COLUMN x SET NOT NULL"
                       "ALTER TABLE scratch ADD CONSTRAINT c CHECK (x > 1)"))
          (is eq :statement-refused (reason-of (lambda () (execute! connection sql))) "~A" sql))
        (is equal '(("CREATE TABLE scratch (x, y)"))
            (query-rows connection "SELECT sql FROM sqlite_temp_schema"))))))

;;; The verdict by itself, for questions no statement of a caller makes SQLite ask today

(defun alter-verdict (kind action &rest details)
  "The answer, :OK or :DENY, for ACTION with DETAILS, the third to the fifth argument of the
callback, each a string or NIL for NULL, while a migration runs an ALTER TABLE of KIND."
  (let ((pointers (mapcar (lambda (detail)
                            (if detail (cffi:foreign-string-alloc detail) (cffi:null-pointer)))
                          details)))
    (unwind-protect
         (let ((konbini.lib.sqlite::*migration-alter* kind))
           (ecase (apply #'konbini.lib.sqlite::%authorizer-verdict action pointers)
             (0 :ok)
             (1 :deny)))
      (mapc (lambda (pointer)
              (unless (cffi:null-pointer-p pointer) (cffi:foreign-string-free pointer)))
            pointers))))

(define-test inside-an-alter-only-the-questions-of-sqlite-are-allowed
  (dolist (case '((:add-column 19 "quick_check" "a" "main")
                  (:other 23 "sqlite_temp_master" "sql" "temp")
                  (:other 23 "sqlite_temp_master" "tbl_name" "temp")))
    (dolist (kind '(nil :add-column :other))
      (is eq (if (eq kind (first case)) :ok :deny) (apply #'alter-verdict kind (rest case))
          "~S ~S" kind case)))
  (dolist (question '((19 "integrity_check" "a" "main") (19 "writable_schema" "a" "main")
                      (19 "foreign_key_check" "a" "main")
                      (19 "quick_check2" "a" "main") (19 "quick" "a" "main") (19 nil "a" "main")
                      (19 "quick_check" nil "main") (19 "quick_check" "a" nil)
                      (19 "quick_check" "a" "temp") (19 "quick_check" "a" "other")
                      (23 "scratch" "sql" "temp") (23 "sqlite_master" "sql" "temp")
                      (23 nil "sql" "temp") (23 "sqlite_temp_master" "rootpage" "temp")
                      (23 "sqlite_temp_master" "name" "temp") (23 "sqlite_temp_master" "type" "temp")
                      (23 "sqlite_temp_master" nil "temp")
                      (18 "sqlite_temp_master" nil "temp") (9 "sqlite_temp_master" nil "temp")
                      (1 "i" "a" "temp") (2 "scratch" nil "temp") (26 "temp" "scratch" nil)
                      (26 "temp" "scratch" "x")
                      (3 "i" "a" "temp") (4 "t" nil "temp") (5 "g" "a" "temp") (6 "v" nil "temp")
                      (7 "g" "a" "temp") (8 "v" nil "temp") (10 "i" "a" "temp") (11 "t" nil "temp")
                      (12 "i" "a" "temp") (13 "t" nil "temp") (14 "g" "a" "temp") (15 "v" nil "temp")
                      (16 "g" "a" "temp") (17 "v" nil "temp")
                      (22 "BEGIN" nil nil) (24 "f" nil nil) (25 "o" nil nil) (32 "BEGIN" "s" nil)))
    (dolist (kind '(:add-column :other))
      (is eq :deny (apply #'alter-verdict kind question) "~S ~S" kind question))))
