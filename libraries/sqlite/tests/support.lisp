(in-package #:konbini.lib.sqlite.tests)

;;;; Helpers shared by the test files: temporary directories and fixture
;;;; registries. Each builder adds what its tests need.

(defun call-with-temporary-directory (function)
  "Call FUNCTION with the native namestring, ending in a slash, of a new
empty directory, and remove the directory and everything in it afterwards."
  (let* ((base (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "konbini-sqlite-~36R-~36R/"
                                         (get-universal-time) (random (expt 36 8)
                                                                      (make-random-state t)))
                                 (uiop:temporary-directory))))
         (directory (ensure-directories-exist base)))
    (unwind-protect (funcall function (sb-ext:native-namestring directory))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defmacro with-temporary-directory ((directory) &body body)
  "BODY with DIRECTORY bound as CALL-WITH-TEMPORARY-DIRECTORY gives it."
  `(call-with-temporary-directory (lambda (,directory) ,@body)))

(defvar *reused-directories* (make-hash-table :test 'equal)
  "The directory of each name that CALL-WITH-REUSED-DIRECTORY was given. It changes as tests run.")

(defun %make-reused-directory (name)
  "A new directory for NAME, removed when the process exits."
  (let ((directory (ensure-directories-exist
                    (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "konbini-sqlite-~A-~36R-~36R/" name
                                              (get-universal-time)
                                              (random (expt 36 8) (make-random-state t)))
                                      (uiop:temporary-directory))))))
    (push (lambda ()
            (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))
          sb-ext:*exit-hooks*)
    directory))

(defun call-with-reused-directory (name function)
  "As CALL-WITH-TEMPORARY-DIRECTORY, but every call with NAME gives the same directory, which
holds no database, log or other file of an earlier call. Its lock files stay: the library keeps
one lock descriptor for each path for the life of the process, so a test file that makes hundreds
of databases must not give each a path of its own. Not for two calls at once, or one inside
another."
  (let ((directory (or (gethash name *reused-directories*)
                       (setf (gethash name *reused-directories*) (%make-reused-directory name)))))
    (dolist (file (uiop:directory-files directory))
      (unless (equal "lock" (pathname-type file))
        (delete-file file)))
    (funcall function (sb-ext:native-namestring directory))))

;;; Migrations and the lock

(defun octet-vector (&rest octets)
  "A fresh vector of unsigned bytes holding OCTETS."
  (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets))

(defun hex-of (octets)
  "OCTETS, a vector of bytes, as lower-case hexadecimal, built here and not by
the code under test."
  (string-downcase (format nil "~{~2,'0X~}" (coerce octets 'list))))

(defun sha256-hex (octets)
  "The SHA-256 of OCTETS as lower-case hexadecimal, through the same
Ironclad call as the library but with hexadecimal made here."
  (hex-of (ironclad:digest-sequence :sha256 octets)))

(defun fixture-migration (id &rest statements)
  "The migration ID with STATEMENTS and its true digest."
  (make-migration id statements (compute-migration-digest id statements)))

(defun fixture-registry (&optional (count 3))
  "A registry of COUNT migrations with identifiers 0001-m1, 0002-m2, ..."
  (make-registry "fixture"
                 (fixture-migrations count)))

(defun fixture-migrations (count)
  "COUNT fixture migrations, numbered from 1."
  (mapcar (lambda (number)
            (fixture-migration (format nil "~4,'0D-m~D" number number)
                               (format nil "CREATE TABLE t~D (x)" number)))
          (alexandria:iota count :start 1)))

(defun applied-of (registry &optional (count (length (registry-migrations registry))))
  "The (id . checksum) pairs of the first COUNT migrations of REGISTRY."
  (mapcar (lambda (migration) (cons (migration-id migration) (migration-digest migration)))
          (subseq (registry-migrations registry) 0 count)))

;;; Connections and pools

(cffi:defcfun ("chmod" %chmod) :int
  (path :string) (mode :int))

(defun running-as-root? ()
  "True when this process is root, for whom file modes grant nothing."
  (zerop (sb-unix:unix-getuid)))

(defun database-path-in (directory name)
  "The path of the file NAME in DIRECTORY."
  (concatenate 'string directory name))

(defun make-database (directory &optional (name "app.db") (statements '()))
  "Create the database NAME in DIRECTORY through a :MIGRATION connection,
run STATEMENTS on it, close it and return the path."
  (let* ((path (database-path-in directory name))
         (connection (open-connection! path :migration)))
    (unwind-protect (mapc (lambda (sql) (execute! connection sql)) statements)
      (close-connection! connection))
    path))

(defparameter *items-schema*
  '("CREATE TABLE items (id INTEGER PRIMARY KEY, label TEXT UNIQUE, qty INTEGER)")
  "One table for the tests that need rows.")

(defparameter *family-schema*
  '("CREATE TABLE parent (id INTEGER PRIMARY KEY)"
    "CREATE TABLE child (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id))")
  "A foreign key.")

(defmacro with-connection ((variable path role) &body body)
  "BODY with VARIABLE bound to an open connection, closed afterwards."
  `(let ((,variable (open-connection! ,path ,role)))
     (unwind-protect (progn ,@body)
       (close-connection! ,variable))))

(defun raw-handle (connection)
  "The cl-sqlite handle of CONNECTION, for the tests that must go round the
library."
  (konbini.lib.sqlite::connection-handle connection))

(defun raw-execute (connection sql &rest parameters)
  "Run SQL on CONNECTION's binding handle directly, as the library's own
statement: the authorizer of the connection is told so, because a test that
goes round the library has no other way to run a pragma or a transaction."
  (let ((konbini.lib.sqlite::*library-statement?* t))
    (apply #'sqlite:execute-non-query (raw-handle connection) sql parameters)))

(defun unfiltered-reason-of (connection sql &optional library?)
  "The reason of the CONNECTION-MISUSE that SQL gives when it goes straight to
the internal statement runner, past the text filter, so that only SQLite's
authorizer judges it; NIL when no such condition is signalled. LIBRARY? is
whether it runs as the library's own statement."
  (reason-of (lambda ()
               (konbini.lib.sqlite::with-connection-guard (connection)
                 (konbini.lib.sqlite::%exec connection sql '() nil
                                            :library? library?)))))

(declaim (notinline subtract-doubles))
(defun subtract-doubles (a b)
  (- a b))

(defun nan-double ()
  "A quiet NaN, made with the float traps masked."
  (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
    (let ((infinity sb-ext:double-float-positive-infinity))
      (subtract-doubles infinity infinity))))

(defun condition-of (function)
  "The DATABASE-ERROR that calling FUNCTION signals, or NIL."
  (handler-case (progn (funcall function) nil)
    (database-error (condition) condition)))

(defun reason-of (function)
  "The reason of the CONNECTION-MISUSE or DATABASE-UNAVAILABLE that
FUNCTION signals, or NIL."
  (let ((condition (condition-of function)))
    (typecase condition
      (connection-misuse (connection-misuse-reason condition))
      (database-unavailable (database-unavailable-reason condition))
      (t nil))))

(defun call-timed (function)
  "Call FUNCTION; return its first value and the milliseconds it took."
  (let ((start (get-internal-real-time)))
    (let ((result (funcall function)))
      (values result (floor (* 1000 (- (get-internal-real-time) start))
                            internal-time-units-per-second)))))

(defun spawn (function)
  "A thread that calls FUNCTION and ends with (:OK value) or (:ERROR condition)."
  (sb-thread:make-thread
   (lambda ()
     (handler-case (list :ok (funcall function))
       (error (condition) (list :error condition))))))

(defparameter *wait-limit-seconds* 30
  "How long a test waits for another thread before it fails: a regression
that deadlocks then fails in seconds and not at the limit of the CI job.")

(defun wait-for (semaphore)
  "Wait for SEMAPHORE up to *WAIT-LIMIT-SECONDS*; true when it was signalled.
For a spawned thread, which asserts nothing: when it gives up it goes on and
the thread that joins it fails."
  (and (sb-thread:wait-on-semaphore semaphore :timeout *wait-limit-seconds*) t))

(defun await (semaphore what)
  "Wait for SEMAPHORE up to *WAIT-LIMIT-SECONDS*. Fail an assertion naming
WHAT when the time is up. True when the semaphore was signalled. For the
test's own thread."
  (let ((signalled (wait-for semaphore)))
    (true signalled "no signal of ~A within ~D seconds" what *wait-limit-seconds*)
    signalled))

(defun join-outcome (thread)
  "Join THREAD up to *WAIT-LIMIT-SECONDS*. Return its value and :ENDED, or
NIL and :ABNORMAL when it ended without a value (it was aborted or
terminated), or NIL and :TIMED-OUT when it is still running."
  (let* ((none (list :none))
         (result (sb-thread:join-thread thread :timeout *wait-limit-seconds* :default none)))
    (cond ((not (eq result none)) (values result :ended))
          ((sb-thread:thread-alive-p thread) (values nil :timed-out))
          (t (values nil :abnormal)))))

(defun join-within (thread what &optional (default :timed-out))
  "Join THREAD up to *WAIT-LIMIT-SECONDS*. Fail an assertion naming WHAT and
return DEFAULT when the time is up or the thread ended abnormally; the
message says which."
  (multiple-value-bind (result outcome) (join-outcome thread)
    (ecase outcome
      (:ended result)
      (:timed-out
       (true nil "~A did not end within ~D seconds" what *wait-limit-seconds*)
       default)
      (:abnormal
       (true nil "~A ended abnormally, without a result" what)
       default))))

(defun finish (thread)
  "Join THREAD, a SPAWN result, and return its list; (:TIMED-OUT) when it
does not end within *WAIT-LIMIT-SECONDS*."
  (join-within thread "a test thread" (list :timed-out)))

(defmacro with-encapsulation ((name tag function) &body body)
  "BODY with the function NAME wrapped by FUNCTION, which takes the wrapped
function and the arguments, for the tests that must make an internal step
fail. Removed again however BODY leaves."
  `(progn (sb-int:encapsulate ,name ,tag ,function)
          (unwind-protect (progn ,@body)
            (sb-int:unencapsulate ,name ,tag))))

(defun wait-until (predicate &optional (seconds 20))
  "Wait until PREDICATE is true, polling a state another thread makes
visible; true when it became true within SECONDS."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (serapeum:nlet poll ()
      (cond ((funcall predicate) t)
            ((> (get-internal-real-time) deadline) nil)
            (t (sleep 0.001) (poll))))))

(defun directory-empty? (directory)
  "True when DIRECTORY, a native namestring, holds no file and no directory."
  (let ((pathname (uiop:ensure-directory-pathname directory)))
    (and (null (uiop:directory-files pathname))
         (null (uiop:subdirectories pathname)))))

(defun report-of (condition)
  "The printed report of CONDITION."
  (princ-to-string condition))

(defun text-contains? (needle text)
  "True when NEEDLE occurs in TEXT."
  (and (search needle text) t))

(defun text-without (part text)
  "TEXT with every occurrence of PART, a string that is not empty, left out."
  ;; The loop below would never get past an empty part.
  (assert (plusp (length part)) () "text-without: the part is empty")
  (with-output-to-string (stream)
    (serapeum:nlet next ((start 0))
      (let ((found (search part text :start2 start)))
        (cond (found
               (write-string text stream :start start :end found)
               (next (+ found (length part))))
              (t (write-string text stream :start start)))))))

(defmacro ignore-errors-for-test (&body body)
  "BODY, and a DATABASE-ERROR it signals is the expected outcome."
  `(handler-case (progn ,@body)
     (database-error () nil)))

;;; Runner, verification and backup

(defparameter *stamp* "2026-12-21T10:00:00Z"
  "The applied-at the runner tests give.")

(defparameter *revision* "rev-test"
  "The application revision the runner tests give.")

(defun migrate-at! (path registry &key (stamp *stamp*) (revision *revision*))
  "Take the lock of the database at PATH (its directory must be this test's
own) and MIGRATE-DATABASE! it with a clock that always answers STAMP."
  (migrate-database! (acquire-database-lock! path) registry
                     (lambda () stamp) revision))

(defun read-octets (name)
  "The whole file NAME as a vector of octets, or NIL when it does not exist."
  (with-open-file (stream name :element-type '(unsigned-byte 8) :if-does-not-exist nil)
    (and stream
         (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
           (read-sequence octets stream)
           octets))))

(defun write-octets! (name octets)
  "Replace the contents of the file NAME with OCTETS."
  (with-open-file (stream name :element-type '(unsigned-byte 8) :direction :output
                               :if-exists :supersede)
    (write-sequence octets stream))
  name)

(defun copy-main-file! (from to)
  "A plain copy of the one file FROM to TO."
  (write-octets! to (read-octets from)))

(defun raw-connect (path)
  "A raw cl-sqlite connection to PATH, for tests that go round the library."
  (sqlite:connect path))

(defmacro with-raw-connection ((variable path) &body body)
  "BODY with VARIABLE a raw connection to PATH, disconnected afterwards."
  `(let ((,variable (raw-connect ,path)))
     (unwind-protect (progn ,@body)
       (sqlite:disconnect ,variable))))

(defun raw-rows (path sql)
  "The rows SQL gives on a raw connection to PATH, opened and closed here."
  (with-raw-connection (raw path)
    (sqlite:execute-to-list raw sql)))

(defun raw-run! (path &rest statements)
  "Run STATEMENTS on a raw connection to PATH."
  (with-raw-connection (raw path)
    (mapc (lambda (sql) (sqlite:execute-non-query raw sql)) statements)))

(defun schema-of (path)
  "What sqlite_schema holds, in a fixed order."
  (raw-rows path "SELECT type, name, tbl_name, sql FROM sqlite_schema ORDER BY name"))

(defun history-of (path)
  "The rows of schema_migrations in insertion order."
  (raw-rows path "SELECT id, checksum, applied_at, application_revision FROM schema_migrations ORDER BY rowid"))

(defun table-names-of (path)
  "The names of the tables of the database at PATH, sorted."
  (mapcar #'first (raw-rows path "SELECT name FROM sqlite_schema WHERE type = 'table' ORDER BY name")))

(defun open-descriptors-of (path)
  "The descriptors of this process open on the database file PATH or its
-wal or -shm companion. PATH's directory must be given resolved."
  (mapcan (lambda (name) (descriptors-at name))
          (list path (concatenate 'string path "-wal") (concatenate 'string path "-shm"))))

(defun directory-names (directory)
  "The sorted file names (name and type) in DIRECTORY, a native namestring."
  (sort (mapcar (lambda (pathname) (file-namestring pathname))
                (uiop:directory-files (uiop:ensure-directory-pathname directory)))
        #'string<))

(defun registry-of (&rest migrations)
  "The registry of the fixture service with MIGRATIONS."
  (make-registry "fixture" migrations))

(defun family-registry ()
  "A registry with the table parent and eight tables with a foreign key to
it, created in an order that is neither alphabetical nor the order in which
SQLite's foreign_key_check lists them, so that sorting matters; child has a
note column."
  (registry-of
   (fixture-migration
    "0001-family"
    "CREATE TABLE child (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id), note TEXT)"
    "CREATE TABLE tango (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id))"
    "CREATE TABLE alpha (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id))"
    "CREATE TABLE mike (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id))"
    "CREATE TABLE bravo (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id))"
    "CREATE TABLE zulu (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id))"
    "CREATE TABLE charlie (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id))"
    "CREATE TABLE kilo (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id))"
    "CREATE TABLE delta (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id))"
    "CREATE TABLE zeta (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES parent (id))"
    "CREATE TABLE parent (id INTEGER PRIMARY KEY)")))

(defun items-registry ()
  "A registry with one table of rows, items."
  (registry-of
   (fixture-migration "0001-items"
                      "CREATE TABLE items (id INTEGER PRIMARY KEY, label TEXT UNIQUE, qty INTEGER)")))

(defun migrated-path (directory registry &optional (name "app.db"))
  "Migrate a database NAME in DIRECTORY to REGISTRY and return its path."
  (let ((path (database-path-in directory name)))
    (migrate-at! path registry)
    path))

(defun sub-directory (directory name)
  "The native namestring, ending in a slash, of the new directory NAME in DIRECTORY."
  (let ((made (concatenate 'string directory name "/")))
    (ensure-directories-exist (sb-ext:parse-native-namestring made nil *default-pathname-defaults*
                                                              :as-directory t))
    made))

(defun runner-mismatch-of (path registry)
  "The MIGRATION-HISTORY-MISMATCH that MIGRATE-DATABASE! of PATH signals, or NIL."
  (handler-case (progn (migrate-at! path registry) nil)
    (migration-history-mismatch (condition) condition)))

(defun filled-items-database (directory &key (rows 400) (name "app.db"))
  "A migrated database NAME holding an items table with ROWS rows, label-0001 on."
  (let ((path (migrated-path directory (items-registry) name)))
    (with-connection (connection path :worker)
      (with-write-transaction (connection)
        (dotimes (index rows)
          (execute! connection "INSERT INTO items (label, qty) VALUES (?, ?)"
                    (format nil "label-~4,'0D-padding-padding-padding" (1+ index)) index))))
    path))

(defun item-labels (path)
  "The labels of the items of the database at PATH, read through a :verifier."
  (with-connection (connection path :verifier)
    (mapcar #'first (query-rows connection "SELECT label FROM items ORDER BY id"))))

(defun check-clean-report-text (report)
  "True when the printed forms of REPORT, a condition, hold no SQL keyword."
  (notany (lambda (word) (search word (report-of report)))
          '("CREATE" "INSERT" "SELECT" "PRAGMA" "schema_migrations (")))

(defun string-octets (string)
  "STRING in UTF-8 as a vector of octets, made here and not by the code under test."
  (sb-ext:string-to-octets string :external-format :utf-8))
