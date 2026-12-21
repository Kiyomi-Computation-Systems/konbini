;;;; Shared ground for the deletion-fence spike: the package, the environment
;;;; (where the three database files are, which participants the build
;;;; contains, the source of operation IDs), SQLite helpers, the two schemas,
;;;; and the example mechanism. INTERFACES.org describes all of it.

(defpackage #:deletion-fence
  (:use #:common-lisp)
  (:import-from #:serapeum #:nlet))

(in-package #:deletion-fence)

;;; Conditions.

(define-condition expectation-failed (error)
  ((what :initarg :what :reader expectation-failed-what))
  (:report (lambda (condition stream)
             (format stream "expected ~S" (expectation-failed-what condition)))))

(define-condition unknown-participant (error)
  ((id :initarg :id :reader unknown-participant-id))
  (:report (lambda (condition stream)
             (format stream "no participant ~S" (unknown-participant-id condition)))))

;;; The environment.

(defparameter *participants* '("archives" "reader")
  "Every participant ID the spike knows, in ascending ID order. A build
contains some of them.")

(defstruct (env (:copier nil))
  "DIRECTORY holds koseki.db and one <participant>.db per participant whose
file exists. BUILD is the list of participant IDs the running build contains,
in ascending order. NEXT-ID is the number of the next operation ID; it lives
outside every database, as a UUID source does, so restoring a database never
makes an ID come back."
  (directory nil :read-only t)
  (build *participants*)
  (next-id 1))

(defun koseki-path (env)
  (merge-pathnames "koseki.db" (env-directory env)))

(defun participant-path (env participant)
  (unless (member participant *participants* :test #'string=)
    (error 'unknown-participant :id participant))
  (merge-pathnames (format nil "~A.db" participant) (env-directory env)))

(defun in-build? (env participant)
  (and (member participant (env-build env) :test #'string=) t))

(defun next-operation-id! (env)
  "A new deletion operation ID, never returned before in this run."
  (prog1 (format nil "op-~4,'0D" (env-next-id env))
    (incf (env-next-id env))))

;;; SQLite. One connection per step, journal in the file's directory, no
;;; fsync: the spike tests the rule, not durability (spike 1 did that).

(defun call-with-db (path function)
  (let ((db (sqlite:connect (namestring path))))
    (unwind-protect
         (progn (sqlite:execute-non-query db "PRAGMA synchronous=OFF")
                (sqlite:execute-non-query db "PRAGMA journal_mode=MEMORY")
                (funcall function db))
      (sqlite:disconnect db))))

(defmacro with-db ((db path) &body body)
  "Run BODY with DB connected to the file at PATH. The file is created if it
is absent: test for it first with PROBE-FILE when that matters."
  `(call-with-db ,path (lambda (,db) ,@body)))

(defun call-with-transaction (db function)
  (sqlite:execute-non-query db "BEGIN IMMEDIATE")
  (let ((committed? nil))
    (unwind-protect
         (multiple-value-prog1 (funcall function)
           (sqlite:execute-non-query db "COMMIT")
           (setf committed? t))
      (unless committed?
        (sqlite:execute-non-query db "ROLLBACK")))))

(defmacro with-transaction ((db) &body body)
  "Run BODY in one BEGIN IMMEDIATE transaction on DB. It commits when BODY
returns and rolls back on a non-local exit. Returns BODY's values."
  `(call-with-transaction ,db (lambda () ,@body)))

(defun rows (db sql &rest parameters)
  "Every result row of SQL, each a list."
  (apply #'sqlite:execute-to-list db sql parameters))

(defun one (db sql &rest parameters)
  "The first column of the first row, or NIL."
  (apply #'sqlite:execute-single db sql parameters))

(defun run! (db sql &rest parameters)
  (apply #'sqlite:execute-non-query db sql parameters))

;;; Schemas. The driver's checks read these tables directly, so their names
;;; and columns are fixed here and nowhere else.

(defparameter *koseki-schema*
  '("create table accounts (
       subject text primary key,
       state text not null check (state in ('active', 'disabled', 'deletion-pending')))"
    "create table operations (
       id text primary key,
       subject text not null unique,
       state text not null check (state in ('pending', 'completed')),
       trigger text not null check (trigger in ('administrator', 'owner', 'reconciliation')))"
    "create table operation_participants (
       operation text not null references operations (id),
       participant text not null,
       status text not null check (status in ('unacknowledged', 'acknowledged', 'not-in-build')),
       primary key (operation, participant))"
    "create table tombstones (
       subject text primary key,
       operation text not null)")
  "A deleted account has no accounts row: KAC-08 removes it and leaves the
tombstone.")

(defparameter *participant-schema*
  '("create table data (
       subject text not null,
       payload text not null,
       primary key (subject, payload))"
    "create table receipts (
       subject text primary key,
       operation text not null)"))

(defun create-file! (path schema)
  "Create the database file at PATH with SCHEMA. PATH must not exist."
  (with-db (db path)
    (with-transaction (db)
      (dolist (statement schema)
        (run! db statement))))
  path)

;;; Files as values: a backup is the file's bytes, and a restore writes them
;;; back, which is what ADR 0005's restore does to one database.

(defun file-bytes (path)
  "The bytes of the file at PATH, or NIL when it is absent."
  (when (probe-file path)
    (with-open-file (stream path :element-type '(unsigned-byte 8))
      (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
        (read-sequence bytes stream)
        bytes))))

(defun put-file-bytes! (path bytes)
  "Make the file at PATH hold BYTES; remove it when BYTES is NIL."
  (if bytes
      (with-open-file (stream path :element-type '(unsigned-byte 8)
                                   :direction :output :if-exists :supersede)
        (write-sequence bytes stream))
      (when (probe-file path) (delete-file path)))
  path)

(defun table-content (path tables)
  "The rows of TABLES in the file at PATH, each table sorted: a value that is
equal for two files with the same content. :ABSENT when there is no file."
  (if (not (probe-file path))
      :absent
      (with-db (db path)
        (mapcar (lambda (table)
                  (cons table
                        (sort (mapcar #'prin1-to-string
                                      (rows db (format nil "select * from ~A" table)))
                              #'string<)))
                tables))))

;;; Examples: small checks of one rule each, run by run.lisp.

(defvar *examples* '()
  "Entries (file rule title function), newest first.")

(defmacro define-example (file rule title &body body)
  "Define a check of RULE (an ID from the model, such as \"DEL-03\"), listed
under FILE. BODY runs with ENV bound to a fresh environment in an empty
directory; it passes when it returns without an error. Use EXPECT."
  `(push (list ,file ,rule ,title (lambda (env) (declare (ignorable env)) ,@body t))
         *examples*))

(defmacro expect (form)
  `(unless ,form (error 'expectation-failed :what ',form)))
