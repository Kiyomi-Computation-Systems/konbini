(in-package #:konbini.lib.sqlite)

;;;; The stable persistence conditions (ADR 0005). No condition holds or
;;;; reports SQL text, a bound value, a row, or the message text of SQLite:
;;;; a report names a path, an identifier or a keyword, nothing else.

(define-condition database-error (error)
  ((path :initarg :path :initform nil :reader database-error-path
         :documentation "The database path as a string, or NIL."))
  (:documentation "The parent of every condition of this library."))

(define-condition sqlite-runtime-unsupported (database-error)
  ((version :initarg :version :reader sqlite-runtime-unsupported-version))
  (:report (lambda (condition stream)
             (format stream "The loaded SQLite, version ~A, lacks the WAL-reset fix."
                     (sqlite-runtime-unsupported-version condition))))
  (:documentation "The loaded SQLite library is not a release ADR 0005 accepts."))

(define-condition database-unavailable (database-error)
  ((reason :initarg :reason :reader database-unavailable-reason
           :documentation "One of :ABSENT (no file where one is required, or
no directory to hold it), :READ-ONLY (the file or its directory cannot be
written; this holds for every role), :ORPHAN-LOG (the file is to be created
and a -wal already stands beside its place; to put the main file back beside it
keeps the log, and SQLite reads its commits again; to move the log away keeps
it as a file, and a new database begins without its commits; the command
`restore --confirm` puts a backup in the database's place and destroys the
log), :NOT-A-DATABASE (SQLite refuses the file, or it is corrupt at open),
:CANNOT-OPEN (any other failure to open)."))
  (:report (lambda (condition stream)
             (format stream "The database ~A is unavailable (~(~A~))."
                     (database-error-path condition)
                     (database-unavailable-reason condition)))))

(define-condition database-setting-rejected (database-error)
  ((setting :initarg :setting :reader database-setting-rejected-setting
            :documentation "One of :JOURNAL-MODE, :FOREIGN-KEYS, :BUSY-TIMEOUT,
:SYNCHRONOUS, :CHECKPOINT-ON-CLOSE."))
  (:report (lambda (condition stream)
             (format stream "The database ~A did not take the setting ~(~A~)."
                     (database-error-path condition)
                     (database-setting-rejected-setting condition)))))

(define-condition database-busy (database-error) ()
  (:report (lambda (condition stream)
             (format stream "The database ~A is locked by another connection."
                     (database-error-path condition))))
  (:documentation "SQLite answered busy (SQLITE_BUSY, 5): a lock was not had
within the connection's busy timeout, or could not be waited for at all.
SQLite's locked (SQLITE_LOCKED, 6) is not this: %SIGNAL-FOR-CODE, in
connection.lisp, makes it a DATABASE-STATEMENT-FAILED with the code :LOCKED."))

(define-condition database-constraint-violation (database-error) ()
  (:report (lambda (condition stream)
             (format stream "A statement on ~A violated a constraint."
                     (database-error-path condition)))))

(define-condition database-statement-failed (database-error)
  ((code :initarg :code :reader database-statement-failed-code
         :documentation "The SQLite result code as a keyword, such as :ERROR
or :CORRUPT, or :TEXT-ENCODING when stored text is not valid UTF-8."))
  (:report (lambda (condition stream)
             (format stream "A statement on ~A failed (~(~A~))."
                     (database-error-path condition)
                     (database-statement-failed-code condition))))
  (:documentation "Any failure of a statement that is neither busy nor a
constraint violation."))

(define-condition connection-misuse (database-error)
  ((reason :initarg :reason :reader connection-misuse-reason
           :documentation "One of :CLOSED (the connection is closed),
:CONCURRENT-USE (another thread is inside a call on it), :WRITE-INSIDE-READ
(a write transaction, or a statement that writes, inside a read
transaction), :TRANSACTION-STATEMENT (BEGIN, COMMIT, END, ROLLBACK,
SAVEPOINT, RELEASE, ATTACH, DETACH, PRAGMA, VACUUM or EXPLAIN given to
EXECUTE! or a query function), :STATEMENT-REFUSED (a statement SQLite's
authorizer refuses to calling code: transaction control, a pragma in any form,
attaching, a temporary table, index, view or trigger, or, outside a migration, an
ALTER TABLE for which SQLite needs one of these), :TRANSACTION-ENDED (SQLite ended the transaction of the
enclosing form by itself, and a further statement was given inside the
form), :PARAMETER (the SQL is not a string, or a parameter is of a type
that cannot be bound, an integer outside 64 bits, a double-float that is
not finite, a string holding a NUL or a surrogate character, SQL holding a
NUL, or a number of parameters other than the statement's), :IN-TRANSACTION
(TRUNCATE-LOG! inside a transaction), :ROLE (TRUNCATE-LOG! on a connection
whose role does not write)."))
  (:report (lambda (condition stream)
             (format stream "A connection to ~A was misused (~(~A~))."
                     (database-error-path condition)
                     (connection-misuse-reason condition))))
  (:documentation "The calling code broke the connection contract. It is a
programming error, not a state of the database."))

(define-condition database-pool-exhausted (database-error) ()
  (:report (lambda (condition stream)
             (format stream "No connection to ~A came free within the checkout timeout."
                     (database-error-path condition)))))

(define-condition database-pool-closed (database-error) ()
  (:report (lambda (condition stream)
             (format stream "The pool of ~A is closed."
                     (database-error-path condition)))))

(define-condition migration-registry-invalid (database-error)
  ((reason :initarg :reason :reader migration-registry-invalid-reason
           :documentation "One of :ID-SYNTAX, :NOT-INCREASING, :NO-STATEMENT,
:EMPTY-STATEMENT, :DIGEST-SYNTAX, :DIGEST-MISMATCH.")
   (id :initarg :id :initform nil :reader migration-registry-invalid-id))
  (:report (lambda (condition stream)
             (format stream "The migration registry is invalid at ~A (~(~A~))."
                     (migration-registry-invalid-id condition)
                     (migration-registry-invalid-reason condition)))))

(define-condition migration-fragment-invalid (database-error)
  ((reason :initarg :reason :reader migration-fragment-invalid-reason
           :documentation "One of :NAME, :NO-VERSION, :VERSION-NUMBER,
:NO-STATEMENT, :EMPTY-STATEMENT, :DUPLICATE-STATEMENT, :UNKNOWN-VERSION.")
   (fragment :initarg :fragment :initform nil
             :reader migration-fragment-invalid-fragment
             :documentation "The name of the fragment, or NIL for :NAME.")
   (version :initarg :version :initform nil
            :reader migration-fragment-invalid-version
            :documentation "The version as it was given, or NIL."))
  (:report (lambda (condition stream)
             (format stream "The migration fragment ~A is invalid at version ~A (~(~A~))."
                     (migration-fragment-invalid-fragment condition)
                     (migration-fragment-invalid-version condition)
                     (migration-fragment-invalid-reason condition))))
  (:documentation "A library published a fragment that is none, or a service
asked a fragment for a version it does not have."))

(define-condition migration-history-mismatch (database-error)
  ((reason :initarg :reason :reader migration-history-mismatch-reason
           :documentation "One of :NO-HISTORY (tables but no history),
:UNKNOWN-ID, :GAP, :OUT-OF-ORDER, :DUPLICATE, :CHECKSUM, :MALFORMED (the
history table has not the shape the runner creates).")
   (id :initarg :id :initform nil :reader migration-history-mismatch-id))
  (:report (lambda (condition stream)
             (format stream "The migration history of ~A does not match the registry at ~A (~(~A~))."
                     (database-error-path condition)
                     (migration-history-mismatch-id condition)
                     (migration-history-mismatch-reason condition)))))

(define-condition migration-locked (database-error) ()
  (:report (lambda (condition stream)
             (format stream "Another writer held ~A for the whole busy timeout; nothing was migrated."
                     (database-error-path condition)))))

(define-condition migration-failed (database-error)
  ((id :initarg :id :reader migration-failed-id)
   (statement-index :initarg :statement-index :reader migration-failed-statement-index
                    :documentation "The zero-based index of the statement
that failed, or NIL when the history row could not be written.")
   (cause :initarg :cause :reader migration-failed-cause
          :documentation "The type name of the DATABASE-ERROR that stopped
it, a symbol."))
  (:report (lambda (condition stream)
             (format stream "Migration ~A of ~A failed and was rolled back (~(~A~))."
                     (migration-failed-id condition)
                     (database-error-path condition)
                     (migration-failed-cause condition)))))

(define-condition database-lock-held (database-error) ()
  (:report (lambda (condition stream)
             (format stream "Another process holds the lock of the database ~A."
                     (database-error-path condition)))))

(define-condition database-lock-unavailable (database-error)
  ((errno :initarg :errno :reader database-lock-unavailable-errno
          :documentation "The errno of the failed open or flock, an integer."))
  (:report (lambda (condition stream)
             (format stream "The lock file of the database ~A cannot be opened or locked (errno ~D)."
                     (database-error-path condition)
                     (database-lock-unavailable-errno condition))))
  (:documentation "A storage failure, not a held lock."))

(define-condition backup-destination-exists (database-error) ()
  (:report (lambda (condition stream)
             (format stream "The backup destination ~A already exists."
                     (database-error-path condition))))
  (:documentation "PATH is the destination."))

(define-condition backup-failed (database-error)
  ((cause :initarg :cause :reader backup-failed-cause
          :documentation "The type name of the DATABASE-ERROR that stopped
the copy, :VERIFICATION when the copy did not verify, or :STORAGE when it
could not be synced."))
  (:report (lambda (condition stream)
             (format stream "The backup to ~A failed and was removed (~(~A~))."
                     (database-error-path condition)
                     (backup-failed-cause condition))))
  (:documentation "PATH is the destination."))

(define-condition restore-failed (database-error)
  ((cause :initarg :cause :reader restore-failed-cause
          :documentation "The type name of the DATABASE-ERROR that stopped
the copy of the source or the checkpoint of the database, :VERIFICATION when the copy did not verify, :SOURCE
when the source is a file of the database itself, or :STORAGE when a file
could not be synced, removed or renamed."))
  (:report (lambda (condition stream)
             (format stream "The database ~A was not replaced (~(~A~))."
                     (database-error-path condition)
                     (restore-failed-cause condition))))
  (:documentation "PATH is the database that was to be replaced. Unless the
cause is :STORAGE it is as it was."))
