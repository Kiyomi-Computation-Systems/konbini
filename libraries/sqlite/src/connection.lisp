(in-package #:konbini.lib.sqlite)

;;;; Configured connections (ADR 0005, "Connection and transaction
;;;; contract"). This file is the binding adapter: the only one that calls
;;;; cl-sqlite or handles its conditions.

(defconstant +busy-timeout-ms+ 5000
  "The busy timeout of every connection but a readiness probe's (ADR 0005).")

(alexandria:define-constant +connection-roles+
    '(:request :worker :supervisor :migration :verifier :backup :probe)
  :test #'equal
  :documentation "What a connection is for. :MIGRATION is the bootstrap
connection: the only role that may create the database file and the only
one that sets the journal mode.")

(defstruct (connection (:copier nil) (:constructor %make-connection)
                       (:predicate nil))
  "One configured SQLite connection. It belongs to one thread at a time.
The handle of the binding and the transaction state are internal."
  (path "" :read-only t :type string)
  (role :request :read-only t :type keyword)
  (handle nil)
  (transaction-depth 0 :type (integer 0))
  (transaction-mode nil :type (member nil :read :write))
  (user nil))

;;; Native functions cl-sqlite does not bind.

(cffi:defcfun ("sqlite3_limit" %sqlite3-limit) :int
  (db :pointer) (id :int) (value :int))
(cffi:defcfun ("sqlite3_get_autocommit" %sqlite3-get-autocommit) :int
  (db :pointer))
(cffi:defcfun ("sqlite3_next_stmt" %sqlite3-next-stmt) :pointer
  (db :pointer) (statement :pointer))
(cffi:defcfun ("sqlite3_stmt_busy" %sqlite3-stmt-busy) :int
  (statement :pointer))
(cffi:defcfun ("sqlite3_stmt_readonly" %sqlite3-stmt-readonly) :int
  (statement :pointer))
(cffi:defcfun ("sqlite3_prepare_v2" %sqlite3-prepare) :int
  (db :pointer) (sql :pointer) (length :int) (statement :pointer) (tail :pointer))
(cffi:defcfun ("sqlite3_finalize" %sqlite3-finalize) :int
  (statement :pointer))
(cffi:defcfun ("access" %access) :int
  (path :string) (mode :int))

(defconstant +sqlite-limit-attached+ 7
  "SQLITE_LIMIT_ATTACHED.")

;;; Floating-point traps. SBCL keeps :OVERFLOW, :INVALID and :DIVIDE-BY-ZERO
;;; enabled, and SQLite computes with doubles (1e308 * 10). A trap that fires
;;; inside sqlite3_step unwinds the Lisp stack over SQLite's own frames, leaves
;;; the mutex of the connection locked, and hangs every other thread that
;;; touches it. So every call into SQLite or the binding runs with them masked.

(defmacro with-sqlite-floats (&body body)
  "BODY with the floating-point traps masked and interrupts deferred, for a
call into SQLite or the binding. Every call that opens, closes, prepares,
steps or configures passes through it; three short reads of a handle's state
(autocommit, the next statement, a statement's busy flag) do not. An interrupt of the thread (SB-THREAD:INTERRUPT-THREAD, a
signal handler) runs when BODY has returned: unwinding out of SQLite's own
frames would leave its locks held. So an interrupt waits for one call, which
a busy timeout bounds for a lock and nothing bounds for a long statement."
  `(sb-sys:without-interrupts
     (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
       ,@body)))

;;; The authorizer. SQLite asks it, when it prepares a statement, whether each
;;; action the statement takes is allowed. The text filter below is a first
;;; check and can be got round by spelling; the authorizer is SQLite's own
;;; judgement of what the statement does.

(defvar *library-statement?* nil
  "True while the library runs one of its own statements: its pragmas, its
BEGIN, COMMIT, ROLLBACK, SAVEPOINT and RELEASE, the history table's statements
and the internals of verification and backup. The authorizer of every
connection reads it. It is bound with LET, around the preparation and every
step of a statement (SQLite prepares a statement again during a step after a
schema change), and never set. It, *MIGRATION-STATEMENT?* and *MIGRATION-ALTER* are
the globals of this file.")

(defconstant +sqlite-ok+ 0 "SQLITE_OK, the authorizer's answer to allow.")
(defconstant +sqlite-deny+ 1 "SQLITE_DENY, the authorizer's answer to refuse.")

(defconstant +sqlite-pragma+ 19 "SQLITE_PRAGMA, the action of running a pragma.")
(defconstant +sqlite-read+ 20 "SQLITE_READ, the action of reading a column.")
(defconstant +sqlite-update+ 23 "SQLITE_UPDATE, the action of writing a column.")
(defconstant +sqlite-alter-table+ 26 "SQLITE_ALTER_TABLE, the action of altering a table.")
(defconstant +sqlite-create-vtable+ 29 "SQLITE_CREATE_VTABLE, the action of creating a virtual table.")
(defconstant +sqlite-drop-vtable+ 30 "SQLITE_DROP_VTABLE, the action of dropping a virtual table.")

(defvar *migration-statement?* nil
  "True while a :MIGRATION connection runs a statement, and NIL while any other
connection does. The authorizer then allows a full-text table to be created and
dropped, see %FULL-TEXT-TABLE?. %EXEC binds it as it binds *MIGRATION-ALTER*, and
nothing sets it.")

(defvar *migration-alter* nil
  "The %ALTER-KIND of the statement that a :MIGRATION connection runs now, and
NIL while any other statement or connection does. The authorizer then allows what
SQLite does by itself to alter the table, see %ALTER-TABLE-NEEDS?. %EXEC binds it
with LET around the preparation and every step of each statement, and nothing sets
it: SQLite prepares its quick_check inside a step.")

(defun %c-string-is? (pointer string)
  "True when POINTER, an argument of the authorizer, is the C string STRING, in
the same letter case. NULL is no string. It allocates nothing and reads no octet
after the first that differs."
  (and (not (cffi:null-pointer-p pointer))
       (let ((length (length string)))
         (nlet next ((index 0))
           (cond ((= index length) (zerop (cffi:mem-aref pointer :uchar index)))
                 ((= (char-code (char string index)) (cffi:mem-aref pointer :uchar index))
                  (next (1+ index)))
                 (t nil))))))

(defun %alter-table-needs? (kind action detail-1 detail-2 database)
  "True when the arguments are what SQLite asks for a statement of its own while
it runs an ALTER TABLE of KIND on a table of the main database (FL-APP-20):
- :ADD-COLUMN: the pragma quick_check with a table of main, after a column was
  added to a STRICT table, or one with a CHECK or a generated NOT NULL;
- :OTHER: an update of the columns sql and tbl_name of the temporary schema, whose
  views and triggers may name the table, for RENAME and DROP COLUMN.
A caller's SELECT from pragma_quick_check asks the same as SQLite's, and SQLite
runs the CHECK of an ADD CONSTRAINT over the rows, a SELECT in it included. So
ADD CONSTRAINT is of the kind :OTHER and gets no pragma. In ADD COLUMN SQLite
refuses a SELECT before anything runs."
  (ecase kind
    ((nil) nil)
    (:add-column (and (= action +sqlite-pragma+)
                      (%c-string-is? detail-1 "quick_check")
                      (not (cffi:null-pointer-p detail-2))
                      (%c-string-is? database "main")))
    (:other (and (= action +sqlite-update+)
                 (%c-string-is? database "temp")
                 (%c-string-is? detail-1 "sqlite_temp_master")
                 (or (%c-string-is? detail-2 "sql")
                     (%c-string-is? detail-2 "tbl_name"))))))

(defun %full-text-table? (module database)
  "True when MODULE and DATABASE, the second detail and the database of
SQLITE_CREATE_VTABLE and SQLITE_DROP_VTABLE, are of an FTS5 table of the main
database. SQLite gives the module of a CREATE as the statement spells it, so it is
written in small letters: USING FTS5 is refused."
  (and (%c-string-is? module "fts5")
       (%c-string-is? database "main")))

(defun %data-version-read? (detail-1 detail-2 database)
  "True when the arguments, those of SQLITE_PRAGMA, are of PRAGMA main.data_version
with no value: a read of one counter. An FTS5 table prepares it inside a step of
every statement that reads or writes its index, on every role (FL-APP-21)."
  (and (%c-string-is? detail-1 "data_version")
       (cffi:null-pointer-p detail-2)
       (%c-string-is? database "main")))

(defun %authorizer-verdict (action detail-1 detail-2 database)
  "The authorizer's answer for the SQLite action code ACTION with its details
and the name of its database, C strings or NULL. Pure in its arguments,
*LIBRARY-STATEMENT?*, *MIGRATION-STATEMENT?* and *MIGRATION-ALTER*; it signals
nothing and allocates nothing. When the statement is not the library's own, a
caller's, it refuses what only the library may do: a temporary index, table, trigger
or view (3 to 6), a pragma (19), a transaction statement (22), ATTACH (24), DETACH
(25) and SAVEPOINT, which also stands for RELEASE and ROLLBACK TO (32). It also refuses every
action on the temporary schema but a read: SQLite reports CREATE TABLE temp.x
as an ordinary CREATE TABLE whose database is temp. An ALTER TABLE names its
database in the first detail, so that of a temporary table is refused by it. A
virtual table is created (29) and dropped (30) by a migration only, and only one of
%FULL-TEXT-TABLE?. The exceptions are %DATA-VERSION-READ?, and in an ALTER TABLE of
a migration %ALTER-TABLE-NEEDS?."
  (cond (*library-statement?* +sqlite-ok+)
        ((%alter-table-needs? *migration-alter* action detail-1 detail-2 database)
         +sqlite-ok+)
        ((and (/= action +sqlite-read+) (%c-string-is? database "temp")) +sqlite-deny+)
        ((and (= action +sqlite-alter-table+) (%c-string-is? detail-1 "temp")) +sqlite-deny+)
        ((= action +sqlite-pragma+)
         (if (%data-version-read? detail-1 detail-2 database) +sqlite-ok+ +sqlite-deny+))
        ((or (= action +sqlite-create-vtable+) (= action +sqlite-drop-vtable+))
         (if (and *migration-statement?* (%full-text-table? detail-2 database))
             +sqlite-ok+
             +sqlite-deny+))
        (t (case action
             ((3 4 5 6 22 24 25 32) +sqlite-deny+)
             (t +sqlite-ok+)))))

(cffi:defcallback %authorizer :int
    ((user-data :pointer) (action :int) (detail-1 :pointer) (detail-2 :pointer)
     (database :pointer) (trigger :pointer))
  (declare (ignore user-data trigger))
  (%authorizer-verdict action detail-1 detail-2 database))

(cffi:defcfun ("sqlite3_set_authorizer" %sqlite3-set-authorizer) :int
  (db :pointer) (callback :pointer) (user-data :pointer))

(defun %connect! (path &rest options)
  "The binding's handle for the database file PATH, with the authorizer of the
library installed before anything else is done with it. OPTIONS are those of
SQLITE:CONNECT. The handle is closed again, and DATABASE-UNAVAILABLE
:CANNOT-OPEN signalled, when the authorizer cannot be installed."
  (with-sqlite-floats
    (let* ((handle (apply #'sqlite:connect path options))
           (installed? (zerop (%sqlite3-set-authorizer (sqlite::handle handle)
                                                       (cffi:callback %authorizer)
                                                       (cffi:null-pointer)))))
      (cond (installed? handle)
            (t (handler-case (sqlite:disconnect handle)
                 (sqlite:sqlite-error () nil))
               (error 'database-unavailable :path path :reason :cannot-open))))))

(defmethod print-object ((connection connection) stream)
  "Print the role and whether it is open; never the path's contents beyond
the path itself, and never the handle."
  (print-unreadable-object (connection stream :type t)
    (format stream "~(~A~) ~A" (connection-role connection)
            (if (connection-handle connection) "open" "closed"))))

(defun %db-pointer (connection)
  "The raw sqlite3 pointer of the open CONNECTION."
  (sqlite::handle (connection-handle connection)))

;;; The only translation of binding conditions.

(defun %signal-for-code (code path context)
  "Signal the condition of ours for the SQLite result CODE. CONTEXT is :OPEN
while a connection is being opened and :STATEMENT afterwards. :AUTH, the
authorizer's refusal of a statement, is CONNECTION-MISUSE :STATEMENT-REFUSED."
  (let ((code (if (keywordp code) code :error)))
    (ecase context
      (:statement
       (case code
         (:busy (error 'database-busy :path path))
         (:constraint (error 'database-constraint-violation :path path))
         (:auth (error 'connection-misuse :path path :reason :statement-refused))
         (t (error 'database-statement-failed :path path :code code))))
      (:open
       (case code
         (:busy (error 'database-busy :path path))
         ((:notadb :corrupt)
          (error 'database-unavailable :path path :reason :not-a-database))
         (:readonly (error 'database-unavailable :path path :reason :read-only))
         (t (error 'database-unavailable :path path :reason :cannot-open)))))))

(defmacro with-translated-errors ((path context) &body body)
  "BODY with the conditions of the binding turned into ours. Only the code of
the binding's condition is kept: its SQL and message never leave. Text that
Babel cannot decode, a TEXT value or a column name that is not UTF-8, becomes
DATABASE-STATEMENT-FAILED :TEXT-ENCODING; the octets stay in Babel's
condition and never leave."
  (let ((condition (gensym "CONDITION")))
    `(handler-case (progn ,@body)
       (sqlite:sqlite-error (,condition)
         (%signal-for-code (sqlite:sqlite-error-code ,condition) ,path ,context))
       (babel-encodings:character-coding-error ()
         (error 'database-statement-failed :path ,path :code :text-encoding)))))

;;; Ownership: one thread inside a call at a time.

(defun %call-guarded (connection function)
  "Call FUNCTION holding CONNECTION's user slot. Re-entrant for the thread
that holds it; another thread gets CONNECTION-MISUSE :CONCURRENT-USE at once."
  (let ((me sb-thread:*current-thread*))
    (cond ((eq (connection-user connection) me) (funcall function))
          ((null (sb-ext:compare-and-swap (connection-user connection) nil me))
           (unwind-protect (funcall function)
             (setf (connection-user connection) nil)))
          (t (error 'connection-misuse :path (connection-path connection)
                                       :reason :concurrent-use)))))

(defmacro with-connection-guard ((connection) &body body)
  "BODY holding CONNECTION's user slot."
  `(%call-guarded ,connection (lambda () ,@body)))

(defun %misuse (connection reason)
  (error 'connection-misuse :path (connection-path connection) :reason reason))

(defun open-connection! (path role)
  "Open, configure and verify a connection to the database file at PATH, an
absolute native namestring (a string; :memory:, relative paths and a path
holding a NUL character are a TYPE-ERROR, before anything is opened), for ROLE, one of +CONNECTION-ROLES+.

Before anything else, CHECK-SQLITE-RUNTIME!.

The file:
- role :MIGRATION creates the file when it is absent, unless a -wal stands
  beside its place, whatever it holds: that log has lost its database, SQLite
  would delete it, and the open is :ORPHAN-LOG (MD-LIF-110). A -shm alone is
  no reason to refuse;
- every other role signals DATABASE-UNAVAILABLE :ABSENT when it is absent,
  and creates nothing: no file, no -wal, no -shm; so does every role when
  the directory does not exist;
- a file that exists but cannot be written, or a directory that cannot be
  written, is :READ-ONLY for every role, readers included (ADR 0005: a
  verification of a read-only path fails). It is decided up front with
  access(2), before SQLite opens anything, so it does not depend on a -wal
  or -shm file left beside the database;
- a file SQLite will not read as a database is :NOT-A-DATABASE;
- a file that holds no octet is DATABASE-SETTING-REJECTED :JOURNAL-MODE for
  every role but :MIGRATION, and is decided before SQLite opens it: SQLite
  takes a -wal beside an empty file for a stale one and deletes it at its
  first read.

An open that is refused leaves the main file and a -wal beside it as they
were (FL-APP-19): the log can hold the only copy of the last commits. An empty
file opened with :MIGRATION is not refused: it becomes a new database, and a
-wal beside it is lost. The one refusal that can lose a log is of a file that
another process empties between the check here and SQLite's first read. And an
empty file that another process holds while it creates the database is refused
at once, where SQLite would wait for up to the busy timeout.

The settings, applied outside a transaction and then read back:
- journal_mode: role :MIGRATION sets WAL only on a database it created or
  one that holds no page (an empty file); on a database that holds anything
  it only reads the mode, like every other role, so that a foreign database
  is refused and not converted first. The mode is never set while other
  connections may be open. Any answer but wal is DATABASE-SETTING-REJECTED
  :JOURNAL-MODE, and the file's header is unchanged;
- foreign_keys ON; busy_timeout +BUSY-TIMEOUT-MS+; synchronous FULL. A
  value read back that differs is DATABASE-SETTING-REJECTED for it;
- whether the close checkpoints, as below. SQLite's refusal to set it is
  DATABASE-SETTING-REJECTED :CHECKPOINT-ON-CLOSE;
- the limit of attached databases is set to 0, so ATTACH always fails
  (ADR 0005: a transaction touches one service database only).
- roles :VERIFIER and :BACKUP never checkpoint when they close: the last
  connection to close a WAL database would otherwise move the WAL into the
  main file. A check that must not change a database, a service's preflight
  included, opens with :VERIFIER. No role checkpoints when its open fails.

Every connection carries SQLite's authorizer from the moment its handle
exists (see EXECUTE!); the settings above run as the library's own statements.

On any failure the handle is closed before the condition leaves. Return
the CONNECTION."
  (unless (typep path '(and string (satisfies %absolute-path-string?)))
    (error 'type-error :datum path :expected-type '(and string (satisfies %absolute-path-string?))))
  (unless (member role +connection-roles+)
    (error 'type-error :datum role :expected-type `(member ,@+connection-roles+)))
  (check-sqlite-runtime!)
  (%check-file! path role)
  (let ((handle (with-translated-errors (path :open)
                  (%connect! path :busy-timeout +busy-timeout-ms+))))
    (%finish-open! (%make-connection :path path :role role :handle handle))))

(defun %absolute-path-string? (string)
  "True when STRING starts with a slash and holds no NUL character, which a
native path cannot hold: the C string would end there."
  (and (plusp (length string)) (char= #\/ (char string 0))
       (not (find (code-char 0) string))))

(defun %directory-of (path)
  "The directory part of the absolute native namestring PATH."
  (subseq path 0 (max 1 (position #\/ path :from-end t))))

(defun %check-file! (path role)
  "The file rules of OPEN-CONNECTION!, checked with access(2) before SQLite
touches PATH, so that they do not depend on what -wal or -shm file a crashed
process left. The one -wal that is judged is an orphan, beside no main file."
  (let ((directory (%directory-of path))
        (exists? (zerop (%access path 0))))
    (cond ((not (zerop (%access directory 0)))
           (error 'database-unavailable :path path :reason :absent))
          ((and (not exists?) (not (eq role :migration)))
           (error 'database-unavailable :path path :reason :absent))
          ((or (not (zerop (%access directory 2)))
               (and exists? (not (zerop (%access path 2)))))
           (error 'database-unavailable :path path :reason :read-only))
          ;; Only :MIGRATION comes here without a main file. SQLite would create
          ;; one and delete the log
          ((and (not exists?) (%exists-at? (concatenate 'string path "-wal")))
           (error 'database-unavailable :path path :reason :orphan-log))
          ;; What SQLite answers for it, without the read that would delete
          ;; the log beside it (FL-APP-19)
          ((and exists? (not (eq role :migration)) (%empty-file? path))
           (error 'database-setting-rejected :path path :setting :journal-mode)))))

(defun %exists-at? (path)
  "True when anything is at PATH, a dangling symbolic link and a directory
included: lstat(2) does not follow a link."
  (and (sb-unix:unix-lstat path) t))

(defconstant +s-ifmt+ #o170000 "The file type bits of st_mode on Linux.")
(defconstant +s-ifreg+ #o100000 "A regular file.")

(defun %regular-file-at? (path)
  "True when PATH, links followed, is a regular file."
  (multiple-value-bind (ok device inode mode) (sb-unix:unix-stat path)
    (declare (ignore device inode))
    (and ok (= +s-ifreg+ (logand +s-ifmt+ mode)))))

(defun %file-size (path)
  "The size of the file PATH in octets, or NIL when it is absent."
  (multiple-value-bind (ok device inode mode links uid gid rdev size) (sb-unix:unix-stat path)
    (declare (ignore device inode mode links uid gid rdev))
    (and ok size)))

(defun %empty-file? (path)
  "True when PATH, links followed, is a regular file that holds no octet."
  (and (%regular-file-at? path) (eql 0 (%file-size path))))

;;; The checkpoint on close.

;; sqlite3_db_config is variadic: with SQLITE_DBCONFIG_NO_CKPT_ON_CLOSE the
;; call is (db, 1006, int on, int *result).
(cffi:defcfun ("sqlite3_db_config" %sqlite3-db-config-int) :int
  (db :pointer) (op :int) &rest)

(defconstant +dbconfig-no-ckpt-on-close+ 1006
  "SQLITE_DBCONFIG_NO_CKPT_ON_CLOSE.")

(defun %configure-no-checkpoint-on-close! (connection on?)
  "Set SQLITE_DBCONFIG_NO_CKPT_ON_CLOSE of CONNECTION to ON?. Return SQLite's
result code and the value, 0 or 1, that SQLite says is in force."
  (with-sqlite-floats
    (cffi:with-foreign-object (result :int)
      (setf (cffi:mem-ref result :int) -1)
      (let ((code (%sqlite3-db-config-int (%db-pointer connection)
                                          +dbconfig-no-ckpt-on-close+
                                          :int (if on? 1 0) :pointer result)))
        (values code (cffi:mem-ref result :int))))))

(defun %forbid-checkpoint-on-close! (connection &optional (forbidden? t))
  "Tell SQLite not to checkpoint when CONNECTION closes, or, when FORBIDDEN? is
false, to do so again. Without it, the last connection to close a WAL database
moves the WAL into the main file and deletes it, and a verification or a backup
source would change the main file's octets (ADR 0005: verification never
checkpoints). SQLite does the same to a main file it has just refused as no
database (FL-APP-19). DATABASE-SETTING-REJECTED :CHECKPOINT-ON-CLOSE when
SQLite does not take the setting."
  (multiple-value-bind (code value) (%configure-no-checkpoint-on-close! connection forbidden?)
    (%require-setting! connection :checkpoint-on-close
                       (list code value) (list +sqlite-ok+ (if forbidden? 1 0))))
  (values))

(defun %finish-open! (connection)
  "Apply and verify the settings of CONNECTION; close its handle and continue
the condition on failure. The checkpoint on close is forbidden before the first
read, so that a file refused here keeps the log beside it, and allowed again
once the settings hold, but for the roles that only read a database another
process may own, :VERIFIER and :BACKUP. Return CONNECTION."
  (let ((finished? nil))
    (unwind-protect
         (progn (%forbid-checkpoint-on-close! connection)
                (%apply-settings! connection)
                (unless (member (connection-role connection) '(:verifier :backup))
                  (%forbid-checkpoint-on-close! connection nil))
                (setf finished? t)
                connection)
      (unless finished?
        (%disconnect-quietly! connection)))))

(defun %disconnect-quietly! (connection)
  "Close the handle of CONNECTION; the failure of a close during the unwind
of another condition is not worth masking it."
  (let ((handle (connection-handle connection)))
    (when handle
      (setf (connection-handle connection) nil)
      (handler-case (with-sqlite-floats (sqlite:disconnect handle))
        (sqlite:sqlite-error () nil)))))

(defun %setting-row-value (connection sql)
  "The first column of the first row of SQL, a PRAGMA, run during open."
  (let ((rows (%exec connection sql '() t :context :open :library? t)))
    (first (first rows))))

(defun %require-setting! (connection setting actual expected)
  (unless (equal actual expected)
    (error 'database-setting-rejected :path (connection-path connection)
                                      :setting setting)))

(defun %may-set-journal-mode? (connection)
  "True when CONNECTION has the role :MIGRATION and its database holds no
page yet: it was just created or is an empty file. A database that holds
anything is never converted here, so a foreign database is refused whole."
  (and (eq (connection-role connection) :migration)
       (eql 0 (%setting-row-value connection "PRAGMA page_count"))))

(defun %apply-settings! (connection)
  "Set and read back every setting of the contract on CONNECTION."
  (with-sqlite-floats
    (%sqlite3-limit (%db-pointer connection) +sqlite-limit-attached+ 0))
  (let ((journal-mode (%setting-row-value
                       connection
                       (if (%may-set-journal-mode? connection)
                           "PRAGMA journal_mode=WAL"
                           "PRAGMA journal_mode"))))
    (%require-setting! connection :journal-mode
                       (and (stringp journal-mode) (string-downcase journal-mode))
                       "wal"))
  (%exec connection "PRAGMA foreign_keys=ON" '() nil :context :open :library? t)
  (%exec connection "PRAGMA synchronous=FULL" '() nil :context :open :library? t)
  (%require-setting! connection :foreign-keys
                     (%setting-row-value connection "PRAGMA foreign_keys") 1)
  (%require-setting! connection :busy-timeout
                     (%setting-row-value connection "PRAGMA busy_timeout")
                     +busy-timeout-ms+)
  (%require-setting! connection :synchronous
                     (%setting-row-value connection "PRAGMA synchronous") 2))

(defun close-connection! (connection)
  "Close CONNECTION: roll back a transaction left open, finalize the library's own
statements, close the handle. Closing a closed connection does nothing.
The handle is cleared only after SQLite has closed it: a close SQLite
refuses is DATABASE-BUSY and the connection stays open. A close that finds a
statement the library did not prepare is such a refusal, and can be retried.
Return no value."
  (check-type connection connection)
  (with-connection-guard (connection)
    (when (connection-handle connection)
      (%rollback! connection)
      (%disconnect! connection)))
  (values))

(defun %forget-cached-statements! (handle)
  "Give HANDLE, the binding's, an empty cache of statements. The binding finalizes
the statements of its cache before it asks SQLite to close and leaves them in it, so
a second close would finalize them again. Those that are not finalized are still in
the binding's list, which the next close goes through."
  (let ((cache (sqlite::cache handle)))
    (setf (sqlite::cache handle)
          (make-instance 'sqlite.cache:mru-cache
                         :cache-size (sqlite.cache::cache-size cache)
                         :destructor (sqlite.cache::destructor cache)))
    (values)))

(defun %disconnect! (connection)
  "Finalize every statement the library prepared and close the handle of
CONNECTION. No other statement is finalized: an FTS5 table keeps statements of its
own on the connection, and SQLite has the table finalize them when it closes. The
handle is forgotten only after SQLite has closed it: a close that fails leaves the
connection open and the close can be tried again."
  (let ((handle (connection-handle connection))
        (closed? nil))
    (unwind-protect
         (progn (with-translated-errors ((connection-path connection) :statement)
                  (with-sqlite-floats (sqlite:disconnect handle)))
                (setf closed? t))
      (unless closed?
        (%forget-cached-statements! handle)))
    (setf (connection-handle connection) nil)))

(defun %sqlite-in-transaction? (connection)
  "True when SQLite reports the open CONNECTION outside autocommit mode. The
caller holds the guard."
  (zerop (%sqlite3-get-autocommit (%db-pointer connection))))

(defun %rollback! (connection)
  "Roll back the transaction CONNECTION has open, if any, and forget the
transaction state. A rollback SQLite refuses is not reported."
  (when (and (connection-handle connection) (%sqlite-in-transaction? connection))
    (handler-case (%exec connection "ROLLBACK" '() nil :library? t)
      (database-error () nil)))
  (setf (connection-transaction-depth connection) 0
        (connection-transaction-mode connection) nil))

(defun connection-open? (connection)
  "True until CLOSE-CONNECTION!."
  (check-type connection connection)
  (and (connection-handle connection) t))

(defun connection-settings (connection)
  "What the database reports for CONNECTION now, as a property list:
:JOURNAL-MODE (a lower-case string), :FOREIGN-KEYS (an integer),
:BUSY-TIMEOUT (milliseconds), :SYNCHRONOUS (an integer; FULL is 2)."
  (check-type connection connection)
  (with-connection-guard (connection)
    (flet ((pragma (sql) (first (first (%exec connection sql '() t :library? t)))))
      (list :journal-mode (pragma "PRAGMA journal_mode")
            :foreign-keys (pragma "PRAGMA foreign_keys")
            :busy-timeout (pragma "PRAGMA busy_timeout")
            :synchronous (pragma "PRAGMA synchronous")))))

(defun set-connection-busy-timeout! (connection milliseconds)
  "Set the busy timeout of CONNECTION, whose role must be :PROBE (any other
role is a TYPE-ERROR: only a readiness probe lowers it), to MILLISECONDS, an
integer from 1 to +BUSY-TIMEOUT-MS+. Return no value."
  (check-type connection connection)
  (unless (eq (connection-role connection) :probe)
    (error 'type-error :datum connection :expected-type '(satisfies %probe-connection?)))
  (unless (typep milliseconds `(integer 1 ,+busy-timeout-ms+))
    (error 'type-error :datum milliseconds :expected-type `(integer 1 ,+busy-timeout-ms+)))
  (with-connection-guard (connection)
    (unless (connection-handle connection)
      (%misuse connection :closed))
    (with-sqlite-floats
      (sqlite:set-busy-timeout (connection-handle connection) milliseconds)))
  (values))

(defun %probe-connection? (connection)
  "True when CONNECTION has the role :PROBE."
  (and (typep connection 'connection) (eq (connection-role connection) :probe)))

(defun connection-in-transaction? (connection)
  "True when SQLite reports CONNECTION outside autocommit mode. It takes the
use guard like every call that reaches SQLite: CONNECTION-MISUSE
:CONCURRENT-USE while another thread is inside a call on the connection,
:CLOSED on a closed connection."
  (check-type connection connection)
  (with-connection-guard (connection)
    (unless (connection-handle connection)
      (%misuse connection :closed))
    (%sqlite-in-transaction? connection)))

(defun connection-in-write-transaction? (connection)
  "True inside CALL-WITH-WRITE-TRANSACTION on CONNECTION, at any depth; NIL
outside a transaction, inside a read transaction, and after SQLite has ended the
transaction by itself. A library that writes a table of its own asks it, to refuse
a call that would commit alone. It takes the use guard and signals as
CONNECTION-IN-TRANSACTION? does."
  (check-type connection connection)
  (with-connection-guard (connection)
    (unless (connection-handle connection)
      (%misuse connection :closed))
    (and (eq :write (connection-transaction-mode connection))
         (%sqlite-in-transaction? connection))))

(defun connection-busy-statement-count (connection)
  "The number of prepared statements of CONNECTION that have been stepped
and not reset: open cursors. It is 0 between calls of this library. It takes
the use guard as CONNECTION-IN-TRANSACTION? does, and signals
CONNECTION-MISUSE :CLOSED on a closed connection."
  (check-type connection connection)
  (with-connection-guard (connection)
    (unless (connection-handle connection)
      (%misuse connection :closed))
    (let ((db (%db-pointer connection)))
      (nlet next ((statement (%sqlite3-next-stmt db (cffi:null-pointer))) (count 0))
        (if (cffi:null-pointer-p statement)
            count
            (next (%sqlite3-next-stmt db statement)
                  (if (zerop (%sqlite3-stmt-busy statement)) count (1+ count))))))))

;;; Statements. SQL is static text written in the source; values go in as
;;; parameters and never into the text.

(defun %unbindable-character? (character)
  "True when CHARACTER cannot be stored in SQLite text and read back: NUL
ends the text early, and a surrogate has no UTF-8 form."
  (let ((code (char-code character)))
    (or (zerop code) (<= #xD800 code #xDFFF))))

(defun %parameter? (value)
  "True when VALUE is a parameter EXECUTE! can bind and SQLite can return. A
double-float that is NaN or an infinity is not: SQLite stores a NaN as NULL
and an infinity cannot be told from an overflow."
  (typecase value
    (string (notany #'%unbindable-character? value))
    (double-float (not (or (sb-ext:float-nan-p value) (sb-ext:float-infinity-p value))))
    ((or null (signed-byte 64) (vector (unsigned-byte 8))) t)
    (t nil)))

(defun %check-statement-arguments (connection sql parameters)
  "CHECK-TYPE CONNECTION; then CONNECTION-MISUSE :PARAMETER, which carries no
value, for SQL that is not a string or holds a NUL character (the binding
would cut the text there and run the part before it), or a parameter that
cannot be bound."
  (check-type connection connection)
  (unless (and (stringp sql) (not (find (code-char 0) sql)))
    (%misuse connection :parameter))
  (mapc (lambda (value)
          (unless (%parameter? value)
            (%misuse connection :parameter)))
        parameters))

(defun %blank-character? (character)
  "True when SQLite skips CHARACTER in front of a statement, or the filter
does: whitespace, the semicolon and U+FEFF, the byte order mark, which
SQLite's tokenizer takes for a space. The vertical tab (U+000B) is a space to it
after another one only, and an error elsewhere."
  (member character (list #\Space #\Tab #\Newline (code-char #x0B) #\Page #\Return #\;
                          (code-char #xFEFF))))

(defun %skip-blanks (sql start)
  "The index of the first character of SQL at or after START that is not
whitespace, a semicolon, U+FEFF or a leading comment."
  (let ((length (length sql)))
    (nlet next ((index start))
      (cond ((>= index length) length)
            ((%blank-character? (char sql index))
             (next (1+ index)))
            ((and (< (1+ index) length) (char= #\- (char sql index))
                  (char= #\- (char sql (1+ index))))
             (let ((end (position #\Newline sql :start index)))
               (if end (next (1+ end)) length)))
            ((and (< (1+ index) length) (char= #\/ (char sql index))
                  (char= #\* (char sql (1+ index))))
             (let ((end (search "*/" sql :start2 (+ index 2))))
               (if end (next (+ end 2)) length)))
            (t index)))))

(defun %keyword-at (sql start)
  "The first word of SQL at or after START, in upper case, after what %SKIP-BLANKS
skips, and as second value the index after it; an empty string when no word
stands there."
  (let* ((start (%skip-blanks sql start))
         (end (or (position-if-not (lambda (character)
                                     (or (alphanumericp character) (char= #\_ character)))
                                   sql :start start)
                  (length sql))))
    (values (string-upcase (subseq sql start end)) end)))

(defun %name-end (sql start)
  "The index after the name of SQL at or after START, a bare word or one in double
quotes; NIL for anything else."
  (let ((start (%skip-blanks sql start)))
    (if (and (< start (length sql)) (char= #\" (char sql start)))
        (nlet next ((index (1+ start)))
          (let ((quote (position #\" sql :start index)))
            (cond ((null quote) nil)
                  ;; a doubled quote is one inside the name
                  ((and (< (1+ quote) (length sql)) (char= #\" (char sql (1+ quote))))
                   (next (+ 2 quote)))
                  (t (1+ quote)))))
        (multiple-value-bind (word end) (%keyword-at sql start)
          (and (plusp (length word)) end)))))

(defun %table-name-end (sql start)
  "The index after the name, or the schema, a dot and the name, of SQL at or after
START; NIL when it cannot be read."
  (let* ((end (%name-end sql start))
         (dot (and end (%skip-blanks sql end))))
    (if (and dot (< dot (length sql)) (char= #\. (char sql dot)))
        (%name-end sql (1+ dot))
        end)))

(defun %alter-kind (sql)
  "What the first real statement of SQL is: :ADD-COLUMN for an ALTER TABLE that
adds a column, :OTHER for any other ALTER TABLE, the one statement of SQLite that
begins with ALTER, and NIL for anything else. After ADD must stand COLUMN or a
name that can be read, and neither CONSTRAINT nor CHECK, which begin no column.

What cannot be read is :OTHER or NIL, and only lacks an allowance of
%ALTER-TABLE-NEEDS?: SQLite's check of the new column is then refused, so ADD
COLUMN fails on a STRICT table, and with a CHECK or a generated NOT NULL on any.
Names are read bare, of letters, digits and underscores, or in double quotes. Not
read are a table (or schema, or a column after ADD without COLUMN) written [a],
`a` or 'a', and a bare name with a $ or with a character beyond ASCII that is no
letter or digit; and a text with U+FEFF anywhere, which is a blank here and may be
a part of a name to SQLite."
  (multiple-value-bind (alter end) (%keyword-at sql 0)
    (and (string= "ALTER" alter)
         (multiple-value-bind (table end) (%keyword-at sql end)
           (let ((end (and (string= "TABLE" table) (%table-name-end sql end))))
             (multiple-value-bind (add end) (if end (%keyword-at sql end) (values "" 0))
               (if (and (string= "ADD" add)
                        (not (member (%keyword-at sql end) '("CONSTRAINT" "CHECK")
                                     :test #'string=))
                        (%name-end sql end)
                        (not (find (code-char #xFEFF) sql)))
                   :add-column
                   :other)))))))

(defun %transaction-statement? (sql)
  "True when the first real statement of SQL begins with a keyword the library
keeps for itself, after whitespace, comments, semicolons and U+FEFF, in any
letter case: transaction control, ATTACH and DETACH, PRAGMA, VACUUM and
EXPLAIN (of anything: an EXPLAINed pragma takes effect when it is prepared).

This is the first check, and it is a denylist of text that spelling can get
round; SQLite's authorizer (%AUTHORIZER-VERDICT) is the judgement. The text
filter still matters for one reason: the binding caches prepared statements
by their text, and a statement from the cache is not prepared again, so the
authorizer is not asked. A caller's text identical to one the library
prepared for itself, as its own, would come from the cache with the library's
authority. So every text the library runs with *LIBRARY-STATEMENT?* true must
be refused here, or must need no action the authorizer denies (the history
table's SELECT, CREATE TABLE and INSERT do not): a test pins it."
  (and (member (%keyword-at sql 0)
               '("BEGIN" "COMMIT" "END" "ROLLBACK" "SAVEPOINT" "RELEASE"
                 "ATTACH" "DETACH" "PRAGMA" "VACUUM" "EXPLAIN")
               :test #'string=)
       t))

(defun %trim-sql (sql)
  "SQL without trailing whitespace."
  (string-right-trim '(#\Space #\Tab #\Newline #\Return #\Page) sql))

(defun %parameter-count-matches? (statement parameters)
  "True when the prepared STATEMENT has as many parameters as PARAMETERS, a
list, holds values."
  (= (length parameters) (sqlite-ffi:sqlite3-bind-parameter-count (sqlite::handle statement))))

(defun %more-than-one-statement? (db sql)
  "True when SQL, which prepares, holds text after its first statement.
Asked of SQLite itself, because cl-sqlite leaks the statement it prepared
when it finds such a tail. When the prepare made here fails (busy, say) and the
binding's later one succeeds on a text of two statements, the binding signals and
leaks its statement, and the connection's close is then DATABASE-BUSY."
  (and (find #\; sql)
       (cffi:with-foreign-string (buffer sql)
         (cffi:with-foreign-objects ((statement :pointer) (tail :pointer))
           (let ((code (%sqlite3-prepare db buffer -1 statement tail)))
             (and (zerop code)
                  (prog1 (not (zerop (cffi:mem-ref (cffi:mem-ref tail :pointer) :uchar)))
                    (%sqlite3-finalize (cffi:mem-ref statement :pointer)))))))))

(defun %blob (value)
  (coerce value '(simple-array (unsigned-byte 8) (*))))

(defun %row (statement)
  "The columns of the current row of STATEMENT as a fresh list."
  (nlet next ((index (1- (sqlite-ffi:sqlite3-column-count (sqlite::handle statement))))
              (columns '()))
    (if (minusp index)
        columns
        (next (1- index) (cons (sqlite:statement-column-value statement index) columns)))))

(defun %bind-all! (statement parameters)
  (nlet next ((index 1) (remaining parameters))
    (unless (endp remaining)
      (sqlite:bind-parameter statement index
                             (let ((value (first remaining)))
                               (if (and (vectorp value) (not (stringp value)))
                                   (%blob value)
                                   value)))
      (next (1+ index) (rest remaining)))))

(defun %release-statement! (statement)
  "Reset STATEMENT, whether its last step failed or not, and give it back to
the cache of the binding."
  (sqlite-ffi:sqlite3-reset (sqlite::handle statement))
  (handler-case (sqlite:finalize-statement statement)
    (sqlite:sqlite-error () nil)))

(defun %prepare-new (handle sql)
  "A new prepared statement for SQL on HANDLE, the binding's, in the binding's list
of statements. What SQLITE:PREPARE-STATEMENT does for a text that is not in its
cache, but the object is made first and filled then: when the binding fails half
way, on a column name it cannot decode, the object names the native statement, and
that one is finalized before the condition continues."
  (let ((statement (allocate-instance (find-class 'sqlite:sqlite-statement)))
        (prepared? nil))
    (unwind-protect
         (progn (initialize-instance statement :db handle :sql sql)
                (push statement (sqlite::sqlite-handle-statements handle))
                (setf prepared? t)
                statement)
      (when (and (not prepared?) (slot-boundp statement 'sqlite::handle))
        (%sqlite3-finalize (sqlite::handle statement))))))

(defun %prepare (connection sql)
  "The binding's prepared statement for SQL on CONNECTION: one of its cache, with
no parameter bound, or a new one. A preparation that fails leaves no native
statement behind."
  (let* ((handle (connection-handle connection))
         (cached (sqlite.cache:get-from-cache (sqlite::cache handle) sql)))
    (cond (cached (sqlite:clear-statement-bindings cached)
                  cached)
          (t (%prepare-new handle sql)))))

(defun %exec (connection sql parameters collect? &key (context :statement) read-only? library?)
  "Run SQL on CONNECTION; no checks beyond the open one. Return the rows as a
list when COLLECT?. When READ-ONLY?, a statement SQLite says writes is
CONNECTION-MISUSE :WRITE-INSIDE-READ before it is stepped. A statement that
has not as many parameters as PARAMETERS holds values is CONNECTION-MISUSE
:PARAMETER before anything is bound. When LIBRARY?, the statement is the
library's own: *LIBRARY-STATEMENT?* is bound true around its preparation and
every step, and the authorizer allows what only the library may do; when not,
the binding in force is left as it is (a caller's statement runs with it
false). On a :MIGRATION connection *MIGRATION-STATEMENT?* is bound true and
*MIGRATION-ALTER* to the %ALTER-KIND of the statement, on every other both to NIL.
The authorizer's refusal of a statement is CONNECTION-MISUSE :STATEMENT-REFUSED.
The caller holds the guard."
  (let ((handle (connection-handle connection))
        (path (connection-path connection)))
    (unless handle
      (%misuse connection :closed))
    (with-sqlite-floats
      (let ((*library-statement?* (or library? *library-statement?*))
            (*migration-statement?* (eq (connection-role connection) :migration))
            (*migration-alter* (and (eq (connection-role connection) :migration)
                                    (%alter-kind sql))))
        (with-translated-errors (path context)
          (let ((sql (%trim-sql sql)))
            (when (%more-than-one-statement? (%db-pointer connection) sql)
              (error 'database-statement-failed :path path :code :error))
            (let ((statement (%prepare connection sql)))
              (unwind-protect
                   (progn
                     (unless (%parameter-count-matches? statement parameters)
                       (%misuse connection :parameter))
                     (when (and read-only?
                                (zerop (%sqlite3-stmt-readonly (sqlite::handle statement))))
                       (%misuse connection :write-inside-read))
                     (%bind-all! statement parameters)
                     (nlet next ((rows '()))
                       (if (sqlite:step-statement statement)
                           (next (if collect? (cons (%row statement) rows) rows))
                           (nreverse rows))))
                (%release-statement! statement)))))))))

(defun %require-transaction-alive! (connection)
  "CONNECTION-MISUSE :TRANSACTION-ENDED when the library thinks CONNECTION is
inside a transaction and SQLite says it is not: SQLite ended it itself (a
ROLLBACK conflict clause, RAISE(ROLLBACK)), and a statement now would run in
autocommit mode and survive. The caller holds the guard."
  (when (and (plusp (connection-transaction-depth connection))
             (not (%sqlite-in-transaction? connection)))
    (%misuse connection :transaction-ended)))

(defun %run (connection sql parameters collect? &optional internal?)
  "The checks of EXECUTE! and then the statement. INTERNAL? is for the
library's own statements, its pragmas and its history table's: the statement
filter is skipped and the statement runs with the authority of the library."
  (%check-statement-arguments connection sql parameters)
  (with-connection-guard (connection)
    (unless (connection-handle connection)
      (%misuse connection :closed))
    (when (and (not internal?) (%transaction-statement? sql))
      (%misuse connection :transaction-statement))
    (%require-transaction-alive! connection)
    (%exec connection sql parameters collect?
           :read-only? (eq (connection-transaction-mode connection) :read)
           :library? internal?)))

(defun %query-internal (connection sql)
  "The rows of SQL, a statement the library itself runs, a PRAGMA which
QUERY-ROWS refuses or a read of the history table."
  (%run connection sql '() t t))

(defun %checkpoint-truncate (connection)
  "PRAGMA wal_checkpoint(TRUNCATE) on CONNECTION: :TRUNCATED when every commit is in the main file and the
log is empty, :BUSY when SQLite says that the checkpoint was not whole."
  (ematch (%query-internal connection "PRAGMA wal_checkpoint(TRUNCATE)")
    ((list (list 0 _ _)) :truncated)
    ((list (list _ _ _)) :busy)))

(defun truncate-log! (connection)
  "Move every commit in the -wal of CONNECTION's database into the main file and empty the log (PRAGMA
wal_checkpoint(TRUNCATE)): until then the log holds what has been deleted since (FL-APP-26). Two outcomes:

  :TRUNCATED  the log is empty
  :BUSY       the checkpoint could not be completed, most often because another connection is in a
              transaction. It is no error: nothing is lost, and a later call does it

It waits for such a connection for as long as the busy timeout of CONNECTION, and no other writer writes
meanwhile. CONNECTION has a role that writes, :REQUEST, :WORKER, :SUPERVISOR or :MIGRATION, and is in no
transaction: anything else is a CONNECTION-MISUSE, :ROLE or :IN-TRANSACTION. :VERIFIER and :BACKUP never
checkpoint. Any other failure of SQLite is a DATABASE-ERROR, as EXECUTE! has it."
  (check-type connection connection)
  (with-connection-guard (connection)
    (unless (connection-handle connection)
      (%misuse connection :closed))
    (unless (member (connection-role connection) '(:request :worker :supervisor :migration))
      (%misuse connection :role))
    (unless (zerop (connection-transaction-depth connection))
      (%misuse connection :in-transaction))
    (handler-case (%checkpoint-truncate connection)
      (database-busy () :busy))))

(defun %execute-internal! (connection sql &rest parameters)
  "Run SQL, a statement the library itself runs, such as the history table's
CREATE TABLE and INSERT. Return no value."
  (%run connection sql parameters nil t)
  (values))

(defun execute! (connection sql &rest parameters)
  "Run SQL, one statement, on CONNECTION with PARAMETERS bound to its
positional ? markers, and return no value.

A parameter is an integer of 64 bits, a string, a finite double-float, NIL for
NULL, or a vector of octets for a blob. A string may hold neither the NUL
character (SQLite would cut the text there) nor a surrogate character (U+D800
to U+DFFF, which has no UTF-8 form); a double-float may be neither a NaN
(SQLite stores it as NULL) nor an infinity. SQL may not hold the NUL
character either, and it must have as many ? parameters (the highest ?NNN
counts) as there are PARAMETERS. Anything else, SQL that is not a string
included, is a CONNECTION-MISUSE :PARAMETER before the statement runs or
anything is bound; the condition carries no value. The statement is reset and
released before the call returns or a condition leaves it.

Every call into SQLite runs with the floating-point traps masked, so that an
overflow inside SQLite (SELECT 1e308 * 10) is the infinity it computes and
not a Lisp condition that would leave the connection locked; a result may
therefore hold an infinity.

Conditions, all DATABASE-ERRORs with the connection's path:
- DATABASE-BUSY when a lock wait outlasts the busy timeout;
- DATABASE-CONSTRAINT-VIOLATION;
- DATABASE-STATEMENT-FAILED with the result code for anything else,
  including SQL that holds more than one statement, and with the code
  :TEXT-ENCODING when a text in the result is not UTF-8;
- CONNECTION-MISUSE :CLOSED on a closed connection; :CONCURRENT-USE when
  another thread is inside a call on this connection at this moment (the
  other call is not disturbed); :TRANSACTION-STATEMENT when the first real
  statement of SQL begins, after whitespace, comments, semicolons and U+FEFF
  and in any letter case, with BEGIN, COMMIT, END, ROLLBACK, SAVEPOINT,
  RELEASE, ATTACH, DETACH, PRAGMA, VACUUM or EXPLAIN; :STATEMENT-REFUSED when
  SQLite's authorizer, installed on every connection of the library, refuses what
  the statement does: a pragma (a table-valued pragma_x() function too), a
  transaction statement, ATTACH, DETACH, SAVEPOINT, or the creation of a
  temporary table, index, trigger or view, however the text is spelled; the
  creation or dropping of a virtual table, but for one USING fts5, in small
  letters, on the role :MIGRATION; and, on every role but :MIGRATION, an ALTER
  TABLE that renames, that drops a column, or that adds a column SQLite must
  check (to a STRICT table, or with a CHECK);
  on :MIGRATION too when the table is not named by a bare word or in double quotes
  (%ALTER-KIND).
  Transactions go through the transaction forms only, and the settings and
  the temporary schema are the library's; :WRITE-INSIDE-READ for a
  statement that writes inside a read transaction, refused before it is
  stepped; :TRANSACTION-ENDED inside a transaction form whose transaction
  SQLite ended by itself (a constraint with ON CONFLICT ROLLBACK, INSERT OR
  ROLLBACK, RAISE(ROLLBACK)): nothing is run; :PARAMETER as above.
No condition carries SQL, a parameter or SQLite's message."
  (%run connection sql parameters nil)
  (values))

(defun query-rows (connection sql &rest parameters)
  "Run SQL as EXECUTE! does and return its rows, a fresh list of fresh lists
in result order. A column value is an integer, a double-float, a string, a
vector of octets, or NIL for NULL. Every row is read before the call
returns; no cursor outlives it."
  (%run connection sql parameters t))

(defun query-value (connection sql &rest parameters)
  "The first column of the first row that SQL gives, and as second value
true when there was a row."
  (let ((row (first (%run connection sql parameters t))))
    (values (first row) (and row t))))
