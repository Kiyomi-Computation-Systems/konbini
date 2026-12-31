(in-package #:konbini.lib.sqlite)

;;;; The migration runner (ADR 0005, "Migration registry and boot lock").

(alexandria:define-constant +history-columns+
    '("id" "checksum" "applied_at" "application_revision")
  :test #'equal
  :documentation "The columns of schema_migrations, in the order the runner
creates them.")

(defun %history-tables (connection)
  "The rows of PRAGMA table_list for the name schema_migrations: one for every
schema (main, temp) that holds a table, view, virtual table or shadow table
of that name. A row is (schema name type ncol wr strict). Run as the
library's own statement."
  (%query-internal connection "PRAGMA table_list(schema_migrations)"))

(defun %history-table? (connection)
  "True when the main database of CONNECTION has a real table schema_migrations.
A view, a virtual table or anything else of that name is another object."
  (and (some (lambda (row) (and (equal (first row) "main") (equal (third row) "table")))
             (%history-tables connection))
       t))

(defun %other-objects? (connection)
  "True when the database of CONNECTION holds a schema object (a table, a
view, an index or a trigger) that is neither the table schema_migrations, nor
its automatic index, nor one of SQLite's own sqlite_ objects. A view or a
virtual table named schema_migrations is another object."
  (plusp (first (first (%query-internal
                        connection
                        "SELECT count(*) FROM sqlite_schema WHERE NOT (name = 'schema_migrations' AND type = 'table' AND sql NOT LIKE 'CREATE VIRTUAL%') AND name NOT LIKE 'sqlite\\_%' ESCAPE '\\'")))))

(defun %history-shape-ok? (connection)
  "True when schema_migrations has exactly the columns of the runner's
table, hidden and generated ones counted, is an ordinary rowid table, and is
the only object of that name: a temporary table of the same name would shadow
it for every query of this connection."
  (and (equal (mapcar #'second (%query-internal connection "PRAGMA table_xinfo(schema_migrations)"))
              +history-columns+)
       (let ((tables (%history-tables connection)))
         (and (= 1 (length tables))
              (eql 0 (fifth (first tables)))))))

(defun %mismatch! (connection reason id)
  "Signal MIGRATION-HISTORY-MISMATCH for CONNECTION's path."
  (error 'migration-history-mismatch :path (connection-path connection)
                                     :reason reason :id id))

(defun %nul-in-row? (row)
  "True when the third column of ROW, the position of the first NUL octet in
the identifier plus that in the checksum (0 for none, NULL for a NULL), says
that the binding read the text of the row short."
  (let ((nuls (third row)))
    (and (integerp nuls) (plusp nuls))))

(defun %applied-rows (connection)
  "The (id . checksum) pairs of the history table in insertion order. Text
that is not UTF-8 in a row, or an identifier or checksum holding a NUL (the
binding reads text up to it and no further), makes the history :MALFORMED."
  (handler-case (let ((rows (%query-internal
                             connection
                             "SELECT id, checksum, instr(CAST(id AS BLOB), X'00') + instr(CAST(checksum AS BLOB), X'00') FROM schema_migrations ORDER BY rowid")))
                  (when (some #'%nul-in-row? rows)
                    (%mismatch! connection :malformed nil))
                  (mapcar (lambda (row) (cons (first row) (second row))) rows))
    (database-statement-failed (condition)
      (if (eq (database-statement-failed-code condition) :text-encoding)
          (%mismatch! connection :malformed nil)
          (error condition)))))

(defun database-history-state (connection registry)
  "Read the history of the database behind CONNECTION and judge it against
REGISTRY with JUDGE-HISTORY: its two values, or its
MIGRATION-HISTORY-MISMATCH with the connection's path. A history table
whose columns, hidden and generated ones included, are not exactly id,
checksum, applied_at and application_revision, or that is a WITHOUT ROWID
table, is :MALFORMED. Any other schema object beside an empty history is
:NO-HISTORY; only a real table of the name schema_migrations is the history
table: a view or virtual table of that name is another object, and a
temporary table of that name makes the history :MALFORMED. Text that is not
UTF-8 in the history, or an identifier or checksum holding a NUL character, is
:MALFORMED. Nothing is written."
  (check-type connection connection)
  (check-type registry registry)
  (with-read-transaction (connection)
    (let ((history-table? (%history-table? connection)))
      (when (and history-table? (not (%history-shape-ok? connection)))
        (%mismatch! connection :malformed nil))
      (let ((applied (and history-table? (%applied-rows connection)))
            (other-objects? (%other-objects? connection)))
        (handler-case (judge-history registry applied
                                     :history-table? history-table?
                                     :other-tables? other-objects?)
          (migration-history-mismatch (condition)
            (%mismatch! connection (migration-history-mismatch-reason condition)
                        (migration-history-mismatch-id condition))))))))

(defun %prepare-history! (connection registry)
  "Under the boot lock: judge the history and, for a fresh database, create
schema_migrations. Return the pending migrations."
  (multiple-value-bind (state pending) (database-history-state connection registry)
    (when (eq state :fresh)
      (%execute-internal! connection
                "CREATE TABLE schema_migrations (id TEXT PRIMARY KEY, checksum TEXT NOT NULL, applied_at TEXT NOT NULL, application_revision TEXT NOT NULL)"))
    pending))

(defun %bootstrap! (connection registry)
  "Step 2 and 3 of MIGRATE-DATABASE!: the boot lock and the judgement. A
lock that cannot be had is MIGRATION-LOCKED."
  (handler-case (with-write-transaction (connection)
                  (%prepare-history! connection registry))
    (database-busy ()
      (error 'migration-locked :path (connection-path connection)))))

(defun %fail-migration! (connection migration index condition)
  "Signal MIGRATION-FAILED for MIGRATION at statement INDEX because of CONDITION."
  (error 'migration-failed :path (connection-path connection)
                           :id (migration-id migration)
                           :statement-index index
                           :cause (type-of condition)))

(defun %run-statements! (connection migration)
  "Run the statements of MIGRATION in order; the first failure is MIGRATION-FAILED."
  (nlet next ((statements (migration-statements migration)) (index 0))
    (unless (endp statements)
      ;; A migration's statements are calling code: they run without the
      ;; authority of the library, whatever binding is in force.
      (handler-case (let ((*library-statement?* nil))
                      (execute! connection (first statements)))
        (database-error (condition)
          (%fail-migration! connection migration index condition)))
      (next (rest statements) (1+ index)))))

(defun %record-migration! (connection migration applied-at application-revision)
  "Insert the history row of MIGRATION."
  (let ((stamp (funcall applied-at)))
    (check-type stamp string)
    (handler-case
        (%execute-internal! connection
                            "INSERT INTO schema_migrations (id, checksum, applied_at, application_revision) VALUES (?, ?, ?, ?)"
                            (migration-id migration) (migration-digest migration)
                            stamp application-revision)
      (database-error (condition)
        (%fail-migration! connection migration nil condition)))))

(defun %apply-migration! (connection migration applied-at application-revision)
  "Apply MIGRATION in a write transaction of its own. A failure of the
transaction itself, its start or its commit, is MIGRATION-FAILED without a
statement index."
  (handler-case
      (with-write-transaction (connection)
        (%run-statements! connection migration)
        (%record-migration! connection migration applied-at application-revision))
    (migration-failed (condition)
      (error condition))
    (database-error (condition)
      (%fail-migration! connection migration nil condition))))

(defun %open-for-migration! (lock)
  "The :MIGRATION connection for LOCK's database. An outside writer that
blocks the opening for the whole busy timeout is MIGRATION-LOCKED too:
nothing has changed at that point."
  (handler-case (open-connection! (database-lock-path lock) :migration)
    (database-busy ()
      (error 'migration-locked :path (database-lock-path lock)))))

(defun migrate-database! (lock registry applied-at application-revision)
  "Bring the database that LOCK names up to REGISTRY and return the list of
the identifiers applied, in order; () when nothing was pending.

LOCK is the DATABASE-LOCK of the database, which the caller took first:
there is no way to migrate a database this process has not locked.
APPLIED-AT is a function of no arguments that returns the current UTC time
as an RFC 3339 string; APPLICATION-REVISION is a non-secret string.

Steps:
1. Open a :MIGRATION connection, which creates a fresh file. An outside
   writer that blocks the opening for the whole busy timeout is
   MIGRATION-LOCKED too. A path with no main file and a -wal beside it is
   refused, DATABASE-UNAVAILABLE :ORPHAN-LOG, and every file stays as it was
   (MD-LIF-110).
2. Take SQLite's write lock with BEGIN IMMEDIATE. A wait that fails is
   MIGRATION-LOCKED; nothing is retried and nothing is changed.
3. Under that lock judge the history. A mismatch is signalled before any
   DDL. For a fresh database, create schema_migrations (id TEXT PRIMARY
   KEY, checksum TEXT NOT NULL, applied_at TEXT NOT NULL,
   application_revision TEXT NOT NULL) in this transaction, and commit.
4. Apply each pending migration in a write transaction of its own: its
   statements in order, then its history row. The first failure rolls
   that migration back whole and signals MIGRATION-FAILED; migrations
   committed before it stay. A statement that holds more than one SQL
   statement fails the migration.
The connection is closed before this returns or a condition leaves."
  (check-type lock database-lock)
  (check-type registry registry)
  (check-type applied-at function)
  (check-type application-revision string)
  (let ((connection (%open-for-migration! lock)))
    (unwind-protect
         (let ((pending (%bootstrap! connection registry)))
           (nlet next ((rest pending) (applied '()))
             (if (endp rest)
                 (nreverse applied)
                 (progn
                   (%apply-migration! connection (first rest) applied-at application-revision)
                   (next (rest rest) (cons (migration-id (first rest)) applied))))))
      (close-connection! connection))))
