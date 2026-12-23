(in-package #:konbini.lib.sqlite)

;;;; Verification (ADR 0005, "Verification, backup, and recovery").

(defstruct (verification-report (:copier nil) (:constructor %make-verification-report)
                                (:predicate nil))
  "What VERIFY-DATABASE found. It holds identifiers and classes, never a
row or a value of the database."
  (sqlite-version "" :read-only t :type string)
  (journal-mode "" :read-only t :type string)
  (history :current :read-only t :type keyword)
  (integrity :ok :read-only t :type (member :ok :failed))
  (foreign-key-tables '() :read-only t :type list))

(defun %open-reader! (path role)
  "Open PATH with ROLE, :VERIFIER or :BACKUP. OPEN-CONNECTION! itself forbids
the checkpoint on close for those roles."
  (open-connection! path role))

(defun %integrity (connection)
  "PRAGMA integrity_check as :OK or :FAILED."
  (if (equal (%query-internal connection "PRAGMA integrity_check") '(("ok")))
      :ok
      :failed))

(defun %foreign-key-tables (connection)
  "The sorted names, without repeats, of the tables in violation."
  (let ((names (mapcar #'first (%query-internal connection "PRAGMA foreign_key_check"))))
    (sort (remove-duplicates names :test #'string=) #'string<)))

(defun %history-of (connection registry)
  "The history state of CONNECTION's database, or the reason of its mismatch."
  (handler-case (values (database-history-state connection registry))
    (migration-history-mismatch (condition)
      (migration-history-mismatch-reason condition))))

(defun verify-database (path registry)
  "Verify the database at PATH against REGISTRY and return a
VERIFICATION-REPORT:
- SQLITE-VERSION: LOADED-SQLITE-VERSION;
- JOURNAL-MODE: what the database reports;
- HISTORY: :CURRENT, :PENDING or :FRESH, or the reason keyword of the
  MIGRATION-HISTORY-MISMATCH, which is not signalled;
- INTEGRITY: :OK when PRAGMA integrity_check answers ok, else :FAILED;
- FOREIGN-KEY-TABLES: the sorted names, without repeats, of the tables
  that PRAGMA foreign_key_check reports a violation in.

It opens a :VERIFIER connection and closes it before returning. It does
not migrate, repair, vacuum or checkpoint, and the octets of the main
database file are the same afterwards; it may leave an empty -wal and
-shm beside the database. An absent file, a file or directory that cannot
be written (:READ-ONLY, although verification only reads: ADR 0005 has it
exit nonzero for a read-only path), or a non-database file signals
DATABASE-UNAVAILABLE, and a journal mode that is not wal
DATABASE-SETTING-REJECTED, as OPEN-CONNECTION! does. PATH is an absolute
native namestring: a relative path, or one holding a NUL character, is a
TYPE-ERROR before anything is opened."
  (check-type path (and string (satisfies %absolute-path-string?)))
  (check-type registry registry)
  (let ((connection (%open-reader! path :verifier)))
    (unwind-protect
         (%make-verification-report
          :sqlite-version (loaded-sqlite-version)
          :journal-mode (getf (connection-settings connection) :journal-mode)
          :history (%history-of connection registry)
          :integrity (%integrity connection)
          :foreign-key-tables (%foreign-key-tables connection))
      (close-connection! connection))))

(defun verification-sound? (report)
  "True when REPORT is of a database that may be kept as a backup or put in
place of another: its history is :CURRENT, :PENDING or :FRESH (a prefix of
the registry, the empty one included), its integrity :OK, its journal mode
wal, and no table has a foreign-key violation. A history mismatch is not
sound. `serve` asks more: VERIFICATION-OK?."
  (check-type report verification-report)
  (and (member (verification-report-history report) '(:current :pending :fresh))
       (eq (verification-report-integrity report) :ok)
       (string= (verification-report-journal-mode report) "wal")
       (endp (verification-report-foreign-key-tables report))
       t))

(defun verification-ok? (report)
  "True when REPORT's history is :CURRENT, its integrity :OK, its journal
mode wal, and no table has a foreign-key violation."
  (check-type report verification-report)
  (and (eq (verification-report-history report) :current)
       (eq (verification-report-integrity report) :ok)
       (string= (verification-report-journal-mode report) "wal")
       (endp (verification-report-foreign-key-tables report))))
