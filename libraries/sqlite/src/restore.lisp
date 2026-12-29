;;;; What the operator commands need beside backup and verification (ADR
;;;; 0005, "Upgrade, rollback, and restore"): the digest of a backup file
;;;; and the replacement of a database by a verified copy of one.

(in-package #:konbini.lib.sqlite)

;;; The digest of a file

(defun %regular-file-at? (path)
  "True when PATH, links followed, is a regular file."
  (multiple-value-bind (ok device inode mode) (sb-unix:unix-stat path)
    (declare (ignore device inode))
    (and ok (= #o100000 (logand +s-ifmt+ mode)))))

(defun file-sha-256 (path)
  "The SHA-256 of the octets of the file at PATH, an absolute native
namestring (anything else is a TYPE-ERROR), as 64 lowercase hexadecimal
digits. It reads the file and changes nothing. DATABASE-UNAVAILABLE :ABSENT
when nothing is at PATH, and :CANNOT-OPEN when what is there is not a
regular file or cannot be read."
  (check-type path (and string (satisfies %absolute-path-string?)))
  (cond ((not (sb-unix:unix-stat path))
         (error 'database-unavailable :path path :reason :absent))
        ((not (%regular-file-at? path))
         (error 'database-unavailable :path path :reason :cannot-open))
        (t
         (handler-case
             (string-downcase
              (format nil "~{~2,'0X~}"
                      (coerce (ironclad:digest-file
                               :sha256 (sb-ext:parse-native-namestring path))
                              'list)))
           (file-error ()
             (error 'database-unavailable :path path :reason :cannot-open))))))

;;; Replacing a database

(alexandria:define-constant +temporary-suffix+ ".restore-tmp"
  :test #'equal
  :documentation "What REPLACE-DATABASE! adds to a database path for its
temporary file.")

(defun %copy-source! (source-path temporary registry)
  "Copy the database at SOURCE-PATH to the new file TEMPORARY with the online
backup API and verify the copy. Its report when it is VERIFICATION-SOUND?;
otherwise NIL and the cause."
  (handler-case
      (let ((source (%open-reader! source-path :backup)))
        (unwind-protect (progn (%create-destination! temporary)
                               (%copy-pages! source temporary))
          (close-connection! source))
        (let ((report (verify-database temporary registry)))
          (if (verification-sound? report)
              (values report nil)
              (values nil :verification))))
    (backup-failed () (values nil :storage))
    (backup-destination-exists () (values nil :storage))
    (database-error (condition) (values nil (type-of condition)))))

(defun %settle-temporary! (temporary)
  "Remove what the verification left beside TEMPORARY and sync it. True when
the file is then alone and synced."
  (%remove-empty-companions! temporary)
  (and (notany (lambda (suffix) (%exists-at? (concatenate 'string temporary suffix)))
               +destination-companions+)
       (sync-path! temporary)))

(defun %checkpoint-live-log! (path)
  "Move every commit in the -wal of the database at PATH into the main file
and empty the log (PRAGMA wal_checkpoint(TRUNCATE)). The caller holds the
database lock. NIL when the log was checkpointed or PATH holds nothing.
NIL too, without a checkpoint, for what is there when it is not a database
SQLite can read, is not in WAL mode (an empty file is one) or is found
corrupt: a direct caller of REPLACE-DATABASE! may replace such a file, and
whatever copy it took is then the only record of the log. Otherwise the type
name of the DATABASE-ERROR that stopped the checkpoint."
  (handler-case
      (when (%exists-at? path)
        ;; A :VERIFIER does not checkpoint when it closes: the pragma is the
        ;; only checkpoint here, and it says when it was not whole.
        (let ((connection (%open-reader! path :verifier)))
          (unwind-protect
               (ematch (%query-internal connection "PRAGMA wal_checkpoint(TRUNCATE)")
                 ((list (list 0 _ _)) nil)
                 ((list (list _ _ _)) 'database-busy))
            (close-connection! connection))))
    (database-unavailable (condition)
      (if (eq (database-unavailable-reason condition) :not-a-database)
          nil
          (type-of condition)))
    (database-setting-rejected () nil)
    (database-statement-failed (condition)
      (if (eq (database-statement-failed-code condition) :corrupt)
          nil
          (type-of condition)))
    (database-error (condition) (type-of condition))))

(defun replace-database! (lock source-path registry)
  "Replace the database that LOCK names with a copy of the database at
SOURCE-PATH, and return the VERIFICATION-REPORT of the database afterwards
(ADR 0005, restore steps 5 and 6).

LOCK is the DATABASE-LOCK of the database, which the caller took first.
SOURCE-PATH is an absolute native namestring and REGISTRY a REGISTRY;
anything else is a TYPE-ERROR before anything is touched. The database file
need not exist.

In order:

1. Remove a temporary file an earlier run left: <database>.restore-tmp and
   its -wal, -shm and -journal. Only the holder of the lock writes them.
2. Copy the source to the temporary file with the online backup API (work
   committed in a WAL beside the source is in the copy; the file is created
   with mode 0600) and verify the copy against REGISTRY. A copy that is not
   VERIFICATION-SOUND? stops here.
3. Sync the temporary file.
4. Checkpoint the database's WAL into its main file, so that no commit is
   in the log alone when step 5 removes it. A checkpoint that cannot be
   whole, a reader of an older snapshot for one, stops here. For a direct
   caller of this function, a file that is not a database SQLite can read,
   is not in WAL mode or is found corrupt is replaced without one.
5. Remove the database's -wal, -shm and -journal. They go before the rename
   and not after it: SQLite would read a WAL that outlived its database as
   the new database's.
6. Rename the temporary file over the database path and sync the
   directory. The lock file is not touched.
7. Verify the database and return the report. The caller judges it.

A SOURCE-PATH that begins with the database's path names the database or a
file beside it that is the database's own (its WAL, its temporary file):
RESTORE-FAILED with the cause :SOURCE, and nothing is touched.

Signal RESTORE-FAILED with the database's path. With the cause
:VERIFICATION, or the type name of the DATABASE-ERROR that stopped the copy
(an absent source is DATABASE-UNAVAILABLE), or that stopped the checkpoint
(DATABASE-BUSY), the database holds what it held and the temporary file is
removed. With the cause :STORAGE a file could not be created, synced,
removed or renamed: when that was step 5 or 6 the database is the old one,
its WAL checkpointed, or the new one."
  (check-type lock database-lock)
  (check-type source-path (and string (satisfies %absolute-path-string?)))
  (check-type registry registry)
  (let* ((path (database-lock-path lock))
         (temporary (concatenate 'string path +temporary-suffix+))
         (renamed? nil))
    (flet ((fail (cause) (error 'restore-failed :path path :cause cause)))
      (when (and (<= (length path) (length source-path))
                 (string= path source-path :end2 (length path)))
        (fail :source))
      (%remove-destination! temporary)
      (unwind-protect
           (multiple-value-bind (report cause) (%copy-source! source-path temporary registry)
             (unless report (fail cause))
             (unless (%settle-temporary! temporary) (fail :storage))
             (let ((stopped (%checkpoint-live-log! path)))
               (when stopped (fail stopped)))
             (dolist (suffix +destination-companions+)
               (%remove-file-quietly! (concatenate 'string path suffix)))
             (when (some (lambda (suffix) (%exists-at? (concatenate 'string path suffix)))
                         +destination-companions+)
               (fail :storage))
             (unless (sb-unix:unix-rename temporary path) (fail :storage))
             (setf renamed? t)
             (unless (sync-path! (%directory-of path)) (fail :storage))
             (verify-database path registry))
        (unless renamed?
          (%remove-destination! temporary))))))
