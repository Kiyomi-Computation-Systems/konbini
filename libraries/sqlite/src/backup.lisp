(in-package #:konbini.lib.sqlite)

;;;; Online backup (ADR 0005, "Verification, backup, and recovery").

;;; Native functions cl-sqlite does not bind: the online backup API.

(cffi:defcfun ("sqlite3_backup_init" %sqlite3-backup-init) :pointer
  (destination :pointer) (destination-name :string)
  (source :pointer) (source-name :string))
(cffi:defcfun ("sqlite3_backup_step" %sqlite3-backup-step) :int
  (backup :pointer) (pages :int))
(cffi:defcfun ("sqlite3_backup_finish" %sqlite3-backup-finish) :int
  (backup :pointer))

(defconstant +sqlite-done+ 101 "SQLITE_DONE.")

(defun %result-code-keyword (code)
  "The keyword of the primary SQLite result CODE the library reports."
  (case (logand code #xff)
    (8 :readonly) (10 :ioerr) (11 :corrupt) (13 :full) (14 :cantopen)
    (t :error)))

(defun %signal-backup-result! (code path)
  "Signal the condition of ours for a result CODE of the backup API that is
not SQLITE_DONE."
  (case (logand code #xff)
    ((5 6) (error 'database-busy :path path))
    (t (error 'database-statement-failed :path path
                                         :code (%result-code-keyword code)))))

(defun %copy-pages! (source destination-path)
  "Copy the whole main database of the open :BACKUP connection SOURCE into
a new database file at DESTINATION-PATH in one backup step. The destination
handle is opened here, raw, and closed before this returns."
  (let ((destination (with-translated-errors (destination-path :open)
                       (%connect! destination-path))))
    (unwind-protect
         (let ((backup (with-sqlite-floats
                         (%sqlite3-backup-init (sqlite::handle destination) "main"
                                               (%db-pointer source) "main"))))
           (when (cffi:null-pointer-p backup)
             (error 'database-statement-failed :path destination-path :code :error))
           (let ((code (with-sqlite-floats
                         (unwind-protect (%sqlite3-backup-step backup -1)
                           (%sqlite3-backup-finish backup)))))
             (unless (= code +sqlite-done+)
               (%signal-backup-result! code (connection-path source)))))
      (%close-destination-handle! destination destination-path))))

(defun %close-destination-handle! (handle path)
  "Close the raw destination HANDLE. A failure of the close is translated;
the handle is not used again either way."
  (with-translated-errors (path :statement)
    (with-sqlite-floats (sqlite:disconnect handle))))

(defun %exists-at? (path)
  "True when anything is at PATH, a dangling symbolic link and a directory
included: lstat(2) does not follow a link."
  (and (sb-unix:unix-lstat path) t))

;;; Linux values, the same on x86-64 and arm64 (see src/lock.lisp).
(defconstant +o-wronly+ 1 "O_WRONLY on Linux.")
(defconstant +o-creat+ #o100 "O_CREAT on Linux.")
(defconstant +o-excl+ #o200 "O_EXCL on Linux.")
(defconstant +eexist+ 17 "EEXIST on Linux.")
(defconstant +backup-file-mode+ #o600 "The mode of a created backup file.")

(alexandria:define-constant +destination-companions+ '("-wal" "-shm" "-journal")
  :test #'equal
  :documentation "The files SQLite may make beside a database file. A
rollback journal is one too: SQLite deletes a hot one when it opens the
database, so a journal that was there before the backup would be lost.")

(defun %destination-taken? (destination-path)
  "True when anything exists at DESTINATION-PATH or at its -wal, -shm or
-journal."
  (some (lambda (suffix) (%exists-at? (concatenate 'string destination-path suffix)))
        (cons "" +destination-companions+)))

(defun %create-destination! (destination-path)
  "Create the file DESTINATION-PATH with open(2) O_CREAT|O_EXCL|O_WRONLY, mode
0600, and close it. EEXIST is BACKUP-DESTINATION-EXISTS, and nothing is
removed; any other errno is BACKUP-FAILED with the cause DATABASE-UNAVAILABLE.
After this returns the file is ours: it is the only file the call may remove,
besides the -wal and -shm that SQLite makes beside it."
  (let ((descriptor (sb-alien:alien-funcall
                     (sb-alien:extern-alien "open" (function sb-alien:int sb-alien:c-string
                                                             sb-alien:int sb-alien:unsigned-int))
                     destination-path (logior +o-creat+ +o-excl+ +o-wronly+ +o-cloexec+)
                     +backup-file-mode+)))
    (cond ((minusp descriptor)
           (if (= (sb-alien:get-errno) +eexist+)
               (error 'backup-destination-exists :path destination-path)
               (error 'backup-failed :path destination-path :cause 'database-unavailable)))
          (t (%close-descriptor descriptor)
             (values)))))

(defun %remove-file-quietly! (path)
  "unlink(2) of PATH when something is there; no failure is reported."
  (when (%exists-at? path)
    (sb-unix:unix-unlink path))
  (values))

(defun %remove-destination! (destination-path)
  "Remove the destination file and its -wal, -shm and -journal companions,
nothing else. A companion is there only if this call made it: the call is
refused when one existed before."
  (dolist (suffix (cons "" +destination-companions+))
    (%remove-file-quietly! (concatenate 'string destination-path suffix)))
  (values))

(defun %file-size (path)
  "The size of the file PATH in octets, or NIL when it is absent."
  (multiple-value-bind (ok device inode mode links uid gid rdev size) (sb-unix:unix-stat path)
    (declare (ignore device inode mode links uid gid rdev))
    (and ok size)))

(defun %remove-empty-companions! (destination-path)
  "Remove the -wal and -shm that the verification of the copy left beside it
when the -wal holds no frame: only the verifier had the copy open, and it
wrote nothing, so they carry nothing. A -wal with content stays."
  (when (eql 0 (%file-size (concatenate 'string destination-path "-wal")))
    (%remove-file-quietly! (concatenate 'string destination-path "-wal"))
    (%remove-file-quietly! (concatenate 'string destination-path "-shm")))
  (values))

(defun sync-path! (path)
  "fsync(2) of the file or directory at PATH, an absolute native namestring
(anything else is a TYPE-ERROR). True when it was synced, NIL when it could
not be opened or synced. A directory is synced to make a new name in it
durable."
  (check-type path (and string (satisfies %absolute-path-string?)))
  (multiple-value-bind (descriptor) (sb-unix:unix-open path sb-unix:o_rdonly 0)
    (and descriptor
         (unwind-protect
              (zerop (sb-alien:alien-funcall
                      (sb-alien:extern-alien "fsync" (function sb-alien:int sb-alien:int))
                      descriptor))
           (%close-descriptor descriptor)))))

(defun %copy-and-verify (source destination-path registry require-sound?)
  "Copy and verify the copy: its report, or NIL and the cause, the type name
of the DATABASE-ERROR or :VERIFICATION. Without REQUIRE-SOUND? a copy that
was made whole is kept whatever its verification says: the first value is
then the report, or :UNREADABLE when the copy could not be read to be
verified."
  (handler-case
      (progn
        (%copy-pages! source destination-path)
        (let ((report (handler-case (verify-database destination-path registry)
                        (database-error (condition)
                          (if require-sound?
                              (error condition)
                              :unreadable)))))
          (if (or (not require-sound?) (verification-sound? report))
              (values report nil)
              (values nil :verification))))
    (database-error (condition)
      (values nil (type-of condition)))))

(defun %sync-backup! (destination-path)
  "Sync the copy at DESTINATION-PATH and then the directory that names it.
BACKUP-FAILED with the cause :STORAGE when either cannot be synced."
  (unless (and (sync-path! destination-path)
               (sync-path! (%directory-of destination-path)))
    (error 'backup-failed :path destination-path :cause :storage)))

(defun backup-database! (source-path destination-path registry &key (require-sound? t))
  "Copy the database at SOURCE-PATH to a new file at DESTINATION-PATH with
SQLite's online backup API, then verify the copy, and return the copy's
VERIFICATION-REPORT. The copy and its directory are synced to disk before
this returns, so a caller may then change what the copy protects. It takes
no database lock and may run beside a
process that is writing the source: work committed in the WAL is in the
copy.

SOURCE-PATH and DESTINATION-PATH are absolute native namestrings: a relative
path, or one holding a NUL character, is a TYPE-ERROR before anything is
opened or created.

Signal BACKUP-DESTINATION-EXISTS, and touch nothing, when anything exists
at DESTINATION-PATH or at its -wal, -shm or -journal (a link, even a
dangling one, and a directory included). The destination file is then created by this
call with open(2) O_CREAT|O_EXCL, mode 0600, before SQLite opens it: a file
that appears after the check is BACKUP-DESTINATION-EXISTS too and is never
written or removed, and a creation that fails any other way is BACKUP-FAILED
with the cause DATABASE-UNAVAILABLE. The source is read through a :BACKUP connection; a
source file or directory that cannot be written is DATABASE-UNAVAILABLE
:READ-ONLY, as for every role. When
the copy fails, or the copy's report is not VERIFICATION-SOUND? against
REGISTRY (a history with pending migrations is sound: `migrate` backs up
before it applies them), remove the destination file and its -wal, -shm and -journal
companions, all of which this call made and nothing else, and signal BACKUP-FAILED with the cause;
a copy that cannot be synced is removed the same way, with the cause :STORAGE. The lock file of
the source is not copied.

With REQUIRE-SOUND? false a copy that was made whole is kept whatever its
verification says, and the value is its report, or NIL when the copy could
not be read to be verified: it is how `restore` keeps a copy of a database
this build cannot judge, one with a history it does not know or with damage.
A copy that cannot be made is BACKUP-FAILED as before. The sidecar manifest of ADR 0005 is written by
the backup command, not here."
  (check-type source-path (and string (satisfies %absolute-path-string?)))
  (check-type destination-path (and string (satisfies %absolute-path-string?)))
  (check-type registry registry)
  (when (%destination-taken? destination-path)
    (error 'backup-destination-exists :path destination-path))
  (let ((source (%open-reader! source-path :backup))
        (created? nil)
        (done? nil))
    (unwind-protect
         (multiple-value-bind (report cause)
             (unwind-protect (progn (%create-destination! destination-path)
                                    (setf created? t)
                                    (%copy-and-verify source destination-path registry
                                                      require-sound?))
               (close-connection! source))
           (cond (report (%remove-empty-companions! destination-path)
                         (%sync-backup! destination-path)
                         (setf done? t)
                         (if (eq report :unreadable) nil report))
                 (t (error 'backup-failed :path destination-path :cause cause))))
      (when (and created? (not done?))
        (%remove-destination! destination-path)))))
