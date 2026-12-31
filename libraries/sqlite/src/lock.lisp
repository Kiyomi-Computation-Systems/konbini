(in-package #:konbini.lib.sqlite)

;;;; The database lock (ADR 0005, "Database lock"): flock(2) on
;;;; <database path>.lock, exclusive, never waited for, held until the
;;;; process exits. It is the one process-wide state of this library.

(defstruct (database-lock (:copier nil) (:constructor %make-database-lock)
                          (:predicate nil))
  "The right of this process to write the database at PATH. There is no
way to release it."
  (path "" :read-only t :type string))

(defvar *held-locks* (make-hash-table :test 'equal)
  "The locks this process holds, from lock file name (directory resolved)
to DATABASE-LOCK. The one global of the library; guarded by
*HELD-LOCKS-MUTEX*. Entries are never removed.")

(defvar *held-locks-mutex* (sb-thread:make-mutex :name "database locks")
  "The mutex of *HELD-LOCKS*.")

;;; Linux values, the same on x86-64 and arm64. SB-UNIX exports O_CREAT,
;;; O_RDWR, EWOULDBLOCK and ENOENT; it has no O_CLOEXEC, and the system
;;; does not depend on sb-posix, so these two are written as numbers.
(defconstant +o-cloexec+ #o2000000 "O_CLOEXEC on Linux.")
(defconstant +lock-exclusive-nonblocking+ (logior 2 4) "LOCK_EX or LOCK_NB.")
(defconstant +lock-file-mode+ #o600 "The mode of a created lock file.")
(defconstant +enotdir+ 20 "ENOTDIR on Linux.")
(defconstant +eloop+ 40 "ELOOP on Linux.")
(defconstant +s-ifdir+ #o040000 "A directory.")
(defconstant +s-iflnk+ #o120000 "A symbolic link.")

(defun database-lock-file-name (database-path)
  "The lock file of DATABASE-PATH: the same string with .lock appended. Pure."
  (check-type database-path string)
  (concatenate 'string database-path ".lock"))

(defun %directory? (native-name)
  "True when NATIVE-NAME, a native namestring, is a directory (a link to one
is followed)."
  (multiple-value-bind (ok device inode mode) (sb-unix:unix-stat native-name)
    (declare (ignore device inode))
    (and ok (= +s-ifdir+ (logand mode +s-ifmt+)))))

(defun database-directory-writable? (database-path)
  "True when the directory that holds DATABASE-PATH, an absolute native namestring, exists,
links followed, and this process may create a file in it. When it is false no database and
no lock file can be made there. The database file itself need not exist. An answer is out
of date as soon as it is given."
  (check-type database-path (and string (satisfies %absolute-path-string?)))
  (let ((directory (%directory-of database-path)))
    ;; W_OK and X_OK: a name in a directory cannot be reached without the second
    (and (%directory? directory) (zerop (%access directory 3)))))

(defun database-file-absent? (database-path)
  "True when nothing is at DATABASE-PATH, an absolute native namestring, or its directory
does not exist: lstat(2) answers ENOENT or ENOTDIR. False when anything is there, a
dangling link included, and when it cannot be told: in a directory that this process may
not search a file is not absent, where OPEN-CONNECTION! says :ABSENT."
  (check-type database-path (and string (satisfies %absolute-path-string?)))
  (multiple-value-bind (there? errno) (sb-unix:unix-lstat database-path)
    (and (not there?) (or (= errno sb-unix:enoent) (= errno +enotdir+)))))

(defun %symbolic-link? (native-name)
  "True when the last component of NATIVE-NAME is a symbolic link, dangling
or not: lstat(2) does not follow it."
  (multiple-value-bind (ok device inode mode) (sb-unix:unix-lstat native-name)
    (declare (ignore device inode))
    (and ok (= +s-iflnk+ (logand mode +s-ifmt+)))))

(defun lock-file-key (database-path lock-file)
  "The name of LOCK-FILE with its directory part resolved by TRUENAME, the
key of *HELD-LOCKS*. Signal DATABASE-LOCK-UNAVAILABLE with ENOENT when the
directory does not exist and with ENOTDIR when what is there is not a
directory."
  (let* ((slash (position #\/ lock-file :from-end t))
         (directory (subseq lock-file 0 (if slash (1+ slash) 0)))
         (resolved (probe-file (sb-ext:parse-native-namestring
                                directory nil *default-pathname-defaults* :as-directory t))))
    (unless resolved
      (error 'database-lock-unavailable :path database-path :errno sb-unix:enoent))
    (unless (%directory? (sb-ext:native-namestring resolved))
      (error 'database-lock-unavailable :path database-path :errno +enotdir+))
    (concatenate 'string (sb-ext:native-namestring resolved)
                 (subseq lock-file (if slash (1+ slash) 0)))))

(defun %open-lock-file (name)
  "open(2) of NAME for reading and writing, created with mode 0600 when
absent, close-on-exec. The descriptor, or NIL and the errno."
  (let ((descriptor (sb-alien:alien-funcall
                     (sb-alien:extern-alien "open" (function sb-alien:int sb-alien:c-string
                                                             sb-alien:int sb-alien:unsigned-int))
                     name (logior sb-unix:o_creat sb-unix:o_rdwr +o-cloexec+) +lock-file-mode+)))
    (if (minusp descriptor)
        (values nil (sb-alien:get-errno))
        descriptor)))

(defun %flock-exclusive-nonblocking (descriptor)
  "flock(2) of DESCRIPTOR, exclusive and not waiting. T, or NIL and the errno."
  (if (zerop (sb-alien:alien-funcall
              (sb-alien:extern-alien "flock" (function sb-alien:int sb-alien:int sb-alien:int))
              descriptor +lock-exclusive-nonblocking+))
      t
      (values nil (sb-alien:get-errno))))

(defun %close-descriptor (descriptor)
  "close(2) of DESCRIPTOR."
  (sb-alien:alien-funcall (sb-alien:extern-alien "close" (function sb-alien:int sb-alien:int))
                          descriptor))

(defun take-lock-file! (database-path name)
  "Open the lock file NAME and flock it, and return the new DATABASE-LOCK
for DATABASE-PATH. Signal DATABASE-LOCK-HELD or DATABASE-LOCK-UNAVAILABLE."
  (multiple-value-bind (descriptor open-errno) (%open-lock-file name)
    (unless descriptor
      (error 'database-lock-unavailable :path database-path :errno open-errno))
    (multiple-value-bind (locked? lock-errno) (%flock-exclusive-nonblocking descriptor)
      (cond (locked? (%make-database-lock :path (copy-seq database-path)))
            (t (%close-descriptor descriptor)
               (if (= lock-errno sb-unix:ewouldblock)
                   (error 'database-lock-held :path database-path)
                   (error 'database-lock-unavailable :path database-path :errno lock-errno)))))))

(defun acquire-database-lock! (database-path)
  "Take the lock of the database at DATABASE-PATH, an absolute native
namestring (a string that does not begin with a slash is a TYPE-ERROR, and
nothing is opened), and return the DATABASE-LOCK. The database file need
not exist; its directory must, and it must be a directory. A database path
whose last component is a symbolic link, dangling or not, is refused (the
link and its target would get two lock files, and two processes using the
two spellings would both run): DATABASE-LOCK-UNAVAILABLE with ELOOP (40),
checked with lstat(2) before the lock file is opened. A directory part that
is a symbolic link is followed.

The lock file is opened once (created empty when absent, with the
close-on-exec flag so that no child process inherits the lock) and
flock(2) is called on it, exclusive and non-blocking, through sb-alien.
The descriptor stays open for the life of the process. The file is never
read, written, truncated or removed.

A second call in this process for the same lock file returns the same
DATABASE-LOCK (EQ) and does not open the file again; the lock file is
identified by its name with the directory part resolved, so two spellings
of one directory are one lock. Calls from several threads are safe.

Signal DATABASE-LOCK-HELD when another process holds the lock; the
descriptor just opened is closed. Signal DATABASE-LOCK-UNAVAILABLE with
the errno when the file cannot be created or opened (ENOENT for a directory
that does not exist, ENOTDIR for a directory part that is a file), when the
path is a symbolic link (ELOOP), or flock fails any other way. sb-posix:lockf is not used (ADR 0005)."
  (check-type database-path (and string (satisfies %absolute-path-string?)))
  (when (%symbolic-link? database-path)
    (error 'database-lock-unavailable :path database-path :errno +eloop+))
  (let ((key (lock-file-key database-path (database-lock-file-name database-path))))
    (sb-thread:with-mutex (*held-locks-mutex*)
      (or (gethash key *held-locks*)
          (setf (gethash key *held-locks*) (take-lock-file! database-path key))))))
