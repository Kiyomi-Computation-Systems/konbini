(in-package #:konbini.lib.sqlite.tests)

;;;; Online backup (ADR 0005 acceptance criteria 24 and, for the lock file, 8).

(defmacro with-source-and-destination ((source destination source-directory destination-directory)
                                       (registry &key (rows 50)) &body body)
  "BODY with SOURCE a migrated items database holding ROWS rows in its own
directory, DESTINATION a name in another directory, and the two directories
bound."
  (let ((root (gensym "ROOT")))
    `(with-temporary-directory (,root)
       (let* ((,source-directory (sub-directory ,root "source"))
              (,destination-directory (sub-directory ,root "destination"))
              (,registry (items-registry))
              (,source (filled-items-database ,source-directory :rows ,rows))
              (,destination (database-path-in ,destination-directory "copy.db")))
         (declare (ignorable ,source ,destination ,source-directory ,destination-directory
                             ,registry))
         ,@body))))

(defun insert-rows! (connection count prefix)
  "Insert COUNT rows labelled PREFIX-n through CONNECTION in one transaction."
  (with-write-transaction (connection)
    (dotimes (index count)
      (execute! connection "INSERT INTO items (label, qty) VALUES (?, ?)"
                (format nil "~A-~D" prefix index) index))))

(define-test a-backup-of-a-migrated-database-holds-its-rows
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry :rows 50)
    (let ((report (backup-database! source destination registry)))
      (true (verification-ok? report))
      (is eq :current (verification-report-history report))
      (is string= "wal" (verification-report-journal-mode report))
      (is equal (item-labels source) (item-labels destination))
      (is = 50 (length (item-labels destination)))
      (is equal '() (open-descriptors-of (resolved-path destination-directory "copy.db")))
      (is equal '() (open-descriptors-of (resolved-path source-directory "app.db"))))))

(define-test the-copy-is-a-wal-database-on-its-own
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (backup-database! source destination registry)
    (with-connection (connection destination :verifier)
      (is string= "wal" (getf (connection-settings connection) :journal-mode)))))

(define-test work-committed-in-the-wal-is-in-the-copy-and-a-plain-file-copy-lacks-it
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry :rows 5)
    (with-connection (holder source :worker)
      (with-connection (writer source :worker)
        (insert-rows! writer 30 "wal")
        (let ((wal (concatenate 'string source "-wal")))
          (true (plusp (length (read-octets wal))) "the committed rows sit in the WAL")
          ;; A plain copy of the main file alone, opened in a directory of its own.
          (let ((plain (database-path-in destination-directory "plain.db")))
            (copy-main-file! source plain)
            (let ((labels (handler-case (item-labels plain)
                            (database-error () :refused))))
              (true (or (eq labels :refused) (< (length labels) 35))
                    "a main-file-only copy lacks the WAL's rows")
              (false (and (listp labels) (find "wal-0" labels :test #'string=)))))
          (let ((report (backup-database! source destination registry)))
            (true (verification-ok? report))
            (let ((labels (item-labels destination)))
              (is = 35 (length labels))
              (true (find "wal-0" labels :test #'string=))
              (true (find "wal-29" labels :test #'string=)))))))))

(define-test an-uncommitted-write-transaction-is-not-in-the-copy-and-does-not-stop-it
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry :rows 5)
    (with-connection (writer source :worker)
      (raw-execute writer "BEGIN IMMEDIATE")
      (raw-execute writer "INSERT INTO items (label, qty) VALUES ('pending-row', 1)")
      (unwind-protect
           (let ((report (backup-database! source destination registry)))
             (true (verification-ok? report))
             (let ((labels (item-labels destination)))
               (is = 5 (length labels))
               (false (find "pending-row" labels :test #'string=))))
        (raw-execute writer "ROLLBACK")))))

(define-test an-existing-destination-is-refused-and-left-byte-for-byte
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (write-octets! destination (string-octets "precious"))
    (let ((before (read-octets destination)))
      (let ((condition (condition-of (lambda () (backup-database! source destination registry)))))
        (is eq 'backup-destination-exists (type-of condition))
        (is string= destination (database-error-path condition)))
      (true (equalp before (read-octets destination)))
      (is equal '("copy.db") (directory-names destination-directory)))))

(define-test a-directory-or-a-dangling-link-at-the-destination-is-refused
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (let ((directory-destination (concatenate 'string destination-directory "adir"))
          (link (concatenate 'string destination-directory "link.db")))
      (ensure-directories-exist (concatenate 'string directory-destination "/"))
      (make-symlink! "/nonexistent/target" link)
      (is eq 'backup-destination-exists
          (type-of (condition-of (lambda () (backup-database! source directory-destination registry)))))
      (is eq 'backup-destination-exists
          (type-of (condition-of (lambda () (backup-database! source link registry)))))
      (is equal "/nonexistent/target" (sb-unix:unix-readlink link))
      (false (probe-file "/nonexistent/target")))))

(define-test a-history-the-registry-does-not-know-fails-verification-and-removes-the-copy-only
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (let ((newer (registry-of (fixture-migration "0001-other" "CREATE TABLE other (x)")))
          (bystander (database-path-in destination-directory "bystander.txt")))
      (write-octets! bystander (string-octets "keep"))
      (let ((condition (condition-of (lambda () (backup-database! source destination newer)))))
        (is eq 'backup-failed (type-of condition))
        (is eq :verification (backup-failed-cause condition))
        (is string= destination (database-error-path condition)))
      (is equal '("bystander.txt") (directory-names destination-directory))
      (true (equalp (string-octets "keep") (read-octets bystander))))))

(define-test a-history-mismatch-fails-verification
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (raw-run! source "UPDATE schema_migrations SET checksum = 'abc'")
    (let ((condition (condition-of (lambda () (backup-database! source destination registry)))))
      (is eq :verification (backup-failed-cause condition)))
    (is equal '() (directory-names destination-directory))))

(define-test a-foreign-key-violation-fails-verification-and-leaves-no-copy
  (with-temporary-directory (root)
    (let* ((source-directory (sub-directory root "source"))
           (destination-directory (sub-directory root "destination"))
           (source (migrated-path source-directory (family-registry)))
           (destination (database-path-in destination-directory "copy.db")))
      (raw-run! source "PRAGMA foreign_keys = OFF" "INSERT INTO child (parent_id) VALUES (5)")
      (let ((condition (condition-of (lambda () (backup-database! source destination (family-registry))))))
        (is eq 'backup-failed (type-of condition))
        (is eq :verification (backup-failed-cause condition)))
      (is equal '() (directory-names destination-directory))
      (false (probe-file (concatenate 'string destination "-wal")))
      (false (probe-file (concatenate 'string destination "-shm"))))))

(define-test an-integrity-failure-fails-verification
  (with-temporary-directory (root)
    (let* ((source-directory (sub-directory root "source"))
           (destination-directory (sub-directory root "destination"))
           (source (corrupted-items-database source-directory))
           (destination (database-path-in destination-directory "copy.db")))
      (let ((condition (condition-of (lambda () (backup-database! source destination (items-registry))))))
        (is eq :verification (backup-failed-cause condition)))
      (is equal '() (directory-names destination-directory)))))

(define-test an-absent-source-is-unavailable-and-no-destination-is-left
  (with-temporary-directory (root)
    (let ((destination (database-path-in root "copy.db")))
      (let ((condition (condition-of (lambda ()
                                       (backup-database! (database-path-in root "absent.db")
                                                         destination (items-registry))))))
        (is eq 'database-unavailable (type-of condition))
        (is eq :absent (database-unavailable-reason condition)))
      (is equal '() (directory-names root)))))

(define-test a-source-that-is-not-a-database-leaves-no-destination
  (with-temporary-directory (root)
    (let ((source (database-path-in root "garbage.db"))
          (destination (database-path-in root "copy.db")))
      (write-octets! source (string-octets (make-string 300 :initial-element #\x)))
      (is eq :not-a-database
          (reason-of (lambda () (backup-database! source destination (items-registry)))))
      (is equal '("garbage.db") (directory-names root)))))

(define-test an-unwritable-destination-directory-is-a-backup-failure-with-nothing-left
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (let* ((missing (concatenate 'string destination-directory "no-such-directory/copy.db"))
           (condition (condition-of (lambda () (backup-database! source missing registry)))))
      (is eq 'backup-failed (type-of condition))
      (is eq 'database-unavailable (backup-failed-cause condition))
      (is string= missing (database-error-path condition))
      (is equal '() (directory-names destination-directory)))))

(define-test the-lock-file-is-neither-copied-nor-touched
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (let* ((lock-file (database-lock-file-name source)))
      (acquire-database-lock! source)
      (let ((before (read-octets lock-file))
            (before-mode (file-mode-of lock-file)))
        (is = 0 (length before))
        (backup-database! source destination registry)
        (is equal '("copy.db") (directory-names destination-directory)
            "the copy and nothing else: no lock file, no -wal, no -shm")
        (false (find ".lock" (directory-names destination-directory) :test #'search))
        (true (equalp before (read-octets lock-file)))
        (is eql before-mode (file-mode-of lock-file))))))

(define-test a-backup-does-not-change-the-octets-of-the-sources-main-file
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry :rows 20)
    ;; Alone: the source's only connection is the backup's, which must not checkpoint.
    (let ((writer (open-connection! source :worker)))
      (konbini.lib.sqlite::%forbid-checkpoint-on-close! writer)
      (insert-rows! writer 10 "wal")
      (close-connection! writer))
    (let ((wal (concatenate 'string source "-wal")))
      (true (plusp (length (read-octets wal))) "frames were left in the WAL")
      (destructuring-bind (octets wal-size) (file-state source)
        (let ((report (backup-database! source destination registry)))
          (is = 30 (length (item-labels destination)))
          (true (verification-ok? report)))
        (destructuring-bind (after-octets after-wal-size) (file-state source)
          (true (equalp octets after-octets))
          (is eql wal-size after-wal-size))))))

(define-test the-arguments-of-backup-database-are-checked
  (fail (backup-database! 'a "/tmp/b" (items-registry)) 'type-error)
  (fail (backup-database! "/tmp/a" 'b (items-registry)) 'type-error)
  (fail (backup-database! "/tmp/a" "/tmp/b" nil) 'type-error))

(define-test a-backup-report-holds-no-row-value
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry :rows 3)
    (raw-run! source "INSERT INTO items (label, qty) VALUES ('SECRET-MARKER-7731', 1)")
    (let ((report (backup-database! source destination registry)))
      (false (text-contains? "SECRET-MARKER-7731" (prin1-to-string report))))))

(define-test a-read-only-source-file-is-not-backed-up
  (if (running-as-root?)
      (note-root! "a-read-only-source-file-is-not-backed-up")
      (dolist (companions? '(nil t))
        (with-source-and-destination (source destination source-directory destination-directory)
            (registry :rows 4)
          (when companions? (companions-of source))
          (change-mode! source #o444)
          (unwind-protect
               (progn
                 (is eq :read-only (reason-of (lambda () (backup-database! source destination registry))))
                 (false (probe-file destination) "nothing was created"))
            (change-mode! source #o644))))))

(define-test a-source-in-a-read-only-directory-is-not-backed-up
  (if (running-as-root?)
      (note-root! "a-source-in-a-read-only-directory-is-not-backed-up")
      (with-source-and-destination (source destination source-directory destination-directory)
          (registry :rows 4)
        (change-mode! (string-right-trim "/" source-directory) #o555)
        (unwind-protect
             (progn
               (is eq :read-only (reason-of (lambda () (backup-database! source destination registry))))
               (false (probe-file destination)))
          (change-mode! (string-right-trim "/" source-directory) #o755)))))

;;; The backup removes only what it created.

(define-test a-pre-existing-companion-of-the-destination-is-refused-and-untouched
  (dolist (suffix '("-wal" "-shm"))
    (with-source-and-destination (source destination source-directory destination-directory)
        (registry)
      (let ((companion (concatenate 'string destination suffix)))
        (write-octets! companion (string-octets "somebody else's file"))
        (let ((before (read-octets companion))
              (condition (condition-of (lambda () (backup-database! source destination registry)))))
          (is eq 'backup-destination-exists (type-of condition) "suffix ~A" suffix)
          (when condition
            (is string= destination (database-error-path condition)))
          (true (equalp before (read-octets companion)) "the companion is byte for byte untouched")
          (is equal (list (concatenate 'string "copy.db" suffix)) (directory-names destination-directory)))))))

(define-test a-destination-that-appears-after-the-check-is-never-overwritten-or-removed
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (write-octets! destination (string-octets "precious"))
    (let ((before (read-octets destination)))
      ;; The existence check is told the file is absent: the race is that it
      ;; appears between the check and the creation.
      (with-encapsulation ('konbini.lib.sqlite::%exists-at? 'say-absent-thrice
                           (let ((calls 0))
                             (lambda (function &rest arguments)
                               (incf calls)
                               (and (> calls 3) (apply function arguments)))))
        (let ((condition (condition-of (lambda () (backup-database! source destination registry)))))
          (is eq 'backup-destination-exists (type-of condition))
          (when condition
            (is string= destination (database-error-path condition)))))
      (true (equalp before (read-octets destination)) "the file's octets are unchanged")
      (is equal '("copy.db") (directory-names destination-directory)))))

(define-test the-copy-is-created-private
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (true (verification-ok? (backup-database! source destination registry)))
    (multiple-value-bind (ok device inode mode) (sb-unix:unix-stat destination)
      (declare (ignore device inode))
      (true ok)
      (is = #o600 (logand mode #o777)))))

;;; Round two of the adversarial review.

(define-test a-pre-existing-journal-of-the-destination-is-refused-and-untouched
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (let ((journal (concatenate 'string destination "-journal")))
      (write-octets! journal (string-octets "somebody else's journal"))
      (let ((before (read-octets journal))
            (condition (condition-of (lambda () (backup-database! source destination registry)))))
        (is eq 'backup-destination-exists (type-of condition))
        (true (equalp before (read-octets journal)) "the journal is byte for byte untouched")
        (is equal '("copy.db-journal") (directory-names destination-directory))))))

(define-test a-successful-backup-leaves-no-journal-and-a-failed-one-removes-its-own
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (backup-database! source destination registry)
    (false (sb-unix:unix-lstat (concatenate 'string destination "-journal"))))
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry)
    (fail (backup-database! source destination (fixture-registry 3)) 'backup-failed)
    (is equal '() (directory-names destination-directory))))

(define-test a-relative-destination-or-source-is-a-type-error-before-anything-is-created
  (let ((created '())
        (name (format nil "konbini-relative-backup-~36R.db" (random (expt 36 8) (make-random-state t)))))
    (unwind-protect
         (with-source-and-destination (source destination source-directory destination-directory)
             (registry)
           (with-encapsulation ('konbini.lib.sqlite::%create-destination! 'watch
                                (lambda (function &rest arguments)
                                  (push (first arguments) created)
                                  (apply function arguments)))
             (fail (backup-database! source name registry) 'type-error)
             (fail (backup-database! source (concatenate 'string "./" name) registry) 'type-error)
             (fail (backup-database! source "" registry) 'type-error)
             (fail (backup-database! "relative-source.db" destination registry) 'type-error)
             (fail (backup-database! "" destination registry) 'type-error))
           (is equal '() created "no destination was created, not even to be removed")
           (is equal '() (directory-names destination-directory))
           (false (sb-unix:unix-lstat name) "nothing landed in the working directory"))
      (dolist (suffix '("" "-wal" "-shm" "-journal"))
        (let ((leftover (concatenate 'string name suffix)))
          (when (sb-unix:unix-lstat leftover)
            (sb-unix:unix-unlink leftover)))))))

;;; The copy is synced to disk (FL-APP-05)

(defun bk-call-with-syncs (answer function)
  "Call FUNCTION with SYNC-PATH! recording the path of each call. ANSWER, a
function of the path, gives what a call returns, or :REAL for the real sync.
Return the paths in order."
  (let ((paths '()))
    (with-encapsulation ('sync-path! 'bk-syncs
                         (lambda (real path)
                           (push path paths)
                           (let ((given (funcall answer path)))
                             (if (eq given :real) (funcall real path) given))))
      (funcall function))
    (nreverse paths)))

(define-test a-backup-syncs-the-copy-and-its-directory-before-it-returns
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry :rows 3)
    (is equal (list destination (subseq destination-directory
                                        0 (1- (length destination-directory))))
        (bk-call-with-syncs (constantly :real)
                            (lambda () (backup-database! source destination registry))))
    ;; A copy kept without being sound is synced too
    (let* ((copy (database-path-in destination-directory "unjudged.db"))
           (other (registry-of (fixture-migration "0001-other" "CREATE TABLE other (x)"))))
      (true (member copy
                    (bk-call-with-syncs
                     (constantly :real)
                     (lambda () (backup-database! source copy other :require-sound? nil)))
                    :test #'string=)))))

(define-test a-copy-that-cannot-be-synced-is-a-backup-failure-and-is-removed
  (dolist (refused '(:file :directory))
    (with-source-and-destination (source destination source-directory destination-directory)
        (registry :rows 3)
      (let ((condition nil))
        (bk-call-with-syncs
         (lambda (path)
           (if (eq (string= path destination) (eq refused :file)) nil :real))
         (lambda ()
           (setf condition (condition-of
                            (lambda () (backup-database! source destination registry))))))
        (is eq 'backup-failed (type-of condition) "~A" refused)
        (is eq :storage (and (typep condition 'backup-failed) (backup-failed-cause condition))
            "~A" refused)
        (is equal '() (directory-names destination-directory) "~A" refused)))))

(define-test sync-path-answers-nil-for-what-it-cannot-open
  (with-temporary-directory (directory)
    (let ((file (database-path-in directory "there")))
      (write-octets! file (octet-vector 1))
      (true (sync-path! file))
      (true (sync-path! directory))
      (false (sync-path! (database-path-in directory "absent")))
      (false (sync-path! (concatenate 'string file "/below-a-file")))
      (fail (sync-path! "relative") 'type-error))))
