(in-package #:konbini.lib.sqlite.tests)

;;;; What the operator commands of work package 11b need of the library:
;;;; the sound report, the digest of a file, the replacement of a database
;;;; (ADR 0005, "Upgrade, rollback, and restore", steps 5 and 6) and
;;;; interrupts that wait for a call into SQLite to return.

(defun newer-items-registry ()
  "The items registry with one more migration, 0002-more."
  (registry-of (first (registry-migrations (items-registry)))
               (fixture-migration "0002-more" "CREATE TABLE more (x)")))

(defun inode-of (path)
  "The inode number of PATH, or NIL when nothing is there."
  (multiple-value-bind (ok device inode) (sb-unix:unix-lstat path)
    (declare (ignore device))
    (and ok inode)))

(defmacro with-restore-fixture ((database backup directory) (&key (rows 7) (backup-rows 3))
                                &body body)
  "BODY with DATABASE an items database of ROWS rows in DIRECTORY/live/ and
BACKUP an items database of BACKUP-ROWS rows in DIRECTORY/backups/."
  `(with-temporary-directory (,directory)
     (let ((,database (filled-items-database (sub-directory ,directory "live") :rows ,rows))
           (,backup (filled-items-database (sub-directory ,directory "backups")
                                           :rows ,backup-rows :name "taken.db")))
       (declare (ignorable ,database ,backup))
       ,@body)))

;;; The sound report

(define-test a-current-a-pending-and-a-fresh-history-are-sound
  (with-temporary-directory (directory)
    (let ((path (filled-items-database directory :rows 2)))
      (true (verification-sound? (verify-database path (items-registry))))
      (let ((pending (verify-database path (newer-items-registry))))
        (is eq :pending (verification-report-history pending))
        (true (verification-sound? pending))
        (false (verification-ok? pending))))
    (let ((fresh (verify-database (make-database directory "fresh.db") (items-registry))))
      (is eq :fresh (verification-report-history fresh))
      (true (verification-sound? fresh)))))

(define-test a-mismatched-history-a-violation-and-a-damaged-file-are-not-sound
  (with-temporary-directory (directory)
    (let ((path (filled-items-database directory :rows 2)))
      (raw-run! path "UPDATE schema_migrations SET checksum = 'abc'")
      (false (verification-sound? (verify-database path (items-registry)))))
    (let ((path (corrupted-items-database (sub-directory directory "damaged"))))
      (false (verification-sound? (verify-database path (items-registry)))))
    (fail (verification-sound? :current) 'type-error)))

(define-test a-database-with-a-pending-migration-is-backed-up
  ;; `migrate` backs up before it applies (ADR 0005, "Upgrade, rollback, and
  ;; restore"): the history is pending then by definition.
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry :rows 4)
    (let ((report (backup-database! source destination (newer-items-registry))))
      (is eq :pending (verification-report-history report))
      (is equal (item-labels source) (item-labels destination)))))

;;; The digest of a file

(define-test the-digest-of-a-file-is-the-sha-256-of-its-octets-in-lowercase-hexadecimal
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "octets.bin")))
      (write-octets! path (string-octets "konbini"))
      (is string= (sha256-hex (string-octets "konbini")) (file-sha-256 path))
      (write-octets! path (octet-vector))
      (is string= (sha256-hex (octet-vector)) (file-sha-256 path)))
    (let ((path (filled-items-database directory :rows 300)))
      (is string= (sha256-hex (read-octets path)) (file-sha-256 path)))))

(define-test the-digest-of-an-absent-file-or-a-directory-is-unavailable
  (with-temporary-directory (directory)
    (is eq :absent (database-unavailable-reason
                    (condition-of (lambda ()
                                    (file-sha-256 (database-path-in directory "none"))))))
    (is eq 'database-unavailable (type-of (condition-of (lambda () (file-sha-256 directory)))))
    (fail (file-sha-256 "relative.db") 'type-error)))

;;; Replacing a database

(define-test replacing-a-database-gives-it-the-rows-of-the-source
  (with-restore-fixture (database backup directory) ()
    (let* ((expected (item-labels backup))
           (source-octets (read-octets backup))
           (report (replace-database! (acquire-database-lock! database) backup
                                      (items-registry))))
      (true (verification-ok? report))
      (is equal expected (item-labels database))
      (is = 3 (length (item-labels database)))
      (true (equalp source-octets (read-octets backup)) "the source is left as it was")
      (is equal '() (open-descriptors-of (resolved-path (concatenate 'string directory "live/")
                                                        "app.db"))))))

(define-test replacing-leaves-the-lock-file-in-place-and-empty-and-no-temporary-file
  (with-restore-fixture (database backup directory) ()
    (let* ((lock (acquire-database-lock! database))
           (lock-file (concatenate 'string database ".lock"))
           (inode (inode-of lock-file)))
      (replace-database! lock backup (items-registry))
      (is eql inode (inode-of lock-file))
      (is = 0 (length (read-octets lock-file)))
      (is equal '() (remove-if-not (lambda (name) (search "restore" name))
                                   (directory-names (concatenate 'string directory "live/")))))))

(define-test replacing-removes-the-old-wal-shm-and-journal
  (with-restore-fixture (database backup directory) ()
    ;; Octets no database wrote: were they still there after the rename,
    ;; SQLite would read them as the new database's.
    (dolist (suffix '("-wal" "-shm" "-journal"))
      (write-octets! (concatenate 'string database suffix) (string-octets "stale")))
    (replace-database! (acquire-database-lock! database) backup (items-registry))
    (false (inode-of (concatenate 'string database "-journal")))
    (dolist (suffix '("-wal" "-shm"))
      (let ((path (concatenate 'string database suffix)))
        (false (and (inode-of path) (equalp (string-octets "stale") (read-octets path))))))
    (is = 3 (length (item-labels database)))))

(define-test work-in-the-old-wal-does-not-survive-the-replacement
  (with-restore-fixture (database backup directory) ()
    ;; HOLDER stays open, so the rows stay in the WAL: the last connection
    ;; to close would move them into the main file and remove the WAL.
    (let ((expected (item-labels backup)))
      (with-connection (holder database :worker)
        (with-connection (writer database :worker)
          (insert-rows! writer 20 "old"))
        (true (plusp (length (read-octets (concatenate 'string database "-wal"))))
              "the old rows sit in the WAL")
        (replace-database! (acquire-database-lock! database) backup (items-registry)))
      (is equal expected (item-labels database)))))

(define-test a-source-that-is-a-file-of-the-database-itself-replaces-nothing
  (with-restore-fixture (database backup directory) ()
    (let ((lock (acquire-database-lock! database))
          (main (read-octets database)))
      (dolist (suffix '("" "-wal" ".restore-tmp" ".restore-tmp-wal"))
        (let* ((source (concatenate 'string database suffix))
               (condition (condition-of
                           (lambda () (replace-database! lock source (items-registry))))))
          (is eq 'restore-failed (type-of condition) "~A" suffix)
          (is eq :source (restore-failed-cause condition) "~A" suffix)))
      (true (equalp main (read-octets database))))))

(define-test a-backup-that-need-not-be-sound-is-kept-and-its-report-says-what-it-found
  ;; The safety copy `restore` takes of a database this build cannot judge
  ;; (Phase 1 plan, work package 11b, owner decision).
  (with-source-and-destination (source destination source-directory destination-directory)
      (registry :rows 4)
    (let* ((other (registry-of (fixture-migration "0001-other" "CREATE TABLE other (x)")))
           (report (backup-database! source destination other :require-sound? nil)))
      (false (verification-sound? report))
      (is eq :unknown-id (verification-report-history report))
      (is equal (item-labels source) (item-labels destination)))
    ;; A copy of a damaged database is kept, page for page (the backup API
    ;; rewrites a few octets of the header)
    (let* ((damaged (corrupted-items-database (sub-directory source-directory "damaged")))
           (copy (database-path-in destination-directory "damaged-copy.db"))
           (report (backup-database! damaged copy registry :require-sound? nil)))
      (false (and report (verification-sound? report)))
      (is = (length (read-octets damaged)) (length (read-octets copy)))
      (false (mismatch (subseq (read-octets damaged) 100) (subseq (read-octets copy) 100))))
    ;; A copy that cannot be made is still a failure
    (let ((condition (condition-of
                      (lambda ()
                        (backup-database! (database-path-in source-directory "none.db")
                                          (database-path-in destination-directory "b.db")
                                          registry :require-sound? nil)))))
      (true (typep condition 'database-error)))))

(define-test a-source-whose-history-is-a-prefix-replaces-and-is-reported-pending
  (with-restore-fixture (database backup directory) ()
    (let ((report (replace-database! (acquire-database-lock! database) backup
                                     (newer-items-registry))))
      (is eq :pending (verification-report-history report))
      (true (verification-sound? report))
      (is = 3 (length (item-labels database))))))

(define-test a-source-that-fails-verification-replaces-nothing
  (with-restore-fixture (database backup directory) ()
    (raw-run! backup "UPDATE schema_migrations SET checksum = 'abc'")
    (with-connection (holder database :worker)
      (with-connection (writer database :worker)
        (insert-rows! writer 5 "kept"))
      (let ((before (item-labels database))
            (main (read-octets database))
            (condition (condition-of
                        (lambda ()
                          (replace-database! (acquire-database-lock! database) backup
                                             (items-registry))))))
        (is eq 'restore-failed (type-of condition))
        (is eq :verification (restore-failed-cause condition))
        (is string= database (database-error-path condition))
        (true (equalp main (read-octets database)))
        (is equal before (item-labels database))))
    (is equal '() (remove-if-not (lambda (name) (search "restore" name))
                                 (directory-names (concatenate 'string directory "live/"))))))

(define-test an-absent-source-or-one-that-is-no-database-replaces-nothing
  (with-restore-fixture (database backup directory) ()
    (let ((main (read-octets database))
          (lock (acquire-database-lock! database))
          (text (database-path-in directory "text.db")))
      (write-octets! text (string-octets "this is not a database, not at all, no"))
      (dolist (source (list (database-path-in directory "none.db") text))
        (let ((condition (condition-of
                          (lambda () (replace-database! lock source (items-registry))))))
          (is eq 'restore-failed (type-of condition))
          (is eq 'database-unavailable (restore-failed-cause condition))))
      (true (equalp main (read-octets database)))
      (is = 7 (length (item-labels database))))))

(define-test a-temporary-file-left-by-an-earlier-run-does-not-stop-a-replacement
  (with-restore-fixture (database backup directory) ()
    (dolist (suffix '("" "-wal" "-shm" "-journal"))
      (write-octets! (concatenate 'string database ".restore-tmp" suffix)
                     (string-octets "left behind")))
    (replace-database! (acquire-database-lock! database) backup (items-registry))
    (is = 3 (length (item-labels database)))
    (is equal '() (remove-if-not (lambda (name) (search "restore" name))
                                 (directory-names (concatenate 'string directory "live/"))))))

(define-test a-database-that-does-not-exist-yet-is-created-by-the-replacement
  (with-restore-fixture (database backup directory) ()
    (let ((absent (database-path-in (sub-directory directory "empty") "app.db")))
      (true (verification-ok? (replace-database! (acquire-database-lock! absent) backup
                                                 (items-registry))))
      (is = 3 (length (item-labels absent))))))

(define-test the-arguments-of-replace-database-are-checked
  (with-restore-fixture (database backup directory) ()
    (fail (replace-database! database backup (items-registry)) 'type-error)
    (fail (replace-database! (acquire-database-lock! database) "relative.db" (items-registry))
        'type-error)
    (fail (replace-database! (acquire-database-lock! database) backup :registry) 'type-error)
    (is = 7 (length (item-labels database)))))

;;; Interrupts and calls into SQLite

(define-test an-interrupt-waits-for-a-call-into-sqlite-to-return
  ;; A thread waits in SQLite, up to the busy timeout, for a write lock that
  ;; another connection holds. An interrupt that unwound it there would leave
  ;; SQLite's own locks held. The interrupt is sent 0.2 seconds into the wait
  ;; and must run when the wait is over.
  (with-temporary-directory (directory)
    (let ((path (filled-items-database directory :rows 1))
          (entered (sb-thread:make-semaphore))
          (began-at nil)
          (interrupted-at nil))
      (with-connection (holder path :worker)
        ;; Not WITH-CONNECTION: were the interrupt to unwind out of SQLite,
        ;; closing WAITER would wait for ever, and the test must fail instead.
        (let ((waiter (open-connection! path :worker)))
          (with-write-transaction (holder)
            (let ((thread
                    (spawn (lambda ()
                             (catch :interrupted
                               (setf began-at (get-internal-real-time))
                               (sb-thread:signal-semaphore entered)
                               (handler-case (with-write-transaction (waiter) :begun)
                                 (database-busy () :busy)))))))
              (await entered "the waiting thread")
              (sleep 0.2)
              (sb-thread:interrupt-thread
               thread (lambda ()
                        (setf interrupted-at (get-internal-real-time))
                        (throw :interrupted :thrown)))
              (let ((outcome (join-within thread "the waiting thread")))
                (is equal '(:ok :thrown) outcome)
                (true interrupted-at "the interrupt ran")
                (true (and interrupted-at
                           (>= (- interrupted-at began-at)
                               (* internal-time-units-per-second
                                  (/ (- +busy-timeout-ms+ 1000) 1000))))
                      "the interrupt ran before the wait in SQLite was over"))))
          ;; The connection the interrupt met is still usable and closes.
          (is equal '(:ok 1)
              (join-within (spawn (lambda ()
                                    (prog1 (query-value waiter "SELECT count(*) FROM items")
                                      (close-connection! waiter))))
                           "the use of the connection afterwards")))))))
