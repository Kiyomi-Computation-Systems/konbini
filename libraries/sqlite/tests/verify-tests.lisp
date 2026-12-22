(in-package #:konbini.lib.sqlite.tests)

;;;; Verification (ADR 0005 acceptance criterion 23).

(defparameter *marker* "SECRET-MARKER-7731"
  "A value placed in a row that no report may show.")

(defun file-state (path)
  "The octets of the database file PATH and the size of its -wal, NIL when absent."
  (list (read-octets path)
        (let ((wal (read-octets (concatenate 'string path "-wal"))))
          (and wal (length wal)))))

(defun check-verification-leaves-file-alone (path registry)
  "Verify PATH against REGISTRY and assert that the main file's octets, and
the size of the -wal where there was one, are the same afterwards. Return the
report."
  (destructuring-bind (octets wal-size) (file-state path)
    (let ((report (verify-database path registry)))
      (destructuring-bind (after-octets after-wal-size) (file-state path)
        (true (equalp octets after-octets) "the main file's octets are unchanged")
        (when wal-size
          (is eql wal-size after-wal-size "no checkpoint ran")))
      report)))

(define-test a-clean-migrated-database-verifies
  (with-temporary-directory (directory)
    (let* ((registry (fixture-registry 2))
           (path (migrated-path directory registry))
           (report (check-verification-leaves-file-alone path registry)))
      (is eq :current (verification-report-history report))
      (is eq :ok (verification-report-integrity report))
      (is equal '() (verification-report-foreign-key-tables report))
      (is string= "wal" (verification-report-journal-mode report))
      (is string= (loaded-sqlite-version) (verification-report-sqlite-version report))
      (true (verification-ok? report))
      (is equal '() (open-descriptors-of (resolved-path directory "app.db"))))))

(define-test a-foreign-key-violation-lists-its-tables-sorted-and-once
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (family-registry)))
          (tables '("tango" "alpha" "mike" "bravo" "zulu" "charlie" "kilo" "delta" "zeta" "child")))
      (apply #'raw-run! path "PRAGMA foreign_keys = OFF"
             (mapcan (lambda (table)
                       (list (format nil "INSERT INTO ~A (parent_id) VALUES (91)" table)
                             (format nil "INSERT INTO ~A (parent_id) VALUES (92)" table)))
                     tables))
      (let ((report (check-verification-leaves-file-alone path (family-registry))))
        (is equal (sort (copy-list tables) #'string<) (verification-report-foreign-key-tables report))
        (is eq :ok (verification-report-integrity report))
        (is eq :current (verification-report-history report))
        (false (verification-ok? report))))))

(define-test a-clean-family-database-has-no-violation
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (family-registry))))
      (raw-run! path "INSERT INTO parent VALUES (1)" "INSERT INTO child (parent_id) VALUES (1)")
      (true (verification-ok? (verify-database path (family-registry)))))))

;;; The corruption recipe: a table whose rows are indexed by a UNIQUE
;;; column, closed with no WAL left, and one stored label overwritten in the
;;; file by another of the same length. The table and its index then
;;; disagree, which PRAGMA integrity_check reports as rows ("row 7 missing
;;; from index ..."), while the file is still a database that opens.

(defun corrupt-first-label! (path label replacement)
  "Overwrite the first occurrence of the octets of LABEL in the file PATH by
the octets of REPLACEMENT, which have the same length. Return the offset."
  (let* ((octets (read-octets path))
         (needle (string-octets label))
         (offset (search needle octets)))
    (assert offset)
    (replace octets (string-octets replacement) :start1 offset)
    (write-octets! path octets)
    offset))

(defun corrupted-items-database (directory)
  "A database whose table and index disagree, and the registry it follows."
  (let ((path (filled-items-database directory :rows 300)))
    (is equal '() (open-descriptors-of (resolved-path directory "app.db")))
    (false (probe-file (concatenate 'string path "-wal")) "the WAL is gone")
    (corrupt-first-label! path "label-0150-padding-padding-padding"
                          "label-ZZZZ-padding-padding-padding")
    path))

(define-test an-injected-integrity-failure-is-reported-as-failed
  (with-temporary-directory (directory)
    (let* ((path (corrupted-items-database directory))
           (report (check-verification-leaves-file-alone path (items-registry))))
      (is eq :failed (verification-report-integrity report))
      (is eq :current (verification-report-history report))
      (is equal '() (verification-report-foreign-key-tables report))
      (false (verification-ok? report)))))

(define-test a-file-that-is-not-a-database-is-unavailable
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "garbage.db")))
      (write-octets! path (string-octets (make-string 300 :initial-element #\x)))
      (let ((before (read-octets path)))
        (is eq :not-a-database
            (reason-of (lambda () (verify-database path (items-registry)))))
        (true (equalp before (read-octets path)))))))

(define-test an-absent-file-is-unavailable-and-nothing-is-created
  (with-temporary-directory (directory)
    (let ((path (database-path-in directory "absent.db")))
      (is eq :absent (reason-of (lambda () (verify-database path (items-registry)))))
      (true (directory-empty? directory)))))

(define-test each-history-mismatch-is-the-reports-history-and-is-not-signalled
  (flet ((verdict (setup registry-count migrated-count)
           (with-temporary-directory (directory)
             (let ((path (migrated-path directory (fixture-registry migrated-count))))
               (when setup (apply #'raw-run! path setup))
               (let ((report (check-verification-leaves-file-alone
                              path (fixture-registry registry-count))))
                 (false (verification-ok? report))
                 (verification-report-history report))))))
    (is eq :unknown-id (verdict nil 2 3))
    (is eq :checksum (verdict '("UPDATE schema_migrations SET checksum = 'abc' WHERE id = '0001-m1'") 3 3))
    (is eq :gap (verdict '("DELETE FROM schema_migrations WHERE id = '0001-m1'") 3 3))
    (is eq :out-of-order
        (verdict '("UPDATE schema_migrations SET id = 'tmp' WHERE id = '0001-m1'"
                   "UPDATE schema_migrations SET id = '0001-m1' WHERE id = '0002-m2'"
                   "UPDATE schema_migrations SET id = '0002-m2' WHERE id = 'tmp'")
                 3 2))
    (is eq :malformed
        (verdict '("DROP TABLE schema_migrations"
                   "CREATE TABLE schema_migrations (id TEXT PRIMARY KEY)")
                 2 2))
    (is eq :no-history
        (verdict '("DROP TABLE schema_migrations") 2 2))))

(define-test pending-and-fresh-databases-are-reported-and-are-not-ok
  (with-temporary-directory (directory)
    (let ((pending (check-verification-leaves-file-alone
                    (migrated-path directory (fixture-registry 1) "pending.db")
                    (fixture-registry 2)))
          (fresh (check-verification-leaves-file-alone
                  (make-database directory "fresh.db") (fixture-registry 2))))
      (is eq :pending (verification-report-history pending))
      (false (verification-ok? pending))
      (is eq :fresh (verification-report-history fresh))
      (false (verification-ok? fresh)))))

(define-test the-report-shows-no-row-value
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (family-registry))))
      (raw-run! path "PRAGMA foreign_keys = OFF"
                (format nil "INSERT INTO child (parent_id, note) VALUES (77, '~A')" *marker*))
      (is equal (list (list *marker*))
          (raw-rows path "SELECT note FROM child") "the marker is in the database")
      (let* ((report (verify-database path (family-registry)))
             (texts (list (prin1-to-string report) (princ-to-string report)
                          (format nil "~S" (verification-report-sqlite-version report))
                          (format nil "~S" (verification-report-journal-mode report))
                          (format nil "~S" (verification-report-history report))
                          (format nil "~S" (verification-report-integrity report))
                          (format nil "~S" (verification-report-foreign-key-tables report)))))
        (is equal '("child") (verification-report-foreign-key-tables report))
        (dolist (text texts)
          (false (text-contains? *marker* text)))
        (false (text-contains? "77" (format nil "~S" (verification-report-foreign-key-tables report))))))))

(define-test verification-leaves-the-octets-alone-while-work-sits-in-the-wal
  (with-temporary-directory (directory)
    (let ((path (filled-items-database directory :rows 20)))
      (with-connection (holder path :worker)
        (with-connection (writer path :worker)
          (execute! writer "INSERT INTO items (label, qty) VALUES ('extra', 1)")
          (let ((wal (concatenate 'string path "-wal")))
            (true (plusp (length (read-octets wal))) "committed work sits in the WAL")
            (let ((report (check-verification-leaves-file-alone path (items-registry))))
              (true (verification-ok? report))
              (true (plusp (length (read-octets wal)))))))))))

(define-test verification-of-a-lone-database-with-frames-in-its-wal-does-not-checkpoint
  ;; The only connection of the verifier would checkpoint on close unless
  ;; told not to, changing the main file.
  (with-temporary-directory (directory)
    (let ((path (filled-items-database directory :rows 20)))
      (let ((writer (open-connection! path :worker)))
        (konbini.lib.sqlite::%forbid-checkpoint-on-close! writer)
        (execute! writer "INSERT INTO items (label, qty) VALUES ('extra', 1)")
        (close-connection! writer))
      (let ((wal (concatenate 'string path "-wal")))
        (true (plusp (length (read-octets wal))) "frames were left in the WAL")
        (let ((report (check-verification-leaves-file-alone path (items-registry))))
          (true (verification-ok? report)))))))

;; Found by the first consumer (the store fixture's preflight, work package
;; 7): a :VERIFIER or :BACKUP connection opened by calling code, not by
;; VERIFY-DATABASE, checkpointed on close and changed the main file.
(define-test a-reading-role-opened-by-calling-code-does-not-checkpoint-on-close
  (dolist (role '(:verifier :backup))
    (with-temporary-directory (directory)
      (let ((path (filled-items-database directory :rows 20)))
        (let ((writer (open-connection! path :worker)))
          (konbini.lib.sqlite::%forbid-checkpoint-on-close! writer)
          (execute! writer "INSERT INTO items (label, qty) VALUES ('extra', 1)")
          (close-connection! writer))
        (let ((wal (concatenate 'string path "-wal"))
              (before (read-octets path)))
          (true (plusp (length (read-octets wal))) "frames were left in the WAL")
          (let ((reader (open-connection! path role)))
            (is = 21 (query-value reader "SELECT count(*) FROM items"))
            (close-connection! reader))
          (true (equalp before (read-octets path)) "~S changed the main file" role)
          (true (plusp (length (read-octets wal))) "~S removed the WAL" role))))))

(define-test the-arguments-of-verify-database-are-checked
  (fail (verify-database 'path (fixture-registry 1)) 'type-error)
  (fail (verify-database "/tmp/x.db" '()) 'type-error)
  (fail (verification-ok? nil) 'type-error))

(define-test verification-ok-needs-every-part
  (with-temporary-directory (directory)
    (let* ((path (migrated-path directory (family-registry)))
           (good (verify-database path (family-registry))))
      (true (verification-ok? good))
      (flet ((variant (&key (history :current) (integrity :ok) (journal-mode "wal")
                         (tables '()))
               (konbini.lib.sqlite::%make-verification-report
                :history history :integrity integrity :journal-mode journal-mode
                :foreign-key-tables tables)))
        (true (verification-ok? (variant)))
        (false (verification-ok? (variant :history :pending)))
        (false (verification-ok? (variant :history :fresh)))
        (false (verification-ok? (variant :history :checksum)))
        (false (verification-ok? (variant :integrity :failed)))
        (false (verification-ok? (variant :journal-mode "delete")))
        (false (verification-ok? (variant :tables '("t"))))))))

(define-test a-read-only-file-is-not-verified
  (if (running-as-root?)
      (note-root! "a-read-only-file-is-not-verified")
      (dolist (companions? '(nil t))
        (with-temporary-directory (directory)
          (let ((path (migrated-path directory (items-registry))))
            (when companions? (companions-of path))
            (change-mode! path #o444)
            (unwind-protect
                 (is eq :read-only
                     (reason-of (lambda () (verify-database path (items-registry)))))
              (change-mode! path #o644)))))))

(define-test a-file-in-a-read-only-directory-is-not-verified
  (if (running-as-root?)
      (note-root! "a-file-in-a-read-only-directory-is-not-verified")
      (with-temporary-directory (directory)
        (let ((path (migrated-path directory (items-registry))))
          (change-mode! (string-right-trim "/" directory) #o555)
          (unwind-protect
               (is eq :read-only (reason-of (lambda () (verify-database path (items-registry)))))
            (change-mode! (string-right-trim "/" directory) #o755))))))

(define-test a-history-row-whose-id-is-not-utf-8-is-malformed
  (with-temporary-directory (directory)
    (let* ((registry (fixture-registry 2))
           (path (migrated-path directory registry)))
      (raw-run! path "INSERT INTO schema_migrations (id, checksum, applied_at, application_revision)
VALUES (CAST(X'FF' AS TEXT), 'c', 't', 'r')")
      (with-connection (connection path :verifier)
        (let ((condition (handler-case (progn (database-history-state connection registry) nil)
                           (migration-history-mismatch (condition) condition))))
          (true (typep condition 'migration-history-mismatch))
          (when condition
            (is eq :malformed (migration-history-mismatch-reason condition)))))
      (let ((report (verify-database path registry)))
        (is eq :malformed (verification-report-history report))
        (false (verification-ok? report)))
      (is equal '() (open-descriptors-of (resolved-path directory "app.db")))
      (let ((condition (handler-case (progn (migrate-at! path registry) nil)
                         (database-error (condition) condition))))
        (true (typep condition 'migration-history-mismatch))
        (when condition
          (is eq :malformed (migration-history-mismatch-reason condition)))))))
