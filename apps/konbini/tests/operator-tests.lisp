(in-package #:konbini.app.tests)

;;;; The operator commands on temporary databases (ADR 0005, "Verification,
;;;; backup, and recovery" and "Upgrade, rollback, and restore"; acceptance
;;;; criteria 1, 16, 17, 22, 23 and 24). The lock between two processes is the
;;;; process test's (scripts/tests/operator-test.sh): one process cannot be
;;;; refused its own lock.

(defparameter *op-time* (encode-universal-time 12 11 10 23 12 2026 0))

(defun op-profile (&key (through 2))
  "A profile of the store fixture alone, as a build whose registry holds
THROUGH migrations has it."
  (make-profile
   :id :spine
   :services
   (list (make-service-spec
          :id :spine-store :required? t :database? t
          :constructor (lambda (&rest keys)
                         (apply #'konbini.service.spine-store:make-spine-store
                                :registry (konbini.service.spine-store:spine-store-registry
                                           :through through)
                                keys))
          :stall-thresholds-seconds
          (konbini.service.spine-store:spine-store-stall-thresholds-seconds)
          :declarations (konbini.service.spine-store:spine-store-declarations "spine-store")
          :migration-registry (lambda ()
                                (konbini.service.spine-store:spine-store-registry
                                 :through through))))))

(defun op-database (directory)
  (concatenate 'string directory "live/app.db"))

(defun op-entries (directory)
  (st-entries
   (list (format nil "KONBINI_SPINE_STORE_DATABASE_PATH=~A" (op-database directory)))))

(defun op-run (action directory &key (through 2) (profile (op-profile :through through))
                                  (entries (op-entries directory))
                                  (clock (constantly *op-time*))
                                  (lock-function #'konbini.lib.sqlite:acquire-database-lock!)
                                  (write-failure (lambda (line)
                                                   (declare (ignore line))
                                                   (true nil "a failure line was written"))))
  "Run the operator command ACTION as a build of version 9.9.9 and of the
source revision 0123abc does, and return its status and the lines it logged."
  (let* ((output (make-string-output-stream))
         (status (run-operator-command!
                  action profile (make-build-facts :version "9.9.9" :profile "spine"
                                                   :revision "0123abc")
                  :environment (lambda () entries) :output output :clock clock
                  :lock-function lock-function :write-failure write-failure)))
    (values status (sv-lines output))))

(defmacro with-op-directory ((directory) &body body)
  "BODY with DIRECTORY a fresh directory holding the empty directories live/
and backups/."
  `(call-with-spine-directory
    (lambda (,directory)
      (ensure-directories-exist (concatenate 'string ,directory "live/"))
      (ensure-directories-exist (concatenate 'string ,directory "backups/"))
      ,@body)))

(defun op-query (path sql)
  "The rows of SQL on the database at PATH, read through a :verifier."
  (let ((connection (konbini.lib.sqlite:open-connection! path :verifier)))
    (unwind-protect (konbini.lib.sqlite:query-rows connection sql)
      (konbini.lib.sqlite:close-connection! connection))))

(defun op-tables (path)
  (mapcar #'first (op-query path "SELECT name FROM sqlite_master WHERE type = 'table'
                                  AND name NOT LIKE 'sqlite_%' ORDER BY name")))

(defun op-history (path)
  (op-query path "SELECT id, checksum, applied_at, application_revision
                  FROM schema_migrations ORDER BY rowid"))

(defun op-notes (path)
  (mapcar #'first (op-query path "SELECT body FROM notes ORDER BY id")))

(defun op-add-notes! (path &rest bodies)
  "Insert BODIES as notes of the database at PATH. The connection is closed
afterwards, which moves them from the WAL into the main file."
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect
         (konbini.lib.sqlite:with-write-transaction (connection)
           (dolist (body bodies)
             (konbini.lib.sqlite:execute! connection "INSERT INTO notes (body) VALUES (?)"
                                          body)))
      (konbini.lib.sqlite:close-connection! connection))))

(defun op-octets (path)
  "The octets of the file at PATH, or :ABSENT."
  (if (probe-file path)
      (alexandria:read-file-into-byte-vector path)
      :absent))

(defun op-file-names (directory)
  (sort (mapcar #'file-namestring (uiop:directory-files directory)) #'string<))

(defun op-field? (line name value)
  "True when LINE, a JSON line, holds the field NAME with VALUE, a string
written as it stands in the line (quote a string value yourself)."
  (and line (search (format nil "\"~A\":~A" name value) line) t))

(defun op-failed? (lines reason)
  "True when LINES hold one command_failed event and its reason is REASON."
  (let ((line (sv-line-with lines "command_failed")))
    (and (= 1 (count-if (lambda (line) (search "\"event\":\"command_failed\"" line)) lines))
         (op-field? line "reason" (format nil "\"~A\"" reason))
         (op-field? line "service" "\"spine-store\""))))

(defun op-migrate! (directory &key (through 2))
  "Migrate the database of DIRECTORY, fresh or with nothing to back up, as a
build of THROUGH migrations, and check it went through."
  (is = 0 (op-run '(:migrate :service "spine-store" :backup nil) directory :through through)))

(defun op-backup-path (directory name)
  (concatenate 'string directory "backups/" name))

(defun op-refusing-lock (path)
  (error 'konbini.lib.sqlite:database-lock-held :path path))

(defun op-no-lock (path)
  (declare (ignore path))
  (true nil "the command took the database lock")
  (error 'konbini.lib.sqlite:database-lock-held :path "/unexpected"))

;;; migrate

(define-test operator-migrate-creates-a-fresh-database-and-a-second-run-changes-nothing
  ;; ADR 0005 AC 1.
  (with-op-directory (directory)
    (multiple-value-bind (status lines)
        (op-run '(:migrate :service "spine-store" :backup nil) directory)
      (is = 0 status)
      (is = 1 (length lines))
      (let ((line (sv-line-with lines "migration_completed")))
        (true (op-field? line "service" "\"spine-store\""))
        (true (op-field? line "applied" "\"0001-notes,0002-tags\""))
        (true (op-field? line "backup" "false"))
        (true (op-field? line "level" "\"info\""))))
    (let ((path (op-database directory)))
      (is equal '("notes" "schema_migrations" "tags") (op-tables path))
      ;; ADR 0015, "Release": the source revision, not the version
      (is equal '(("0001-notes" "2026-12-23T10:11:12Z" "0123abc")
                  ("0002-tags" "2026-12-23T10:11:12Z" "0123abc"))
          (mapcar (lambda (row) (list (first row) (third row) (fourth row)))
                  (op-history path)))
      (let ((history (op-history path)))
        (multiple-value-bind (status lines)
            (op-run '(:migrate :service "spine-store" :backup nil) directory
                    :clock (constantly (1+ *op-time*)))
          (is = 0 status)
          (true (op-field? (sv-line-with lines "migration_completed") "applied" "\"\"")))
        (is equal history (op-history path))
        (is equal '("notes" "schema_migrations" "tags") (op-tables path))))))

(define-test operator-migrate-needs-the-public-origin
  ;; ADR 0014: required in every profile, so an operator command needs it too.
  (with-op-directory (directory)
    (let ((without (list (format nil "KONBINI_SPINE_STORE_DATABASE_PATH=~A"
                                 (op-database directory)))))
      (multiple-value-bind (status lines)
          (op-run '(:migrate :service "spine-store" :backup nil) directory :entries without)
        (is = 1 status)
        (let ((line (sv-line-with lines "configuration_problem")))
          (true (search "\"class\":\"missing-required\"" line))
          (true (search "\"names\":\"application.public-origin\"" line))))
      (false (probe-file (op-database directory)))
      (is = 0 (op-run '(:migrate :service "spine-store" :backup nil) directory
                      :entries (st-entries without))))))

(define-test operator-migrate-with-something-pending-on-a-history-needs-a-backup
  ;; ADR 0005 AC 16, first half.
  (with-op-directory (directory)
    (op-migrate! directory :through 1)
    (op-add-notes! (op-database directory) "kept")
    (multiple-value-bind (status lines)
        (op-run '(:migrate :service "spine-store" :backup nil) directory)
      (is = 1 status)
      (true (op-failed? lines "backup_required"))
      (false (sv-line-with lines "migration_completed")))
    (is equal '("notes" "schema_migrations") (op-tables (op-database directory)))
    (is equal '() (op-file-names (concatenate 'string directory "backups/")))))

(define-test operator-migrate-backs-up-then-applies
  (with-op-directory (directory)
    (op-migrate! directory :through 1)
    (op-add-notes! (op-database directory) "before the upgrade")
    (let ((backup (op-backup-path directory "pre.db")))
      (multiple-value-bind (status lines)
          (op-run (list :migrate :service "spine-store" :backup backup) directory)
        (is = 0 status)
        (let ((line (sv-line-with lines "migration_completed")))
          (true (op-field? line "applied" "\"0002-tags\""))
          (true (op-field? line "backup" "true"))))
      (is equal '("notes" "schema_migrations" "tags") (op-tables (op-database directory)))
      ;; The backup is the database as it was
      (is equal '("notes" "schema_migrations") (op-tables backup))
      (is equal '("before the upgrade") (op-notes backup))
      (let ((manifest (parse-manifest
                       (alexandria:read-file-into-string (manifest-path backup)))))
        (true (backup-manifest? manifest))
        (is equal "spine-store" (backup-manifest-service manifest))
        (is equal '("0001-notes") (backup-manifest-history manifest))
        (is equal "9.9.9" (backup-manifest-revision manifest))
        (is equal "2026-12-23T10:11:12Z" (backup-manifest-completed-at manifest))
        (is equal (konbini.lib.sqlite:loaded-sqlite-version)
            (backup-manifest-sqlite-version manifest))
        (is equal (concatenate 'string "sha256:" (konbini.lib.sqlite:file-sha-256 backup))
            (backup-manifest-fingerprint manifest))))))

(define-test operator-migrate-applies-nothing-when-its-backup-fails
  ;; ADR 0005 AC 16, second half.
  (with-op-directory (directory)
    (op-migrate! directory :through 1)
    (let ((backup (op-backup-path directory "pre.db")))
      (alexandria:write-string-into-file "taken" backup)
      (multiple-value-bind (status lines)
          (op-run (list :migrate :service "spine-store" :backup backup) directory)
        (is = 1 status)
        (true (op-failed? lines "backup_destination_exists")))
      (is equal "taken" (alexandria:read-file-into-string backup))
      (is equal '("notes" "schema_migrations") (op-tables (op-database directory))))))

(defun op-indexed-registry (through)
  "A registry of the service spine-store of THROUGH (2 or 3) migrations: the
notes table, a unique index on its bodies, and the table tags."
  (flet ((migration (id statement)
           (konbini.lib.sqlite:make-migration
            id (list statement)
            (konbini.lib.sqlite:compute-migration-digest id (list statement)))))
    (konbini.lib.sqlite:make-registry
     "spine-store"
     (subseq (list (migration "0001-notes"
                              "CREATE TABLE notes (id INTEGER PRIMARY KEY, body TEXT NOT NULL)")
                   (migration "0002-notes-body"
                              "CREATE UNIQUE INDEX notes_body ON notes (body)")
                   (migration "0003-tags"
                              "CREATE TABLE tags (id INTEGER PRIMARY KEY, label TEXT NOT NULL)"))
             0 through))))

(defun op-indexed-profile (through)
  "A profile of the store fixture whose migration registry is
OP-INDEXED-REGISTRY of THROUGH migrations."
  (let ((base (op-profile)))
    (make-profile
     :id :spine
     :services
     (list (make-service-spec
            :id :spine-store :required? t :database? t
            :constructor (service-spec-constructor (first (profile-services base)))
            :stall-thresholds-seconds
            (konbini.service.spine-store:spine-store-stall-thresholds-seconds)
            :declarations (konbini.service.spine-store:spine-store-declarations "spine-store")
            :migration-registry (lambda () (op-indexed-registry through)))))))

(defun op-damage-an-index! (path label replacement)
  "Overwrite the first occurrence of LABEL in the file PATH by REPLACEMENT, of
the same length: table and index then disagree, PRAGMA integrity_check reports
rows, and the file still opens and its history still reads."
  (let* ((octets (alexandria:read-file-into-byte-vector path))
         (needle (sb-ext:string-to-octets label :external-format :utf-8))
         (offset (search needle octets)))
    (assert offset)
    (replace octets (sb-ext:string-to-octets replacement :external-format :utf-8)
             :start1 offset)
    (with-open-file (stream path :direction :output :element-type '(unsigned-byte 8)
                                 :if-exists :supersede)
      (write-sequence octets stream))))

(define-test operator-migrate-applies-nothing-when-its-backup-does-not-verify
  ;; ADR 0005 AC 16, second half: "the backup or its verification fails". The
  ;; copy is made whole, opens, and its integrity check reports rows. The
  ;; sound-copy rule is the default of %take-backup!; only restore turns it
  ;; off. The failed copy is removed and no manifest is written: a failed
  ;; backup leaves nothing behind.
  (with-op-directory (directory)
    (let ((path (op-database directory))
          (backup (op-backup-path directory "pre.db")))
      (is = 0 (op-run '(:migrate :service "spine-store" :backup nil) directory
                      :profile (op-indexed-profile 2)))
      (apply #'op-add-notes! path
             (mapcar (lambda (n) (format nil "note-~4,'0D-padding-padding-padding" n))
                     (alexandria:iota 300)))
      ;; Close as :migration so the WAL moves into the main file, then
      ;; make the index and the table disagree.
      (konbini.lib.sqlite:close-connection!
       (konbini.lib.sqlite:open-connection! path :migration))
      (op-damage-an-index! path "note-0150-padding-padding-padding"
                           "note-ZZZZ-padding-padding-padding")
      (let ((before (op-octets path))
            (history (op-history path)))
        (is eq :failed (konbini.lib.sqlite:verification-report-integrity
                        (konbini.lib.sqlite:verify-database path (op-indexed-registry 3)))
            "the injected damage is one the integrity check reports, as rows")
        (multiple-value-bind (status lines)
            (op-run (list :migrate :service "spine-store" :backup backup) directory
                    :profile (op-indexed-profile 3))
          (is = 1 status)
          (true (op-failed? lines "backup_failed"))
          (true (op-field? (sv-line-with lines "command_failed") "detail" "\"verification\"")
                "~A" lines)
          (false (sv-line-with lines "migration_completed")))
        (is equal history (op-history path))
        (is equal '("notes" "schema_migrations") (op-tables path))
        (true (equalp before (op-octets path)) "the database file is unchanged")
        (is equal '() (op-file-names (concatenate 'string directory "backups/"))
            "no copy, no manifest and no companion is left")))))

(define-test operator-migrate-of-a-fresh-or-a-current-database-takes-no-backup
  (with-op-directory (directory)
    (let ((backup (op-backup-path directory "unused.db")))
      (dotimes (run 2)
        (is = 0 (op-run (list :migrate :service "spine-store" :backup backup) directory)))
      (is equal '() (op-file-names (concatenate 'string directory "backups/"))))))

(define-test operator-migrate-refused-the-lock-changes-nothing
  (with-op-directory (directory)
    (op-migrate! directory :through 1)
    (multiple-value-bind (status lines)
        (op-run (list :migrate :service "spine-store"
                               :backup (op-backup-path directory "pre.db"))
                directory :lock-function #'op-refusing-lock)
      (is = 1 status)
      (true (op-failed? lines "operator_lock_held")))
    (is equal '("notes" "schema_migrations") (op-tables (op-database directory)))
    (is equal '() (op-file-names (concatenate 'string directory "backups/")))))

(define-test operator-migrate-refuses-a-history-the-build-does-not-know
  (with-op-directory (directory)
    (op-migrate! directory :through 2)
    (multiple-value-bind (status lines)
        (op-run '(:migrate :service "spine-store" :backup nil) directory :through 1)
      (is = 1 status)
      (true (op-failed? lines "migration_history_mismatch"))
      (true (op-field? (sv-line-with lines "command_failed") "detail" "\"unknown_id\"")))))

(define-test operator-migrate-applies-nothing-when-the-copy-cannot-be-made
  ;; ADR 0005 AC 16, second half: the backup starts and fails.
  (with-op-directory (directory)
    (op-migrate! directory :through 1)
    (multiple-value-bind (status lines)
        (op-run (list :migrate :service "spine-store"
                               :backup (concatenate 'string directory "absent/pre.db"))
                directory)
      (is = 1 status)
      (true (op-failed? lines "backup_failed"))
      (false (sv-line-with lines "migration_completed")))
    (is equal '("notes" "schema_migrations") (op-tables (op-database directory)))))

(define-test operator-a-path-that-is-a-file-of-the-database-is-refused
  ;; SQLite, or the next restore, would take such a file for its own and
  ;; remove it.
  (with-op-directory (directory)
    (let* ((backup (op-prepare-restore directory))
           (database (op-database directory))
           (before (op-octets database)))
      (flet ((refused? (action)
               (multiple-value-bind (status lines) (op-run action directory)
                 (is = 1 status "~S" action)
                 (true (op-failed? lines "path_belongs_to_database") "~S" lines))
               (true (equalp before (op-octets database)))))
        (dolist (suffix '("-journal" "-wal" ".restore-tmp" ".lock" ""))
          (let ((path (concatenate 'string database suffix)))
            (refused? (list :backup :service "spine-store" :destination path))
            (refused? (list :migrate :service "spine-store" :backup path))
            (refused? (list :restore :service "spine-store" :source backup :backup path
                                     :confirm? t))
            (refused? (list :restore :service "spine-store" :source path
                                     :backup (op-backup-path directory "b.db") :confirm? t))))
        (is equal '("at backup" "current") (op-notes database))
        (false (probe-file (concatenate 'string database "-journal")))
        (false (probe-file (concatenate 'string database ".restore-tmp")))))))

;;; verify-db

(define-test operator-verify-db-reports-a-clean-database-and-changes-no-octet
  ;; ADR 0005 AC 23, the normal result.
  (with-op-directory (directory)
    (op-migrate! directory)
    (op-add-notes! (op-database directory) "private-body-text")
    (let ((before (op-octets (op-database directory))))
      (multiple-value-bind (status lines)
          (op-run '(:verify-db :service "spine-store") directory :lock-function #'op-no-lock)
        (is = 0 status)
        (is = 1 (length lines))
        (let ((line (sv-line-with lines "database_verified")))
          (true (op-field? line "service" "\"spine-store\""))
          (true (op-field? line "sqlite_version"
                           (format nil "\"~A\"" (konbini.lib.sqlite:loaded-sqlite-version))))
          (true (op-field? line "journal_mode" "\"wal\""))
          (true (op-field? line "history" "\"current\""))
          (true (op-field? line "integrity" "\"ok\""))
          (true (op-field? line "foreign_key_tables" "\"\""))
          (true (op-field? line "sound" "true"))
          (false (search "private-body-text" line))))
      (true (equalp before (op-octets (op-database directory)))))))

(define-test operator-verify-db-exits-nonzero-for-a-damaged-database-and-leaves-it
  ;; ADR 0005 AC 23, the injected failure.
  (with-op-directory (directory)
    (op-migrate! directory)
    (let ((path (op-database directory)))
      (apply #'op-add-notes! path
             (mapcar (lambda (n) (format nil "note ~D ~A" n (make-string 300 :initial-element #\x)))
                     (alexandria:iota 200)))
      ;; Move the WAL into the main file, then damage a page in its middle.
      (let ((connection (konbini.lib.sqlite:open-connection! path :migration)))
        (konbini.lib.sqlite:close-connection! connection))
      (with-open-file (stream path :direction :io :element-type '(unsigned-byte 8)
                                   :if-exists :overwrite)
        (file-position stream (* 4096 3))
        (write-sequence (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 255)
                        stream))
      (let ((before (op-octets path)))
        (multiple-value-bind (status lines)
            (op-run '(:verify-db :service "spine-store") directory)
          (is = 1 status)
          (true (or (op-field? (sv-line-with lines "database_verified") "sound" "false")
                    (sv-line-with lines "command_failed")))
          (true (every (lambda (line) (search "\"level\":\"error\"" line)) lines)))
        (true (equalp before (op-octets path)))))))

(define-test operator-verify-db-exits-nonzero-for-a-history-mismatch
  (with-op-directory (directory)
    (op-migrate! directory :through 2)
    (multiple-value-bind (status lines)
        (op-run '(:verify-db :service "spine-store") directory :through 1)
      (is = 1 status)
      (let ((line (sv-line-with lines "database_verified")))
        (true (op-field? line "history" "\"unknown_id\""))
        (true (op-field? line "sound" "false"))
        (true (op-field? line "level" "\"error\""))))))

(define-test operator-verify-db-says-pending-and-exits-zero-before-an-upgrade
  (with-op-directory (directory)
    (op-migrate! directory :through 1)
    (multiple-value-bind (status lines)
        (op-run '(:verify-db :service "spine-store") directory)
      (is = 0 status)
      (true (op-field? (sv-line-with lines "database_verified") "history" "\"pending\"")))))

(define-test operator-verify-db-of-an-absent-database-exits-nonzero-and-creates-nothing
  (with-op-directory (directory)
    (multiple-value-bind (status lines)
        (op-run '(:verify-db :service "spine-store") directory)
      (is = 1 status)
      (true (op-failed? lines "database_unavailable"))
      (true (op-field? (sv-line-with lines "command_failed") "detail" "\"absent\"")))
    (is equal '() (op-file-names (concatenate 'string directory "live/")))))

;;; backup

(define-test operator-backup-writes-a-copy-and-its-manifest-and-takes-no-lock
  ;; ADR 0005 AC 24 and, for the lock file, AC 8.
  (with-op-directory (directory)
    (op-migrate! directory)
    (op-add-notes! (op-database directory) "one" "two")
    (let ((backup (op-backup-path directory "taken.db")))
      (multiple-value-bind (status lines)
          (op-run (list :backup :service "spine-store" :destination backup) directory
                  :lock-function #'op-no-lock)
        (is = 0 status)
        (is = 1 (length lines))
        (let ((line (sv-line-with lines "backup_completed")))
          (true (op-field? line "service" "\"spine-store\""))
          (true (op-field? line "history" "\"0001-notes,0002-tags\""))
          (true (op-field? line "fingerprint"
                           (format nil "\"sha256:~A\""
                                   (konbini.lib.sqlite:file-sha-256 backup))))))
      (is equal '("one" "two") (op-notes backup))
      (let ((manifest (parse-manifest
                       (alexandria:read-file-into-string (manifest-path backup)))))
        (is equal '("0001-notes" "0002-tags") (backup-manifest-history manifest))
        (is equal "spine-store" (backup-manifest-service manifest)))
      )))

(define-test operator-backup-leaves-two-files-and-holds-what-the-wal-holds
  ;; ADR 0005 AC 24: work committed in the WAL is in the copy.
  (with-op-directory (directory)
    (op-migrate! directory)
    (let* ((backup (op-backup-path directory "taken.db"))
           (database (op-database directory))
           (holder (konbini.lib.sqlite:open-connection! database :worker)))
      (unwind-protect
           (progn
             (op-add-notes! database "in the wal")
             (true (plusp (length (op-octets (concatenate 'string database "-wal")))))
             (is = 0 (op-run (list :backup :service "spine-store" :destination backup)
                             directory)))
        (konbini.lib.sqlite:close-connection! holder))
      (is equal '("taken.db" "taken.db.manifest.json")
          (op-file-names (concatenate 'string directory "backups/")))
      (is equal '("in the wal") (op-notes backup)))))

(define-test operator-backup-refuses-a-destination-or-a-manifest-that-exists
  (with-op-directory (directory)
    (op-migrate! directory)
    (let ((backup (op-backup-path directory "taken.db")))
      (alexandria:write-string-into-file "mine" backup)
      (multiple-value-bind (status lines)
          (op-run (list :backup :service "spine-store" :destination backup) directory)
        (is = 1 status)
        (true (op-failed? lines "backup_destination_exists")))
      (is equal '("taken.db") (op-file-names (concatenate 'string directory "backups/")))
      (is equal "mine" (alexandria:read-file-into-string backup)))
    (let ((backup (op-backup-path directory "other.db")))
      (alexandria:write-string-into-file "mine too" (manifest-path backup))
      (multiple-value-bind (status lines)
          (op-run (list :backup :service "spine-store" :destination backup) directory)
        (is = 1 status)
        (true (op-failed? lines "backup_destination_exists")))
      (false (probe-file backup))
      (is equal "mine too" (alexandria:read-file-into-string (manifest-path backup))))))

(define-test operator-a-signal-during-a-backup-removes-it-and-exits-with-the-signal
  (with-op-directory (directory)
    (op-migrate! directory)
    (let ((backup (op-backup-path directory "taken.db")))
      (multiple-value-bind (status lines)
          (op-run (list :backup :service "spine-store" :destination backup) directory
                  :clock (lambda ()
                           ;; The copy is made and verified by now
                           (true (probe-file backup))
                           (error 'command-interrupted :signal-number 15)))
        (is = 143 status)
        (let ((line (sv-line-with lines "command_interrupted")))
          (true (op-field? line "command" "\"backup\""))
          (true (op-field? line "signal" "15"))
          (true (op-field? line "level" "\"error\"")))
        (false (sv-line-with lines "backup_completed")))
      (is equal '() (op-file-names (concatenate 'string directory "backups/"))))))

(define-condition op-surprise (error) ())

(define-test operator-an-error-nothing-expected-unwinds-and-is-one-failure-line
  (with-op-directory (directory)
    (op-migrate! directory)
    (let ((backup (op-backup-path directory "taken.db"))
          (written '()))
      (multiple-value-bind (status lines)
          (op-run (list :backup :service "spine-store" :destination backup) directory
                  :clock (lambda () (error 'op-surprise))
                  :write-failure (lambda (line) (push line written)))
        (is = 1 status)
        (false (sv-line-with lines "backup_completed")))
      (is = 1 (length written))
      (true (search "\"event\":\"process_failed\"" (first written)))
      (true (search "\"condition\":\"OP-SURPRISE\"" (first written)))
      (false (find #\Newline (first written)))
      ;; The cleanup forms ran
      (is equal '() (op-file-names (concatenate 'string directory "backups/"))))))

;;; The backup is on disk before what it protects changes (FL-APP-05)

(defun op-call-at-syncs (path observe function &key refuse?)
  "Call FUNCTION with KONBINI.LIB.SQLITE:SYNC-PATH! watched. Each time PATH
has been synced, and the sync has returned, call OBSERVE and keep its value.
With REFUSE? a sync of PATH after which OBSERVE answered true answers that it
failed. Return the values in order."
  (let ((seen '()))
    (sb-int:encapsulate
     'konbini.lib.sqlite:sync-path! 'op-syncs
     (lambda (real synced)
       (let ((done? (funcall real synced)))
         (cond ((string= synced path)
                (push (funcall observe) seen)
                (and done? (not (and refuse? (first seen)))))
               (t done?)))))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'konbini.lib.sqlite:sync-path! 'op-syncs))
    (nreverse seen)))

(define-test operator-migrate-changes-nothing-until-its-backup-is-synced
  (with-op-directory (directory)
    (op-migrate! directory :through 1)
    (let ((backup (op-backup-path directory "pre.db")))
      (is equal '(("notes" "schema_migrations"))
          (op-call-at-syncs
           backup (lambda () (op-tables (op-database directory)))
           (lambda ()
             (is = 0 (op-run (list :migrate :service "spine-store" :backup backup)
                             directory))))))))

(define-test operator-migrate-applies-nothing-when-its-backup-cannot-be-synced
  (with-op-directory (directory)
    (op-migrate! directory :through 1)
    (let ((backup (op-backup-path directory "pre.db")))
      (op-call-at-syncs
       backup (constantly t)
       (lambda ()
         (multiple-value-bind (status lines)
             (op-run (list :migrate :service "spine-store" :backup backup) directory)
           (is = 1 status)
           (true (op-failed? lines "backup_failed"))
           (true (op-field? (sv-line-with lines "command_failed") "detail" "\"storage\""))))
       :refuse? t)
      (is equal '("notes" "schema_migrations") (op-tables (op-database directory)))
      (is equal '() (op-file-names (concatenate 'string directory "backups/"))))))

(define-test operator-restore-replaces-nothing-until-its-safety-copy-is-synced
  (with-op-directory (directory)
    (let ((backup (op-prepare-restore directory)))
      (is equal '(("at backup" "current"))
          (op-call-at-syncs
           (op-backup-path directory "before.db")
           (lambda () (op-notes (op-database directory)))
           (lambda () (is = 0 (op-restore directory backup))))))))

(define-test operator-backup-syncs-the-directory-after-the-manifest-is-there
  (with-op-directory (directory)
    (op-migrate! directory)
    (let ((backup (op-backup-path directory "taken.db"))
          (backups (concatenate 'string directory "backups")))
      (is equal t
          (car (last (op-call-at-syncs
                      backups
                      (lambda () (and (probe-file (manifest-path backup)) t))
                      (lambda ()
                        (is = 0 (op-run (list :backup :service "spine-store"
                                                      :destination backup)
                                        directory))))))))))

(define-test operator-backup-leaves-nothing-when-the-manifests-name-cannot-be-synced
  (with-op-directory (directory)
    (op-migrate! directory)
    (let ((backup (op-backup-path directory "taken.db"))
          (backups (concatenate 'string directory "backups")))
      ;; The library syncs the same directory before the manifest is there
      (op-call-at-syncs
       backups
       (lambda () (and (probe-file (manifest-path backup)) t))
       (lambda ()
         (multiple-value-bind (status lines)
             (op-run (list :backup :service "spine-store" :destination backup) directory)
           (is = 1 status)
           (true (op-failed? lines "backup_failed"))
           (true (op-field? (sv-line-with lines "command_failed") "detail" "\"manifest\""))
           (false (sv-line-with lines "backup_completed"))))
       :refuse? t)
      (is equal '() (op-file-names (concatenate 'string directory "backups/"))))))

;;; restore

(defun op-prepare-restore (directory &key (through 2))
  "A database of DIRECTORY holding the note \"current\", and a backup of it,
taken when it held \"at backup\" only; return the backup's path."
  (op-migrate! directory :through through)
  (op-add-notes! (op-database directory) "at backup")
  (let ((backup (op-backup-path directory "taken.db")))
    (is = 0 (op-run (list :backup :service "spine-store" :destination backup) directory
                    :through through))
    (op-add-notes! (op-database directory) "current")
    backup))

(defun op-restore (directory backup &rest keys &key (confirm? t) (before "before.db")
                   &allow-other-keys)
  (apply #'op-run (list :restore :service "spine-store" :source backup
                                 :backup (op-backup-path directory before) :confirm? confirm?)
         directory (alexandria:remove-from-plist keys :confirm? :before)))

(define-test operator-restore-without-confirm-says-what-it-would-do-and-changes-nothing
  ;; The watched failure of work package 11b: a restore that ignores a
  ;; missing --confirm replaces the database.
  (with-op-directory (directory)
    (let* ((backup (op-prepare-restore directory))
           (before (op-octets (op-database directory)))
           (names (op-file-names (concatenate 'string directory "live/"))))
      (multiple-value-bind (status lines)
          (op-restore directory backup :confirm? nil :lock-function #'op-no-lock)
        (is = 0 status)
        (is = 1 (length lines))
        (let ((line (sv-line-with lines "restore_planned")))
          (true (op-field? line "service" "\"spine-store\""))
          (true (op-field? line "confirmed" "false"))
          (true (op-field? line "backup_history" "\"current\""))
          (true (op-field? line "database_exists" "true"))
          (true (op-field? line "would" "\"backup_database,replace_database\"")))
        (false (sv-line-with lines "restore_completed")))
      (true (equalp before (op-octets (op-database directory))))
      (is equal names (op-file-names (concatenate 'string directory "live/")))
      (false (probe-file (op-backup-path directory "before.db")))
      (is equal '("at backup" "current") (op-notes (op-database directory))))))

(define-test operator-restore-replaces-the-database-after-backing-it-up
  (with-op-directory (directory)
    (let* ((backup (op-prepare-restore directory))
           (lock-file (concatenate 'string (op-database directory) ".lock"))
           (lock-octets (op-octets lock-file)))
      (multiple-value-bind (status lines) (op-restore directory backup)
        (is = 0 status)
        ;; and the notice that the next start reconciles
        (is = 2 (length lines))
        (true (sv-line-with lines "reconciliation_at_next_start"))
        (let ((line (sv-line-with lines "restore_completed")))
          (true (op-field? line "service" "\"spine-store\""))
          (true (op-field? line "history" "\"current\""))
          (true (op-field? line "migrate_needed" "false"))
          (true (op-field? line "previous_backup" "true"))
          (true (op-field? line "previous_backup_verified" "true"))))
      (is equal '("at backup") (op-notes (op-database directory)))
      ;; What was there is at DESTINATION, with a manifest of its own
      (let ((previous (op-backup-path directory "before.db")))
        (is equal '("at backup" "current") (op-notes previous))
        (true (parse-manifest (alexandria:read-file-into-string (manifest-path previous)))))
      ;; ADR 0005 AC 8: the lock file is neither replaced nor removed
      (true (equalp lock-octets (op-octets lock-file)))
      (is = 0 (length (op-octets lock-file))))))

(define-test operator-restore-refuses-and-leaves-the-database-as-it-was
  ;; ADR 0005 AC 17.
  (with-op-directory (directory)
    (let* ((backup (op-prepare-restore directory))
           (manifest (manifest-path backup))
           (good (alexandria:read-file-into-string manifest))
           (parsed (parse-manifest good)))
      (flet ((refused? (reason &rest keys)
               (let ((before (op-octets (op-database directory))))
                 (multiple-value-bind (status lines) (apply #'op-restore directory backup keys)
                   (is = 1 status "~A" reason)
                   (true (op-failed? lines reason) "~A: ~S" reason lines)
                   (false (sv-line-with lines "restore_completed") "~A" reason))
                 (true (equalp before (op-octets (op-database directory))) "~A" reason)
                 (is equal '("at backup" "current") (op-notes (op-database directory)))
                 (false (probe-file (op-backup-path directory "before.db")) "~A" reason)))
             (write-manifest (text)
               (alexandria:write-string-into-file text manifest :if-exists :supersede)))
        ;; a backup of another service
        (write-manifest (manifest-text
                         (make-backup-manifest
                          :service "spine-echo"
                          :fingerprint (backup-manifest-fingerprint parsed)
                          :revision "9.9.9" :sqlite-version "3.53.1"
                          :history '("0001-notes" "0002-tags")
                          :completed-at "2026-12-23T10:11:12Z")))
        (refused? "backup_of_another_service")
        ;; a manifest that is none, and none at all
        (write-manifest "{}")
        (refused? "manifest_invalid")
        (delete-file manifest)
        (refused? "manifest_missing")
        ;; a backup file that is not the one the manifest names
        (write-manifest (manifest-text
                         (make-backup-manifest
                          :service "spine-store"
                          :fingerprint (format nil "sha256:~A"
                                               (make-string 64 :initial-element #\0))
                          :revision "9.9.9" :sqlite-version "3.53.1"
                          :history '("0001-notes" "0002-tags")
                          :completed-at "2026-12-23T10:11:12Z")))
        (refused? "backup_fingerprint_mismatch")
        ;; a backup with a history this build does not know. (The present
        ;; database has the same history, and that does not stop a restore.)
        (write-manifest good)
        (refused? "backup_verification_failed" :through 1)
        ;; the lock is held: `serve` is running
        (refused? "operator_lock_held" :lock-function #'op-refusing-lock)
        ;; and with nothing wrong it goes through
        (is = 0 (op-restore directory backup))
        (is equal '("at backup") (op-notes (op-database directory)))))))

(define-test operator-restore-refuses-a-backup-that-was-written-to-since
  (with-op-directory (directory)
    (let* ((backup (op-prepare-restore directory))
           (holder (konbini.lib.sqlite:open-connection! backup :worker)))
      ;; While a connection stays open the new row is in the WAL beside the
      ;; backup, and the main file, which the fingerprint is of, is as it was.
      (unwind-protect
           (progn
             (op-add-notes! backup "written into the backup")
             (multiple-value-bind (status lines) (op-restore directory backup)
               (is = 1 status)
               (true (op-failed? lines "backup_modified"))))
        (konbini.lib.sqlite:close-connection! holder))
      (is equal '("at backup" "current") (op-notes (op-database directory)))
      ;; Closed, the row is in the main file, which is no longer the file
      ;; the manifest names.
      (multiple-value-bind (status lines) (op-restore directory backup)
        (is = 1 status)
        (true (op-failed? lines "backup_fingerprint_mismatch")))
      (is equal '("at backup" "current") (op-notes (op-database directory))))))

(define-test operator-restore-where-no-database-is-creates-it-and-backs-up-nothing
  (with-op-directory (directory)
    (let ((backup (op-prepare-restore directory)))
      (dolist (suffix '("" "-wal" "-shm"))
        (let ((path (concatenate 'string (op-database directory) suffix)))
          (when (probe-file path) (delete-file path))))
      (multiple-value-bind (status lines) (op-restore directory backup)
        (is = 0 status)
        (true (op-field? (sv-line-with lines "restore_completed") "previous_backup" "false")))
      (is equal '("at backup") (op-notes (op-database directory)))
      (false (probe-file (op-backup-path directory "before.db"))))))

(define-test operator-restore-replaces-a-damaged-database-and-keeps-a-copy-of-it
  (with-op-directory (directory)
    (let ((backup (op-prepare-restore directory))
          (path (op-database directory)))
      (apply #'op-add-notes! path
             (mapcar (lambda (n) (format nil "note ~D ~A" n (make-string 300 :initial-element #\x)))
                     (alexandria:iota 200)))
      (with-open-file (stream path :direction :io :element-type '(unsigned-byte 8)
                                   :if-exists :overwrite)
        (file-position stream (* 4096 3))
        (write-sequence (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 255)
                        stream))
      (let ((damaged (op-octets path)))
        (is = 1 (op-run '(:verify-db :service "spine-store") directory))
        (multiple-value-bind (status lines) (op-restore directory backup)
          (is = 0 status "~S" lines)
          (let ((line (sv-line-with lines "restore_completed")))
            (true (op-field? line "integrity" "\"ok\""))
            (true (op-field? line "previous_backup_verified" "false"))))
        (is equal '("at backup") (op-notes path))
        ;; The copy holds the damaged page as it was
        (let ((copy (op-octets (op-backup-path directory "before.db"))))
          (is = (length damaged) (length copy))
          (true (equalp (subseq damaged (* 4096 3) (* 4096 4))
                        (subseq copy (* 4096 3) (* 4096 4)))))
        (false (backup-manifest-verified?
                (parse-manifest
                 (alexandria:read-file-into-string
                  (manifest-path (op-backup-path directory "before.db"))))))))))

(define-test operator-a-signal-once-the-replacement-began-waits-for-it-and-its-report
  (with-op-directory (directory)
    (let ((backup (op-prepare-restore directory))
          (calls 0))
      (multiple-value-bind (status lines)
          (op-restore directory backup
                      :clock (lambda ()
                               ;; The second reading is taken inside the
                               ;; replacement: the signal arrives there.
                               (when (= 2 (incf calls))
                                 (sb-thread:interrupt-thread
                                  sb-thread:*current-thread*
                                  (lambda () (error 'command-interrupted :signal-number 15))))
                               *op-time*))
        (is = 143 status)
        (is = 2 calls)
        (true (sv-line-with lines "restore_completed"))
        (true (sv-line-with lines "command_interrupted"))
        (true (< (position-if (lambda (line) (search "restore_completed" line)) lines)
                 (position-if (lambda (line) (search "command_interrupted" line)) lines))))
      (is equal '("at backup") (op-notes (op-database directory))))))

(define-test operator-only-the-first-signal-interrupts-a-command
  (let* ((interruptions 0)
         (release (sb-thread:make-semaphore))
         (ready (sb-thread:make-semaphore))
         (thread (sb-thread:make-thread
                  (lambda ()
                    (handler-case (progn (sb-thread:signal-semaphore ready)
                                         (sb-thread:wait-on-semaphore release :timeout 20)
                                         :released)
                      (command-interrupted (condition)
                        (incf interruptions)
                        ;; a cleanup, during which more signals arrive
                        (handler-case (sb-thread:wait-on-semaphore release :timeout 20)
                          (command-interrupted () (incf interruptions)))
                        (command-interrupted-signal-number condition))))))
         (interrupter (make-command-interrupter thread)))
    ;; Not before the thread can handle it
    (true (sb-thread:wait-on-semaphore ready :timeout 20))
    (funcall interrupter 2)
    (true (dp-wait-until (lambda () (= 1 interruptions))))
    (funcall interrupter 15)
    (funcall interrupter 2)
    (sleep 0.1)
    (sb-thread:signal-semaphore release 2)
    (is eql 2 (sb-thread:join-thread thread :default :timeout :timeout 20))
    (is = 1 interruptions)
    (fail (make-command-interrupter :thread) 'type-error)))

(define-test operator-an-interruption-is-not-an-error
  ;; A handler of ERROR on a command's path (the reading of a secret file
  ;; has one) must not take a signal for a failure of its own.
  (let ((condition (make-condition 'command-interrupted :signal-number 15)))
    (false (typep condition 'error))
    (true (typep condition 'serious-condition))))

(define-test operator-restore-never-migrates
  (with-op-directory (directory)
    (let ((backup (op-prepare-restore directory :through 1)))
      (multiple-value-bind (status lines) (op-restore directory backup :through 2)
        (is = 0 status)
        (let ((line (sv-line-with lines "restore_completed")))
          (true (op-field? line "history" "\"pending\""))
          (true (op-field? line "migrate_needed" "true"))))
      (is equal '("notes" "schema_migrations") (op-tables (op-database directory))))))

;;; Upgrade and rollback (ADR 0005 AC 22)

(defun op-serve (directory &key (through 1))
  "Run SERVE! as a build of THROUGH migrations on the database of DIRECTORY.
When it reports that it runs, ask it to stop. Its exit status and its lines."
  (let* ((output (make-string-output-stream))
         (box (make-signal-box))
         (thread (dp-safe-thread
                  (lambda ()
                    (serve! (op-profile :through through)
                            :environment (lambda () (op-entries directory))
                            :output output :signal-box box :install-signal-handlers? nil
                            :heap-bytes +sv-heap-bytes+
                            :listen-function (dp-null-listen-function)))
                  "op serve"))
         (seen ""))
    (dp-wait-until (lambda ()
                     (setf seen (concatenate 'string seen (get-output-stream-string output)))
                     (or (search "application_running" seen)
                         (search "application_stopped" seen)))
                   20)
    (note-signal! box)
    (values (sb-thread:join-thread thread :default :timeout :timeout 20)
            (sv-lines (concatenate 'string seen (get-output-stream-string output))))))

(define-test operator-a-rollback-restores-the-backup-the-upgrade-took
  (with-op-directory (directory)
    ;; The previous image runs on its own database
    (op-migrate! directory :through 1)
    (op-add-notes! (op-database directory) "before the upgrade")
    (multiple-value-bind (status lines) (op-serve directory :through 1)
      (is eql 0 status)
      (true (sv-line-with lines "application_running")))
    ;; The upgrade
    (let ((pre (op-backup-path directory "pre.db")))
      (is = 0 (op-run (list :migrate :service "spine-store" :backup pre) directory :through 2))
      (op-add-notes! (op-database directory) "after the upgrade")
      ;; The newer image's database is refused by the previous image
      (multiple-value-bind (status lines) (op-serve directory :through 1)
        (is eql 1 status)
        (false (sv-line-with lines "application_running")))
      ;; The rollback, with the previous image. The copy it first takes of the
      ;; present database holds a history it does not know: the copy is kept
      ;; and said not to have verified (owner decision, 2026-12-23).
      (multiple-value-bind (status lines)
          (op-run (list :restore :service "spine-store" :source pre
                                 :backup (op-backup-path directory "newer.db") :confirm? t)
                  directory :through 1)
        (is = 0 status)
        (let ((line (sv-line-with lines "restore_completed")))
          (true (op-field? line "history" "\"current\""))
          (true (op-field? line "previous_backup" "true"))
          (true (op-field? line "previous_backup_verified" "false"))))
      (is equal '("before the upgrade") (op-notes (op-database directory)))
      (is equal '("before the upgrade" "after the upgrade")
          (op-notes (op-backup-path directory "newer.db")))
      (false (backup-manifest-verified?
              (parse-manifest (alexandria:read-file-into-string
                               (manifest-path (op-backup-path directory "newer.db"))))))
      ;; and the previous image starts on what it restored
      (multiple-value-bind (status lines) (op-serve directory :through 1)
        (is eql 0 status)
        (true (sv-line-with lines "application_running"))))))

;;; What every command checks first

(define-test operator-a-service-the-build-does-not-hold-or-that-has-no-database-is-refused
  (with-op-directory (directory)
    (multiple-value-bind (status lines)
        (op-run '(:verify-db :service "koseki") directory)
      (is = 1 status)
      (let ((line (sv-line-with lines "command_failed")))
        (true (op-field? line "reason" "\"unknown_service\""))
        (true (op-field? line "service" "\"koseki\""))
        (true (op-field? line "command" "\"verify-db\""))))
    (multiple-value-bind (status lines)
        (op-run '(:backup :service "spine-echo" :destination "/nonexistent/x.db") directory
                :profile (konbini.app.spine:make-spine-profile))
      (is = 1 status)
      (true (op-field? (sv-line-with lines "command_failed")
                       "reason" "\"service_has_no_database\"")))
    (is equal '() (op-file-names (concatenate 'string directory "live/")))))

(define-test operator-an-invalid-configuration-is-reported-as-serve-reports-it
  (with-op-directory (directory)
    (multiple-value-bind (status lines)
        (op-run '(:migrate :service "spine-store" :backup nil) directory :entries '())
      (is = 1 status)
      (true (sv-line-with lines "configuration_invalid"))
      (true (sv-line-with lines "configuration_problem")))
    (is equal '() (op-file-names (concatenate 'string directory "live/")))))

(define-test operator-every-line-is-one-json-event-and-holds-no-row
  (with-op-directory (directory)
    (let ((backup (op-prepare-restore directory))
          (all '()))
      (op-add-notes! (op-database directory) "private-body-text")
      (flet ((collect (action &rest keys)
               (multiple-value-bind (status lines) (apply #'op-run action directory keys)
                 (declare (ignore status))
                 (setf all (append all lines)))))
        (collect '(:verify-db :service "spine-store"))
        (collect (list :backup :service "spine-store"
                               :destination (op-backup-path directory "second.db")))
        (collect (list :restore :service "spine-store" :source backup
                                :backup (op-backup-path directory "b1.db") :confirm? nil))
        (collect (list :restore :service "spine-store" :source backup
                                :backup (op-backup-path directory "b2.db") :confirm? t))
        (collect '(:migrate :service "spine-store" :backup nil))
        (collect '(:verify-db :service "nope")))
      (is = 7 (length all))
      (dolist (line all)
        (true (sv-json-line? line) "~A" line)
        (false (search "private-body-text" line))
        (false (search directory line) "a path is in ~A" line)))))

(define-test operator-run-operator-command-checks-its-arguments
  (let ((facts (make-build-facts :version "9.9.9" :profile "spine")))
    (fail (run-operator-command! '(:serve) (op-profile) facts) 'type-error)
    (fail (run-operator-command! :migrate (op-profile) facts) 'type-error)
    (fail (run-operator-command! '(:verify-db :service "spine-store") :profile facts)
        'type-error)
    (fail (run-operator-command! '(:verify-db :service "spine-store") (op-profile) nil)
        'type-error)))

;;; A log beside the database outlives a command that is refused or only reads
;;; (FL-APP-19)

(defun op-write-octets! (path octets)
  (alexandria:write-byte-vector-into-file
   (coerce octets '(simple-array (unsigned-byte 8) (*))) path :if-exists :supersede))

(defun op-leave-log! (path sql)
  "Run SQL, one insert, on the migrated database at PATH and leave its files as
a killed writer does: the row is in the -wal alone, and nothing is open."
  (let ((log-file (concatenate 'string path "-wal"))
        (main nil)
        (log-octets nil))
    (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
      (unwind-protect
           (progn (konbini.lib.sqlite:execute! connection sql)
                  (setf main (op-octets path)
                        log-octets (op-octets log-file)))
        (konbini.lib.sqlite:close-connection! connection)))
    (op-write-octets! path main)
    (op-write-octets! log-file log-octets)))

(defun op-damage-main! (path damage)
  "Damage the main file PATH: :HEADER overwrites its first 100 octets, :EMPTY
leaves none."
  (op-write-octets! path (ecase damage
                           (:header (fill (copy-seq (op-octets path)) 88 :end 100))
                           (:empty #()))))

(defparameter *op-damages*
  '((:header "database_unavailable" "\"not_a_database\"")
    (:empty "database_setting_rejected" "\"journal_mode\""))
  "Each damage of OP-DAMAGE-MAIN! and the reason and detail a command gives.")

(defun op-files (path)
  "The octets of the main file at PATH and of its log."
  (list (op-octets path) (op-octets (concatenate 'string path "-wal"))))

(defun op-check-files-kept (path function description)
  "Call FUNCTION and check that the main file at PATH and its log, which holds
something, keep every octet."
  (let ((before (op-files path)))
    (true (plusp (length (second before))) "~A: there is a log" description)
    (funcall function)
    (let ((after (op-files path)))
      (true (equalp (first before) (first after)) "~A: the main file is unchanged" description)
      (true (equalp (second before) (second after)) "~A: the log is unchanged" description))))

(defun op-leave-log-again! (database damage)
  "Make DATABASE a fresh migrated file with one note in its log, and damage it."
  (dolist (suffix '("" "-wal" "-shm"))
    (uiop:delete-file-if-exists (concatenate 'string database suffix)))
  (konbini.lib.sqlite:migrate-database!
   (konbini.lib.sqlite:acquire-database-lock! database)
   (konbini.service.spine-store:spine-store-registry :through 2)
   (constantly "2026-01-01T00:00:00Z") "test")
  (op-leave-log! database "INSERT INTO notes (body) VALUES ('only in the log')")
  (op-damage-main! database damage))

(define-test operator-a-command-refused-a-damaged-database-leaves-its-log
  (dolist (row *op-damages*)
    (destructuring-bind (damage reason detail) row
      (with-op-directory (directory)
        (op-migrate! directory)
        (let ((database (op-database directory))
              (source (op-backup-path directory "source.db")))
          (is = 0 (op-run (list :backup :service "spine-store" :destination source) directory))
          (dolist (action (list '(:verify-db :service "spine-store")
                                (list :backup :service "spine-store"
                                              :destination (op-backup-path directory "b.db"))
                                '(:migrate :service "spine-store" :backup nil)
                                (list :restore :service "spine-store" :source source
                                               :backup (op-backup-path directory "r.db")
                                               :confirm? t)))
            (op-leave-log-again! database damage)
            (op-check-files-kept
             database
             (lambda ()
               (multiple-value-bind (status lines) (op-run action directory)
                 (is = 1 status "~A ~A" damage action)
                 (true (op-failed? lines reason) "~A ~A: ~A" damage action lines)
                 (true (op-field? (sv-line-with lines "command_failed") "detail" detail)
                       "~A ~A: ~A" damage action lines)))
             (list damage (first action))))
          (is equal '("source.db" "source.db.manifest.json")
              (op-file-names (concatenate 'string directory "backups/"))))))))

(define-test operator-a-restore-refused-once-it-read-the-database-leaves-its-log
  ;; Each refusal between the opening of the present database and the
  ;; checkpoint before its replacement. The library's tests hold the checkpoint
  ;; that is refused.
  (flet ((refused (description reason detail &key (before "r.db") lock clock)
           (with-op-directory (directory)
             (op-migrate! directory)
             (let ((database (op-database directory))
                   (source (op-backup-path directory "source.db")))
               (is = 0 (op-run (list :backup :service "spine-store" :destination source)
                               directory))
               (op-leave-log! database "INSERT INTO notes (body) VALUES ('only in the log')")
               (op-check-files-kept
                database
                (lambda ()
                  (multiple-value-bind (status lines)
                      (op-run (list :restore :service "spine-store" :source source
                                             :backup (op-backup-path directory before)
                                             :confirm? t)
                              directory
                              :lock-function
                              (lambda (path)
                                (when lock (funcall lock source))
                                (konbini.lib.sqlite:acquire-database-lock! path))
                              :clock (lambda ()
                                       (when clock
                                         (funcall clock (op-backup-path directory before)))
                                       *op-time*))
                    (is = 1 status "~A" description)
                    (true (op-failed? lines reason) "~A: ~A" description lines)
                    (true (op-field? (sv-line-with lines "command_failed") "detail" detail)
                          "~A: ~A" description lines)))
                description)
               (is equal '("only in the log") (op-notes database) "~A" description)))))
    (refused "a copy that cannot be made" "backup_failed" "\"database_unavailable\""
             :before "absent/r.db")
    (refused "a manifest that cannot be written" "backup_failed" "\"manifest\""
             :clock (lambda (backup)
                      (alexandria:write-string-into-file "taken" (manifest-path backup)
                                                         :if-exists :supersede)))
    (refused "a source gone since it was checked" "restore_failed" "\"database_unavailable\""
             :lock #'delete-file)
    (refused "a source changed since it was checked" "restore_failed" "\"verification\""
             :lock (lambda (source)
                     (let ((connection (konbini.lib.sqlite:open-connection! source :worker)))
                       (konbini.lib.sqlite:execute!
                        connection "UPDATE schema_migrations SET checksum = 'abc'")
                       (konbini.lib.sqlite:close-connection! connection))))))

(define-test operator-commands-that-read-leave-the-log-of-a-sound-database
  (with-op-directory (directory)
    (op-migrate! directory)
    (let ((database (op-database directory)))
      (op-leave-log! database "INSERT INTO notes (body) VALUES ('only in the log')")
      (dolist (action (list '(:verify-db :service "spine-store")
                            (list :backup :service "spine-store"
                                          :destination (op-backup-path directory "b.db"))))
        (op-check-files-kept database
                             (lambda () (is = 0 (op-run action directory) "~A" action))
                             (first action)))
      (is equal '("only in the log") (op-notes database))
      (is equal '("only in the log") (op-notes (op-backup-path directory "b.db"))))))

(define-test operator-migrate-refuses-an-orphan-log-and-restore-does-not
  ;; MD-LIF-110: the main file is gone and its log is not.
  (with-op-directory (directory)
    (op-migrate! directory)
    (let* ((database (op-database directory))
           (log-file (concatenate 'string database "-wal"))
           (live (concatenate 'string directory "live/"))
           (source (op-backup-path directory "source.db")))
      (is = 0 (op-run (list :backup :service "spine-store" :destination source) directory))
      (op-leave-log! database "INSERT INTO notes (body) VALUES ('only in the log')")
      (delete-file database)
      (let ((names (op-file-names live))
            (log-octets (op-octets log-file)))
        (true (plusp (length log-octets)))
        (dolist (backup (list nil (op-backup-path directory "pre.db")))
          (multiple-value-bind (status lines)
              (op-run (list :migrate :service "spine-store" :backup backup) directory)
            (is = 1 status)
            (is = 1 (length lines))
            (true (op-failed? lines "database_unavailable") "~A" lines)
            (let ((line (sv-line-with lines "command_failed")))
              (true (op-field? line "command" "\"migrate\""))
              (true (op-field? line "detail" "\"orphan_log\"") "~A" lines)
              (true (op-field? line "level" "\"error\""))
              (false (search directory line) "a path is in ~A" line)))
          (is equal names (op-file-names live))
          (true (equalp log-octets (op-octets log-file)) "the log is unchanged"))
        (is equal '("source.db" "source.db.manifest.json")
            (op-file-names (concatenate 'string directory "backups/"))))
      (is = 0 (op-run (list :restore :service "spine-store" :source source
                                     :backup (op-backup-path directory "r.db") :confirm? t)
                      directory)
          "restore removes the orphan log, as it did")
      (is equal '() (op-notes database)))))
