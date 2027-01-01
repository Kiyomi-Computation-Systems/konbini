(defpackage #:konbini.lib.sqlite
  (:documentation "The SQLite persistence shell (ADR 0005). The docstrings
of the exported names are the contract. Nothing outside this package sees
an object or a condition of the cl-sqlite binding.")
  (:use #:common-lisp)
  (:import-from #:serapeum #:nlet)
  (:import-from #:trivia #:ematch)
  (:export
   ;; conditions
   #:database-error #:database-error-path
   #:sqlite-runtime-unsupported #:sqlite-runtime-unsupported-version
   #:database-unavailable #:database-unavailable-reason
   #:database-setting-rejected #:database-setting-rejected-setting
   #:database-busy
   #:database-constraint-violation
   #:database-statement-failed #:database-statement-failed-code
   #:connection-misuse #:connection-misuse-reason
   #:database-pool-exhausted #:database-pool-closed
   #:migration-registry-invalid #:migration-registry-invalid-reason
   #:migration-registry-invalid-id
   #:migration-fragment-invalid #:migration-fragment-invalid-reason
   #:migration-fragment-invalid-fragment #:migration-fragment-invalid-version
   #:migration-history-mismatch #:migration-history-mismatch-reason
   #:migration-history-mismatch-id
   #:migration-locked
   #:migration-failed #:migration-failed-id #:migration-failed-statement-index
   #:migration-failed-cause
   #:database-lock-held #:database-lock-unavailable
   #:database-lock-unavailable-errno
   #:backup-destination-exists
   #:backup-failed #:backup-failed-cause
   #:restore-failed #:restore-failed-cause
   ;; runtime
   #:sqlite-version-supported? #:loaded-sqlite-version #:check-sqlite-runtime!
   ;; connections
   #:+busy-timeout-ms+ #:+connection-roles+
   #:connection #:open-connection! #:close-connection! #:connection-open?
   #:connection-path #:connection-role #:connection-settings
   #:set-connection-busy-timeout!
   #:connection-in-transaction? #:connection-in-write-transaction?
   #:connection-busy-statement-count
   #:execute! #:query-rows #:query-value
   ;; the write-ahead log
   #:truncate-log!
   ;; transactions
   #:call-with-read-transaction #:call-with-write-transaction
   #:with-read-transaction #:with-write-transaction
   ;; pool
   #:pool #:make-pool! #:close-pool! #:pool-closed? #:pool-size #:pool-idle-count
   #:pool-waiter-count #:pool-lost-count #:call-with-pooled-connection #:with-pooled-connection
   ;; readiness
   #:readiness-probe #:open-readiness-probe! #:close-readiness-probe!
   #:check-database-readiness
   ;; migrations
   #:migration #:make-migration #:migration-id #:migration-statements
   #:migration-digest #:migration-id? #:migration-payload #:compute-migration-digest
   #:registry #:make-registry #:registry-service #:registry-migrations
   #:judge-history
   ;; migration fragments
   #:migration-fragment #:make-migration-fragment #:migration-fragment-name
   #:migration-fragment-statements #:migration-fragment-findings
   #:fragment-finding #:fragment-finding-kind #:fragment-finding-fragment
   #:fragment-finding-versions #:fragment-finding-migration
   ;; lock
   #:database-lock #:database-lock-path #:database-lock-file-name
   #:acquire-database-lock! #:database-directory-writable?
   #:database-file-absent?
   ;; runner
   #:database-history-state #:migrate-database!
   ;; verification
   #:verification-report #:verify-database #:verification-ok? #:verification-sound?
   #:verification-report-sqlite-version #:verification-report-journal-mode
   #:verification-report-history #:verification-report-integrity
   #:verification-report-foreign-key-tables
   ;; backup
   #:backup-database! #:sync-path!
   ;; restore
   #:file-sha-256 #:replace-database!))
