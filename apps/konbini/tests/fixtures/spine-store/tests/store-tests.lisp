(in-package #:konbini.service.spine-store.tests)

;;;; The store without a failure injected: construction, preflight, start,
;;;; health and release.

(define-test the-service-defines-its-packages
  (true (find-package "KONBINI.SERVICE.SPINE-STORE"))
  (true (find-package "KONBINI.SERVICE.SPINE-STORE.HTTP")))

(define-test the-registry-is-pure-and-names-the-service
  (let ((first (spine-store-registry)) (second (spine-store-registry)))
    (false (eq first second))
    (is equal "spine-store" (konbini.lib.sqlite:registry-service first))
    (is equal '("0001-notes" "0002-tags")
        (mapcar #'konbini.lib.sqlite:migration-id (konbini.lib.sqlite:registry-migrations first)))
    (is equal '("0001-notes")
        (mapcar #'konbini.lib.sqlite:migration-id
                (konbini.lib.sqlite:registry-migrations (spine-store-registry :through 1))))
    (fail (spine-store-registry :through 3) 'type-error)))

(define-test a-store-made-with-an-earlier-registry-refuses-a-newer-database
  ;; ADR 0005: an older image never runs against a newer schema.
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (older (make-spine-store :name "spine-store" :process-generation "g"
                                    :configuration (slice-for path)
                                    :registry (spine-store-registry :through 1)))
           (same (make-spine-store :name "spine-store" :process-generation "g"
                                   :configuration (slice-for path))))
      (is eq nil (multiple-value-list (preflight-service! same (open-context))))
      (fail (preflight-service! older (open-context))
          'konbini.lib.sqlite:migration-history-mismatch))))

(define-test the-declarations-are-the-fixtures-own-keys
  (let ((declarations (spine-store-declarations "spine-store")))
    (is equal '("spine-store.test.fail-step" "spine-store.test.hold-connection-ms"
                "spine-store.test.hold-start-ms"
                "spine-store.test.report-fault"
                "spine-store.test.worker-critical" "spine-store.test.worker-fault"
                "spine-store.test.worker-fault-armed"
                "spine-store.test.worker-fault-generations")
        (sort (mapcar #'konbini.lib.config:declaration-key declarations) #'string<))
    (true (every (lambda (declaration)
                   (equal "spine-store" (konbini.lib.config:declaration-owner declaration)))
                 declarations))))

(define-test construction-has-no-side-effect
  (with-temporary-directory (directory)
    (let* ((path (path-in directory "app.db"))
           (store (store-at path)))
      (is equal "spine-store" (spine-store-name store))
      (is equal "generation-1" (spine-store-process-generation store))
      (is eq nil (spine-store-pool store))
      (is equal '() (directory-names directory))
      (is = 0 (descriptors-on path)))))

(define-test construction-succeeds-when-the-directory-does-not-exist
  (with-temporary-directory (directory)
    (let ((store (store-at (path-in directory "missing/app.db"))))
      (is eq nil (spine-store-pool store))
      (is equal '() (directory-names directory)))))

(define-test preflight-passes-on-a-migrated-database-and-leaves-no-connection
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (store (store-at path))
           (octets (octets-of path))
           (names (directory-names directory)))
      (is eq nil (multiple-value-list (preflight-service! store (open-context))))
      (is = 0 (descriptors-on path))
      (is eq nil (spine-store-pool store))
      (is equalp octets (octets-of path))
      (true (only-empty-companions-added? names directory path)))))

(define-test preflight-of-an-absent-file-signals-and-creates-nothing
  (with-temporary-directory (directory)
    (let* ((path (path-in directory "app.db"))
           (store (store-at path)))
      (fail (preflight-service! store (open-context)) 'database-unavailable)
      (is equal '() (directory-names directory))
      (is = 0 (descriptors-on path)))))

(define-test preflight-of-a-database-with-no-history-signals
  (with-temporary-directory (directory)
    (let* ((path (path-in directory "app.db"))
           (connection (open-connection! path :migration)))
      (unwind-protect (execute! connection "CREATE TABLE other (x)")
        (close-connection! connection))
      (let ((store (store-at path))
            (octets (octets-of path))
            (names (directory-names directory)))
        (fail (preflight-service! store (open-context)) 'migration-history-mismatch)
        (is = 0 (descriptors-on path))
        (is equalp octets (octets-of path))
        (true (only-empty-companions-added? names directory path))))))

(define-test preflight-of-a-pending-history-signals-the-state
  (with-temporary-directory (directory)
    (let ((path (path-in directory "app.db")))
      (migrate-with! path (make-registry "spine-store" '()))
      (let ((store (store-at path))
            (octets (octets-of path))
            (names (directory-names directory)))
        (handler-case (progn (preflight-service! store (open-context))
                             (true nil "preflight accepted a pending history"))
          (spine-store-history-not-current (condition)
            (is eq :pending (spine-store-history-not-current-state condition))))
        (is = 0 (descriptors-on path))
        (is equalp octets (octets-of path))
        (true (only-empty-companions-added? names directory path))))))

(define-test preflight-checks-the-operation-first
  (with-temporary-directory (directory)
    (let ((store (store-at (migrated-database directory))))
      (fail (preflight-service! store (open-context :stop-requested? (constantly t)))
          'operation-aborted)
      (fail (preflight-service! store (open-context :clock (constantly 10) :deadline-ms 5))
          'operation-deadline-exceeded))))

(define-test start-then-health-ready-and-the-ledger-order
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (store (store-at path))
           (ledger (make-handle-ledger)))
      (is eq nil (multiple-value-list (start-service! store (open-context) ledger)))
      (is equal '(:request-pool :readiness-probe :worker) (ledger-held-kinds ledger))
      (true (spine-store-pool store))
      (true (health-ready? (service-health store)))
      (is eq nil (health-reasons (service-health store)))
      (add-note! store "hello")
      (is = 1 (count-notes store))
      (settle! store)
      (let ((pool (spine-store-pool store)))
        (multiple-value-bind (failed late) (release-handles! ledger)
          (is eq nil failed)
          (is eq nil late))
        (is eq nil (spine-store-pool store))
        (true (pool-closed? pool))
        (is = 0 (descriptors-on path))))))

(define-test health-of-a-store-that-is-not-started-is-not-ready
  (with-temporary-directory (directory)
    (let ((health (service-health (store-at (migrated-database directory)))))
      (false (health-ready? health))
      (is equal '(:not-started) (health-reasons health)))))

(define-test notes-need-a-started-store
  (with-temporary-directory (directory)
    (let ((store (store-at (migrated-database directory))))
      (fail (add-note! store "x") 'spine-store-not-started)
      (fail (count-notes store) 'spine-store-not-started))))

(define-test a-fresh-instance-on-the-same-path-starts-again
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (first (store-at path))
           (first-ledger (make-handle-ledger)))
      (start-service! first (open-context) first-ledger)
      (add-note! first "kept")
      (settle! first)
      (release-handles! first-ledger)
      (let ((second (store-at path))
            (second-ledger (make-handle-ledger)))
        (start-service! second (open-context) second-ledger)
        (true (health-ready? (service-health second)))
        (is = 1 (count-notes second))
        (settle! second)
        (release-handles! second-ledger)))))

(define-test construction-accepts-keywords-added-later-and-ignores-them
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (extra (make-spine-store :name "spine-store" :configuration (slice-for path)
                                    :process-generation "generation-1"
                                    :listener :later :another 2))
           (ledger (make-handle-ledger)))
      (is equal "spine-store" (spine-store-name extra))
      (is equal "generation-1" (spine-store-process-generation extra))
      (is eq nil (spine-store-pool extra))
      (is = 0 (descriptors-on path))
      (start-service! extra (open-context) ledger)
      (true (health-ready? (service-health extra)))
      (settle! extra)
      (release-handles! ledger))))

(define-test a-slice-missing-a-required-key-is-a-type-error
  (with-temporary-directory (directory)
    (let ((slice (slice-for (migrated-database directory))))
      (dolist (entry slice)
        (fail (make-spine-store :name "spine-store" :process-generation "generation-1"
                                :configuration (remove entry slice))
            'type-error)))))

(defun copy-octets! (from to)
  "Write the octets of the file named FROM to a new file named TO."
  (with-open-file (stream (sb-ext:parse-native-namestring to) :direction :output
                          :element-type '(unsigned-byte 8) :if-exists :error)
    (write-sequence (octets-of from) stream)))

(define-test preflight-leaves-the-main-file-and-the-wal-alone
  ;; The database is a copy taken while a writer was open, as a crash leaves
  ;; it: frames in the WAL and no -shm. A :WORKER connection opened by
  ;; preflight would be the last to close and would checkpoint: the main
  ;; file would change and the WAL be emptied.
  (with-temporary-directory (directory)
    (let* ((source (migrated-database directory))
           (path (path-in directory "copy.db"))
           (wal (concatenate 'string path "-wal"))
           (writer (open-connection! source :worker)))
      (unwind-protect
           (progn (execute! writer "INSERT INTO notes (body) VALUES ('left in the wal')")
                  (copy-octets! source path)
                  (copy-octets! (concatenate 'string source "-wal") wal))
        (close-connection! writer))
      (let ((before (octets-of path)))
        (true (plusp (length (octets-of wal))) "frames were left in the WAL")
        (preflight-service! (store-at path) (open-context))
        (true (equalp before (octets-of path)) "the main file changed")
        (true (plusp (length (octets-of wal))) "the WAL was emptied or removed")))))

(define-test preflight-beside-an-open-writer-changes-nothing
  ;; A second connection, a writer, is open and has left frames in the WAL.
  ;; Preflight reads through them and leaves both files as they were.
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (wal (concatenate 'string path "-wal"))
           (writer (open-connection! path :worker)))
      (unwind-protect
           (progn
             (execute! writer "INSERT INTO notes (body) VALUES ('held in the wal')")
             (let ((before (octets-of path))
                   (wal-before (octets-of wal)))
               (true (plusp (length wal-before)) "frames were left in the WAL")
               (is eq nil (multiple-value-list (preflight-service! (store-at path) (open-context))))
               (true (equalp before (octets-of path)) "the main file changed")
               (true (equalp wal-before (octets-of wal)) "the WAL changed")))
        (close-connection! writer))
      ;; While another connection of the process holds a lock on the file,
      ;; SQLite keeps a closed connection's descriptor and closes it with
      ;; the last lock (POSIX locks are per process). So count afterwards.
      (is = 0 (descriptors-on path)))))

(define-test health-is-bounded-by-what-is-left-of-the-application-budget
  ;; ADR 0007, "Liveness, readiness, and degradation": the store check is
  ;; capped by the remaining budget as well as by the readiness timeout.
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (store (store-at path))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (unwind-protect
           (progn
             ;; Budget left: ready
             (true (health-ready? (service-health store (open-context))))
             ;; One millisecond left is still a budget
             (true (health-ready? (service-health store (open-context :clock (constantly 99)
                                                                      :deadline-ms 100))))
             ;; Nothing left: unready, and the database is not asked
             (let ((health (service-health store (open-context :clock (constantly 100)
                                                               :deadline-ms 100))))
               (false (health-ready? health))
               (is equal '(:budget-exhausted) (health-reasons health)))
             ;; Without a context the store's own timeout is the only bound
             (true (health-ready? (service-health store))))
        (settle! store)
        (release-handles! ledger)))))
