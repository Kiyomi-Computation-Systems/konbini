(in-package #:konbini.service.koseki.tests)

;;;; The five operations of ADR 0007 on a service whose database is a real file.

(defmacro returns-no-value (form)
  "Assert that FORM returns no value."
  `(is eq nil (multiple-value-list ,form)))

(define-test a-fresh-database-is-refused-by-preflight-and-accepted-after-migrate
  (with-path (path)
    (let ((service (service-at path)))
      (fail (preflight-service! service (open-context)) 'database-unavailable)
      ;; the refusal created nothing
      (is equal '() (file-names path))
      (migrate! path)
      (returns-no-value (preflight-service! service (open-context))))))

;;; Order and kinds of what a start acquires
(defparameter *start-kinds*
  '(:verifier-keys :blocklist :password-hasher :dummy-phc :attempt-budget :request-pool
    :readiness-probe :worker)
  "The kinds of the handles of a started service, in the order it acquires them. libargon2, opened
after the first, is not among them: nothing closes it (OPEN-ARGON2!).")

(defun refused-state (path)
  "The state with which preflight refuses the database at PATH, or :ACCEPTED."
  (handler-case (progn (preflight-service! (service-at path) (open-context)) :accepted)
    (koseki-history-not-current (condition) (koseki-history-not-current-state condition))))

(define-test preflight-refuses-every-history-but-the-current-one
  (with-path (path)
    ;; a database file with no table
    (with-connection (connection path :migration) (query-value connection "SELECT 1"))
    (is eq :fresh (refused-state path))
    (migrate! path (make-registry "koseki" (list (first (registry-migrations
                                                         (koseki-registry))))))
    (is eq :pending (refused-state path))
    (migrate! path)
    (is eq :accepted (refused-state path))
    (with-connection (connection path)
      (execute! connection "UPDATE schema_migrations SET checksum = 'x' WHERE id LIKE '0001%'"))
    (fail (preflight-service! (service-at path) (open-context)) 'migration-history-mismatch)))

(defun leave-a-log-behind! (path)
  "Give the database at PATH a committed change that is still in its write-ahead log, with no
connection open, as a killed process leaves it. The name of the log."
  (let* ((log (concatenate 'string path "-wal"))
         (files (with-connection (connection path)
                  (execute! connection
                            "UPDATE schema_migrations SET application_revision = 'other'")
                  (list (cons path (octets-of path)) (cons log (octets-of log))))))
    (dolist (file files log)
      (alexandria:write-byte-vector-into-file (cdr file) (car file) :if-exists :supersede
                                                                    :if-does-not-exist :create))))

(define-test preflight-changes-no-octet-of-a-cleanly-closed-database
  ;; it may leave an empty write-ahead log and its index beside the file
  (with-database (path)
    (let ((before (octets-of path)))
      (preflight-service! (service-at path) (open-context))
      (is equalp before (octets-of path))
      (is equal '() (set-difference (file-names path)
                                    '("koseki.db" "koseki.db.lock" "koseki.db-shm"
                                      "koseki.db-wal")
                                    :test #'string=))
      (is equalp #() (octets-of (concatenate 'string path "-wal"))))))

(define-test preflight-moves-no-log-into-the-database-and-leaves-nothing-open
  (with-database (path)
    (let* ((service (service-at path))
           (log (leave-a-log-behind! path))
           (before (list (octets-of path) (octets-of log)))
           (descriptors (open-descriptors)))
      (true (plusp (length (octets-of log))))
      (preflight-service! service (open-context))
      ;; the last connection to close moves the log into the database, unless told not to
      (is equalp before (list (octets-of path) (octets-of log)))
      (is = descriptors (open-descriptors))
      (false (koseki-pool service)))))

(define-test preflight-that-refuses-leaves-nothing-open
  (with-path (path)
    (migrate! path (make-registry "koseki" '()))
    (let ((descriptors (open-descriptors)))
      (is eq :pending (refused-state path))
      (is = descriptors (open-descriptors)))))

(define-test construction-opens-and-creates-nothing
  (with-path (path)
    (let ((descriptors (open-descriptors)))
      (service-at path)
      (is equal '() (file-names path))
      (is = descriptors (open-descriptors)))))

(define-test a-service-reads-the-keys-of-its-own-name
  (with-database (path)
    (returns-no-value (preflight-service! (service-at path :name "other") (open-context)))))

(define-test a-service-needs-each-key-and-the-error-names-keys-and-no-value
  (let ((slice (slice-for "/marker-path/koseki.db" :pool-size 777001 :checkout-timeout-ms 777002
                                                   :readiness-timeout-ms 777003))
        (canaries (make-canary-search (cons (make-canary "blocklist-line" *blocklist-line*)
                                            (koseki-canaries)))))
    (is = 24 (length slice))
    (true (service-of slice))
    (dolist (missing slice)
      (let ((report (handler-case (progn (service-of (remove missing slice)) "accepted")
                      (type-error (condition) (princ-to-string condition)))))
        ;; every key is named, the missing one as what was expected
        (dolist (entry slice)
          (true (search (car entry) report) "~A is not in ~A" (car entry) report))
        (false (search "marker" report))
        (false (search "777" report))
        (is equal '() (search-content canaries "report" report))))))

(defun check-out-together (pool count function)
  "Call FUNCTION while this thread has COUNT connections of POOL."
  (if (zerop count)
      (funcall function)
      (with-pooled-connection (connection pool)
        (declare (ignore connection))
        (check-out-together pool (1- count) function))))

(define-test each-database-setting-has-its-own-effect
  (with-database (path)
    (with-started-service (service ledger (service-of (slice-for path :pool-size 3
                                                                      :checkout-timeout-ms 150
                                                                      :readiness-timeout-ms 700)))
      (flet ((past-the-pool ()
               (handler-case (check-out-together (koseki-pool service) 4 (constantly :had))
                 (database-pool-exhausted () :exhausted))))
        (is eq :had (check-out-together (koseki-pool service) 3 (constantly :had)))
        (multiple-value-bind (outcome milliseconds) (milliseconds-of #'past-the-pool)
          (is eq :exhausted outcome)
          (true (<= 140 milliseconds 600) "the checkout waited ~D ms" milliseconds)))
      ;; with no context, and with one whose budget is far longer
      (dolist (arguments (list '() (list (open-context))))
        (call-with-busy-database
         path
         (lambda ()
           (multiple-value-bind (health milliseconds)
               (milliseconds-of (lambda () (apply #'service-health service arguments)))
             (is equal '(:database-busy) (health-reasons health))
             (true (<= 610 milliseconds 3000) "readiness waited ~D ms" milliseconds))))
        (true (health-ready? (service-health service)))))))

(define-test preflight-and-start-obey-a-stop-request-and-a-deadline
  (with-database (path)
    (let ((service (service-at path))
          (ledger (make-handle-ledger)))
      (flet ((late () (open-context :clock (constantly 10) :deadline-ms 5)))
        (fail (preflight-service! service (aborted-at-check 1)) 'operation-aborted)
        (fail (preflight-service! service (late)) 'operation-deadline-exceeded)
        (fail (start! service (aborted-at-check 1) ledger) 'operation-aborted)
        (fail (start! service (late) ledger) 'operation-deadline-exceeded))
      (is equal '() (ledger-held-kinds ledger)))))

(define-test a-start-stopped-half-way-leaves-what-it-acquired-on-the-ledger
  ;; SVC-07: the service releases nothing itself. START-TESTS stops it at every step
  (with-database (path)
    (let ((service (service-at path))
          (ledger (make-handle-ledger))
          (descriptors (open-descriptors)))
      (fail (start! service (aborted-at-check 10) ledger) 'operation-aborted)
      (is equal (butlast *start-kinds* 2) (ledger-held-kinds ledger))
      (false (health-ready? (service-health service)))
      (let ((pool (koseki-pool service)))
        (false (pool-closed? pool))
        (stop-and-release! service ledger)
        (true (pool-closed? pool)))
      (false (koseki-pool service))
      (is = descriptors (open-descriptors)))))

(define-test a-started-service-is-ready-until-its-handles-are-released
  (with-database (path)
    (let ((service (service-at path))
          (ledger (make-handle-ledger))
          (descriptors (open-descriptors)))
      (is equal '(:not-started) (health-reasons (service-health service)))
      (returns-no-value (start! service (open-context) ledger))
      ;; ADR 0007, SVC-04: in the order they were acquired
      (is equal *start-kinds* (ledger-held-kinds ledger))
      (let ((health (service-health service)))
        (true (health-ready? health))
        (false (health-degraded? health)))
      (returns-no-value (drain-service! service))
      (returns-no-value (stop-service! service (open-context)))
      ;; neither released a recorded handle
      (is equal *start-kinds* (ledger-held-kinds ledger))
      (false (pool-closed? (koseki-pool service)))
      (is equal '(() () ()) (multiple-value-list (stop-and-release! service ledger)))
      (is equal '(:not-started) (health-reasons (service-health service)))
      (is = descriptors (open-descriptors)))))

(define-test start-never-migrates
  (with-path (path)
    (let ((service (service-at path))
          (ledger (make-handle-ledger)))
      (fail (start! service (open-context) ledger) 'database-unavailable)
      (is equal '() (file-names path))
      ;; what a start acquires before the pool is in memory only
      (is equal (butlast *start-kinds* 3) (ledger-held-kinds ledger))
      (is equal '(() () ()) (multiple-value-list (stop-and-release! service ledger))))))

(define-test stop-is-safe-on-a-service-that-never-started
  (with-path (path)
    (returns-no-value (stop-service! (service-at path) (open-context)))
    (is equal '() (file-names path))))

(define-test health-does-not-wait-for-a-connection-and-obeys-the-budget
  (with-database (path)
    (with-started-service (service ledger path)
      (is equal '(:budget-exhausted)
          (health-reasons (service-health service (open-context :clock (constantly 5)
                                                                :deadline-ms 5))))
      (with-pooled-connection (one (koseki-pool service))
        (declare (ignore one))
        (true (health-ready? (service-health service)))
        (with-pooled-connection (two (koseki-pool service))
          (declare (ignore two))
          (is equal '(nil (:pool-saturated))
              (let ((health (service-health service)))
                (list (health-ready? health) (health-reasons health)))))))))

(define-test a-service-whose-pool-lost-a-connection-is-ready-and-degraded
  (with-database (path)
    (with-started-service (service ledger path)
      (with-pooled-connection (connection (koseki-pool service))
        (close-connection! connection))
      (let ((health (service-health service)))
        (true (health-ready? health))
        (true (health-degraded? health))
        (is equal '(:pool-shrunken) (health-reasons health))))))

(define-test a-service-that-lost-a-connection-and-its-worker-says-both
  ;; WATCHED: the pool's loss hides the worker's
  (with-database (path)
    (with-started-service (service ledger path)
      (with-pooled-connection (connection (koseki-pool service))
        (close-connection! connection))
      (drain-service! service)
      ;; a worker that has stopped is unhealthy
      (await! "the end of the worker" (lambda () (not (worker-healthy? service))))
      (let ((health (service-health service)))
        (true (health-ready? health))
        (true (health-degraded? health))
        (is equal '(:noncritical-worker-unhealthy :pool-shrunken) (health-reasons health))))))

(define-test two-services-in-one-image-share-nothing
  (with-database (path)
    (with-started-service (one one-ledger path)
      (with-started-service (two two-ledger path)
        (false (eq (koseki-pool one) (koseki-pool two)))
        (stop-and-release! two two-ledger)
        (true (health-ready? (service-health one)))
        (is equal '(:not-started) (health-reasons (service-health two)))))))

(define-test the-tests-leave-no-descriptor-open
  ;; `make test` runs every suite in one image, and a listener there dies when it is given
  ;; descriptor 1024. The first database of the image takes the lock of the one path.
  (flet ((run! ()
           (with-database (path)
             (preflight-service! (service-at path) (open-context))
             (with-started-service (service ledger path)
               (true (health-ready? (service-health service)))))))
    (run!)
    (let ((before (open-descriptors)))
      (true (plusp before))
      (dotimes (count 5) (run!))
      (is = before (open-descriptors)))))
