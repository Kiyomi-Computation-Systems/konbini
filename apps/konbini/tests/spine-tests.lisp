(in-package #:konbini.app.tests)

;;;; The spine profile through the real coordinator, the real fixtures and
;;;; real databases (Phase 1 plan, WP7: "the store fixture on temporary
;;;; databases, and two instances side by side").

(defun spine-directory-name ()
  "A new name of a directory, ending in a slash."
  (format nil "konbini-spine-~36R-~36R/" (get-universal-time)
          (random (expt 36 8) (make-random-state t))))

(defun call-with-spine-directory (function &optional (name (spine-directory-name)))
  "Call FUNCTION with the native namestring, ending in a slash, of an empty
directory NAME below the temporary one, and remove it afterwards. The lock of a
database is never given back: its file stays open for the life of the process,
once for each path (ADR 0005). So tests that each want a new database, and no
other path, give one NAME; two calls with it at a time would share the
directory."
  (let ((directory (ensure-directories-exist
                    (uiop:ensure-directory-pathname
                     (merge-pathnames name (uiop:temporary-directory))))))
    (unwind-protect (funcall function (sb-ext:native-namestring (truename directory)))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun spine-migrate! (path)
  "Bring the database at PATH up to the store fixture's history."
  (konbini.lib.sqlite:migrate-database!
   (konbini.lib.sqlite:acquire-database-lock! path)
   (konbini.service.spine-store:spine-store-registry)
   (constantly "2026-01-01T00:00:00Z") "test"))

(defun spine-configuration (path &rest pairs)
  "The configuration of the spine profile with the store's database at PATH
and PAIRS, (KEY . TEXT), set besides."
  (st-assemble-profile-configuration
   (konbini.app.spine:make-spine-profile)
   :reader (let ((variables (mapcar (lambda (pair)
                                      (cons (konbini.lib.config:environment-name (car pair))
                                            (cdr pair)))
                                    (acons "spine-store.database.path" path
                                           (st-allowing-insecure pairs)))))
             (lambda () variables))))

(defun spine-application (path &rest pairs)
  "A fresh application of the spine profile on PATH."
  (make-application (konbini.app.spine:make-spine-profile)
                    (apply #'spine-configuration path pairs)
                    :listen-function (lambda (handler settings context)
                                       (declare (ignore handler settings context))
                                       (constantly t))))

(defun spine-service (application name)
  "The service value of NAME in APPLICATION's registry, or NIL."
  (let ((entry (find name (application-services application)
                     :key #'service-runtime-name :test #'string=)))
    (and entry (service-runtime-service entry))))

(defun spine-names (application)
  (mapcar #'service-runtime-name (application-services application)))

(define-test spine-loading-the-profile-registers-nothing
  ;; ADR 0002, "Load-side-effect checks": loading a profile does not populate
  ;; a registry, and no service is reachable without an instance.
  (let ((profile (konbini.app.spine:make-spine-profile)))
    (is eq :spine (profile-id profile))
    (is equal '(:spine-store :spine-echo) (mapcar #'service-spec-id (profile-services profile)))
    (false (eq profile (konbini.app.spine:make-spine-profile))))
  (call-with-spine-directory
   (lambda (directory)
     (let* ((path (concatenate 'string directory "app.db"))
            (application (spine-application path)))
       (is eq :new (application-state application))
       (is equal '() (application-services application))
       (false (probe-file path) "making an application created the database")))))

(define-test spine-starts-serves-and-stops
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db")))
       (spine-migrate! path)
       (let ((application (spine-application path)))
         (is eq :running (start-application! application))
         (is equal '("APP-01" "APP-02" "APP-03" "APP-04") (application-rows application))
         (is equal '("spine-store" "spine-echo") (spine-names application))
         (let ((store (spine-service application "spine-store")))
           (konbini.service.spine-store:add-note! store "one")
           (is = 1 (konbini.service.spine-store:count-notes store))
           (is equal (application-process-generation application)
               (konbini.service.spine-store:spine-store-process-generation store))
           (is eq :stopped (stop-application! application))
           (false (konbini.service.spine-store:spine-store-pool store)))
         (is = 0 (application-exit-status application))
         (true (final-report-complete? (application-final-report application)))
         (is equal '() (final-report-failures (application-final-report application))))
       ;; ADR 0007 AC 3: a fresh application starts in the same image.
       (let ((again (spine-application path)))
         (is eq :running (start-application! again))
         (is = 1 (konbini.service.spine-store:count-notes (spine-service again "spine-store")))
         (is eq :stopped (stop-application! again))
         (is = 0 (application-exit-status again)))))))

(define-test spine-two-applications-side-by-side-share-nothing
  ;; The package's watched failure at the application level: the
  ;; FL-AKB-LIFE-01 pattern, a package-global slot for the store's pool.
  (call-with-spine-directory
   (lambda (directory)
     (let ((path-a (concatenate 'string directory "a.db"))
           (path-b (concatenate 'string directory "b.db")))
       (spine-migrate! path-a)
       (spine-migrate! path-b)
       (let ((a (spine-application path-a))
             (b (spine-application path-b
                                   '("application.service.spine-echo.enabled" . "false"))))
         (is eq :running (start-application! a))
         (is eq :running (start-application! b))
         (is equal '("spine-store" "spine-echo") (spine-names a))
         (is equal '("spine-store") (spine-names b))
         (false (equal (application-process-generation a) (application-process-generation b)))
         (let ((store-a (spine-service a "spine-store"))
               (store-b (spine-service b "spine-store")))
           (false (eq (konbini.service.spine-store:spine-store-pool store-a)
                      (konbini.service.spine-store:spine-store-pool store-b)))
           (konbini.service.spine-store:add-note! store-a "only in a")
           (is = 1 (konbini.service.spine-store:count-notes store-a))
           (is = 0 (konbini.service.spine-store:count-notes store-b))
           (is eq :stopped (stop-application! a))
           (is eq :running (application-state b))
           (konbini.service.spine-store:add-note! store-b "b still works")
           (is = 1 (konbini.service.spine-store:count-notes store-b))
           (is eq :stopped (stop-application! b)))
         (is = 0 (application-exit-status a))
         (is = 0 (application-exit-status b)))))))

(define-test spine-a-held-lock-fails-before-anything-is-opened
  (call-with-spine-directory
   (lambda (directory)
     (let* ((path (concatenate 'string directory "never.db"))
            (application
              (make-application
               (konbini.app.spine:make-spine-profile) (spine-configuration path)
               :lock-function (lambda (asked)
                                (error 'konbini.lib.sqlite:database-lock-held :path asked)))))
       (is eq :stopped (start-application! application))
       (is equal '(("spine-store" . "database_lock_held"))
           (final-report-failures (application-final-report application)))
       (is equal '() (application-services application))
       (is = 1 (application-exit-status application))
       (is equal '() (uiop:directory-files directory) "a file was created")))))

(define-test spine-an-unmigrated-database-fails-preflight-and-is-not-migrated
  (call-with-spine-directory
   (lambda (directory)
     (let* ((path (concatenate 'string directory "absent.db"))
            (application (spine-application path)))
       (is eq :stopped (start-application! application))
       (is equal '(("spine-store" . "preflight_failed"))
           (final-report-failures (application-final-report application)))
       (is = 1 (application-exit-status application))
       (false (probe-file path) "serve created or migrated a database")
       (is equal '("spine-store" "spine-echo") (spine-names application))
       (false (konbini.service.spine-store:spine-store-pool
               (spine-service application "spine-store")))))))

(define-test spine-a-fault-key-fails-the-start-and-releases-the-pool
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db")))
       (spine-migrate! path)
       (let ((application (spine-application path '("spine-store.test.fail-step" . "start"))))
         (is eq :stopped (start-application! application))
         (is equal '(("spine-store" . "start_failed"))
             (final-report-failures (application-final-report application)))
         (true (final-report-complete? (application-final-report application)))
         (is = 1 (application-exit-status application))
         (false (konbini.service.spine-store:spine-store-pool
                 (spine-service application "spine-store"))))))))

(define-test spine-a-failing-stop-of-the-echo-still-stops-the-store
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db")))
       (spine-migrate! path)
       (let ((application (spine-application path '("spine-echo.test.fail-step" . "stop"))))
         (is eq :running (start-application! application))
         (let ((store (spine-service application "spine-store")))
           (is eq :stopped (stop-application! application))
           (false (konbini.service.spine-store:spine-store-pool store)))
         (is equal '(("spine-echo" . "stop_failed"))
             (final-report-failures (application-final-report application)))
         (is = 1 (application-exit-status application)))))))

(define-test spine-an-unknown-fault-value-is-refused-by-configuration
  ;; Decision 12: the test-control keys are validated like any key.
  (fail (spine-configuration "/tmp/konbini-none.db" '("spine-store.test.fail-step" . "explode"))
      'konbini.lib.config:invalid-configuration))

(define-test spine-a-slice-missing-a-key-is-a-construction-failure
  ;; The store's constructor refuses a slice without one of its keys; through
  ;; the coordinator that is construction_failed and the store stays out of
  ;; the registry.
  (call-with-spine-directory
   (lambda (directory)
     (let* ((path (concatenate 'string directory "app.db"))
            (store-spec (first (profile-services (konbini.app.spine:make-spine-profile))))
            (profile
              (make-profile
               :id :spine
               :services
               (list (make-service-spec
                      :id :spine-store :required? t :database? t
                      :declarations (service-spec-declarations store-spec)
                      :constructor
                      (lambda (&rest arguments &key configuration &allow-other-keys)
                        (apply #'konbini.service.spine-store:make-spine-store
                               :configuration (remove "spine-store.database.pool-size"
                                                      configuration :key #'car :test #'string=)
                               arguments))))))
            (application
              (make-application
               profile
               (st-assemble-profile-configuration
                profile
                :reader (lambda ()
                          (list (cons "KONBINI_SPINE_STORE_DATABASE_PATH" path))))
               :lock-function (lambda (asked) (list :lock asked)))))
       (is eq :stopped (start-application! application))
       (is equal '(("spine-store" . "construction_failed"))
           (final-report-failures (application-final-report application)))
       (is equal '() (application-services application))
       (is = 1 (application-exit-status application))))))

;;;; The store's real worker through the real coordinator (Phase 1 plan,
;;;; WP9). These rest on real time: the supervisor ticks by itself.

(defun %spine-konbini-thread-set ()
  "The live threads the supervisors and workers of this image own: the
threads themselves, not their number."
  (remove-if-not (lambda (thread) (search "konbini" (sb-thread:thread-name thread)))
                 (sb-thread:list-all-threads)))

(defun %spine-no-new-thread? (before)
  "True when every live konbini thread is one of BEFORE, a list from
`%spine-konbini-thread-set`. A thread of BEFORE that has ended is fine."
  (every (lambda (thread) (member thread before :test #'eq))
         (%spine-konbini-thread-set)))

(define-test spine-no-new-thread-check-ignores-a-thread-that-ended-meanwhile
  ;; A thread an earlier test released ends during this one: the count falls,
  ;; and nothing leaked. The identity check passes; a count comparison fails.
  (let* ((release (sb-thread:make-semaphore))
         (thread (sb-thread:make-thread (lambda () (sb-thread:wait-on-semaphore release))
                                        :name "konbini-hygiene-probe"))
         (before (%spine-konbini-thread-set)))
    (true (member thread before :test #'eq))
    (sb-thread:signal-semaphore release)
    (sb-thread:join-thread thread)
    (true (fk-wait-until (lambda () (%spine-no-new-thread? before)))
          "an ended thread of the before-set was counted as new")))

(define-test spine-no-new-thread-check-sees-a-thread-started-meanwhile
  (let* ((release (sb-thread:make-semaphore))
         (before (%spine-konbini-thread-set))
         (thread (sb-thread:make-thread (lambda () (sb-thread:wait-on-semaphore release))
                                        :name "konbini-hygiene-probe")))
    (unwind-protect (false (%spine-no-new-thread? before))
      (sb-thread:signal-semaphore release)
      (sb-thread:join-thread thread))
    (true (fk-wait-until (lambda () (%spine-no-new-thread? before))))))

(defun %spine-descriptors-under (path)
  "The targets of this process's open descriptors that begin with PATH: a
database file and the files SQLite keeps beside it. The lock file is left
out: an application never releases its database lock (START-APPLICATION!,
step 2), so every application of this image keeps that one."
  (remove-if-not (lambda (target)
                   (and target
                        (alexandria:starts-with-subseq path target)
                        (not (alexandria:ends-with-subseq ".lock" target))))
                 (mapcar (lambda (number)
                           (sb-unix:unix-readlink (format nil "/proc/self/fd/~D" number)))
                         (alexandria:iota 1024))))

(defun %spine-close-left-handles! (store path)
  "A stop that ran past its deadline releases nothing beneath a live worker
(MD-LIF-33), so the pool and the readiness probe of STORE are still open
once the worker is gone. Close them, and require that this process then
holds no descriptor on the database at PATH."
  (true (consp (%spine-descriptors-under path))
        "the stop left nothing open: this cleanup is no longer needed")
  (true (konbini.service.spine-store:spine-store-pool store) "the stop released the pool")
  (konbini.service.spine-store:close-left-handles! store)
  (is equal '() (%spine-descriptors-under path)))

(define-test spine-a-worker-that-exhausts-its-budget-shuts-the-application-down
  ;; ADR 0007, APP-10: a readiness-critical worker's terminal condition in
  ;; :running begins a coordinated shutdown and the exit status is nonzero.
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db")))
       (spine-migrate! path)
       (let ((application (spine-application path
                                             '("spine-store.test.worker-fault" . "exit")
                                             '("spine-store.test.worker-fault-armed" . "false")
                                             '("application.worker.restart-max" . "1"))))
         (is eq :running (start-application! application))
         (konbini.service.spine-store:arm-worker-fault!
          (spine-service application "spine-store"))
         ;; One restart after a backoff of one to two seconds, then the
         ;; second failure is terminal.
         (true (fk-wait-until (lambda () (eq :draining (application-state application))))
               "the terminal condition did not begin the shutdown")
         (is eq :stopped (stop-application! application))
         (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-11" "APP-14")
             (application-rows application))
         (is equal '(("spine-store" . "worker_restart_budget_exhausted"))
             (final-report-failures (application-final-report application)))
         (true (final-report-complete? (application-final-report application)))
         (is = 1 (application-exit-status application))
         (false (konbini.service.spine-store:spine-store-pool
                 (spine-service application "spine-store"))))))))

(define-test spine-a-critical-worker-failing-before-its-report-fails-the-start
  ;; SVC-06: the initial report is a failure, so the start fails.
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db")))
       (spine-migrate! path)
       (let ((application (spine-application
                           path '("spine-store.test.worker-fault" . "error-before-report")))
             (before (%spine-konbini-thread-set)))
         (is eq :stopped (start-application! application))
         ;; No supervisor or worker thread outlives the stopped application.
         (true (fk-wait-until (lambda () (%spine-no-new-thread? before)))
               "a thread outlived the failed start")
         (false (member "APP-04" (application-rows application) :test #'string=))
         (is equal '(("spine-store" . "start_failed"))
             (final-report-failures (application-final-report application)))
         (true (final-report-complete? (application-final-report application)))
         (is = 1 (application-exit-status application)))))))

(define-test spine-a-noncritical-worker-failure-leaves-the-application-running
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db")))
       (spine-migrate! path)
       (let ((application (spine-application
                           path '("spine-store.test.worker-fault" . "error-before-report")
                           '("spine-store.test.worker-critical" . "false")
                           '("application.worker.restart-max" . "1"))))
         (is eq :running (start-application! application))
         (true (fk-wait-until
                (lambda ()
                  (eq :terminal
                      (konbini.lib.lifecycle:worker-observation-state
                       (first (konbini.service.spine-store:spine-store-worker-observations
                               (spine-service application "spine-store")))))))
               "the noncritical worker did not reach its terminal condition")
         (is eq :running (application-state application))
         (is eq :stopped (stop-application! application))
         (is equal '() (final-report-failures (application-final-report application)))
         (is = 0 (application-exit-status application)))))))

(define-test spine-a-worker-that-outlives-the-stop-keeps-its-handle-and-fails-the-exit
  ;; SVC-16: the stop waits to the deadline, interrupts nothing, and the
  ;; exit status is nonzero.
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db")))
       (spine-migrate! path)
       (let ((application (spine-application
                           path '("spine-store.test.worker-fault" . "stall-ignoring-cancel")
                           '("application.shutdown.request-drain-ms" . "0")
                           '("application.shutdown.grace-ms" . "1000"))))
         (is eq :running (start-application! application))
         (let ((store (spine-service application "spine-store")))
           (unwind-protect
                (progn
                  (is eq :stopped (stop-application! application))
                  (true (member '("application" . "shutdown_deadline_exceeded")
                                (final-report-failures (application-final-report application))
                                :test #'equal))
                  (false (final-report-complete? (application-final-report application)))
                  ;; The stop waited for the worker to the shutdown deadline,
                  ;; so nothing of the store was released (MD-LIF-33).
                  (true (member :worker
                                (cdr (assoc "spine-store"
                                            (final-report-unreleased
                                             (application-final-report application))
                                            :test #'string=))))
                  (is = 1 (application-exit-status application)))
             (konbini.service.spine-store:release-stuck-worker! store))
           (true (fk-wait-until
                  (lambda ()
                    (notany #'konbini.lib.lifecycle:worker-observation-thread-alive?
                            (konbini.service.spine-store:spine-store-worker-observations
                             store)))))
           (%spine-close-left-handles! store path)))))))

;;; A request that holds a pool connection across a shutdown (Phase 1 plan,
;;; WP10; ADR 0007, "Request admission and bounded shutdown": "an in-flight
;;; request's pool connection is never forcibly closed beneath that request").

(defun spine-hold-request-thread (application)
  "A thread that makes the store's holding request; its value is the response."
  (dp-request-thread application :get "/api/v1/spine-store/hold-connection"))

(define-test spine-a-request-holding-a-pool-connection-finishes-during-the-drain
  (call-with-spine-directory
   (lambda (directory)
     (let* ((path (concatenate 'string directory "app.db"))
            (application (progn (spine-migrate! path) (spine-application path))))
       (is eq :running (start-application! application))
       (let* ((store (spine-service application "spine-store"))
              (pool (konbini.service.spine-store:spine-store-pool store))
              (request (spine-hold-request-thread application))
              (stopper nil))
         (unwind-protect
              (progn
                (true (dp-wait-until
                       (lambda ()
                         (= 1 (konbini.service.spine-store:spine-store-held-connections store)))))
                (setf stopper (dp-stop-thread application))
                (true (dp-wait-until (lambda () (eq :draining (application-state application)))))
                ;; The shutdown waits for the request: nothing of the store is released
                (sleep 0.2)
                (is eq :draining (application-state application))
                (is = 1 (application-in-flight application))
                (false (konbini.lib.sqlite:pool-closed? pool))
                (is eq pool (konbini.service.spine-store:spine-store-pool store))
                (is = 503 (first (handle-request! application :get
                                                  "/api/v1/spine-store/hold-connection")))
                ;; The request finishes on its connection, then the pool goes
                (konbini.service.spine-store:release-held-connections! store)
                (is equal '(200 (:content-type "text/plain") "0")
                    (dp-without-id (sb-thread:join-thread request :default :timeout :timeout 10)))
                (is eq :stopped (sb-thread:join-thread stopper :default :timeout :timeout 30))
                (true (konbini.lib.sqlite:pool-closed? pool))
                (is = 0 (application-in-flight application))
                (is = 0 (application-exit-status application))
                (true (final-report-complete? (application-final-report application)))
                (is equal '() (final-report-unreleased (application-final-report application))))
           (konbini.service.spine-store:release-held-connections! store)
           (when stopper (sb-thread:join-thread stopper :default nil :timeout 30))))))))

(define-test spine-a-request-holding-a-pool-connection-past-the-deadline-keeps-it
  ;; The shortest grace the configuration allows, and no drain budget: about
  ;; one second of real time.
  (call-with-spine-directory
   (lambda (directory)
     (let* ((path (concatenate 'string directory "app.db"))
            (application (progn (spine-migrate! path)
                                (spine-application
                                 path
                                 '("application.shutdown.grace-ms" . "1000")
                                 '("application.shutdown.request-drain-ms" . "0")))))
       (is eq :running (start-application! application))
       (let* ((store (spine-service application "spine-store"))
              (pool (konbini.service.spine-store:spine-store-pool store))
              (request (spine-hold-request-thread application)))
         (unwind-protect
              (progn
                (true (dp-wait-until
                       (lambda ()
                         (= 1 (konbini.service.spine-store:spine-store-held-connections store)))))
                (is eq :stopped (stop-application! application))
                (let* ((report (application-final-report application))
                       (unreleased (final-report-unreleased report)))
                  (false (final-report-complete? report))
                  (is = 1 (application-exit-status application))
                  (is equal '("application" :requests) (first unreleased))
                  (true (member :request-pool (cdr (assoc "spine-store" unreleased :test #'string=)))
                        "the report names the pool"))
                ;; Nothing was forced: the request still holds a live connection
                (true (sb-thread:thread-alive-p request))
                (is = 1 (application-in-flight application))
                (false (konbini.lib.sqlite:pool-closed? pool))
                ;; and it can still finish
                (konbini.service.spine-store:release-held-connections! store)
                (is equal '(200 (:content-type "text/plain") "0")
                    (dp-without-id (sb-thread:join-thread request :default :timeout :timeout 10)))
                (is = 0 (application-in-flight application)))
           (konbini.service.spine-store:release-held-connections! store)
           (sb-thread:join-thread request :default nil :timeout 10))
         ;; The application released nothing: the worker, the pool and the
         ;; probe are still there.
         (%spine-close-left-handles! store path))))))

;;;; Closing-package tests: a fresh start after a failed one (ADR 0007 AC 3),
;;;; a stalled uncancellable critical worker (ADR 0007 AC 7), and `serve`
;;;; refusing a corrupt or read-only database (ADR 0005).

(defun %spine-recording-application (path listens &rest pairs)
  "A fresh application of the spine profile on PATH whose listen function
adds one to the first element of the list LISTENS each time it is called."
  (make-application (konbini.app.spine:make-spine-profile)
                    (apply #'spine-configuration path pairs)
                    :listen-function (lambda (handler settings context)
                                       (declare (ignore handler settings context))
                                       (incf (first listens))
                                       (constantly t))))

(defun %spine-fresh-start-after-failure! (failing-pairs expected-failure)
  "Fail a start of the spine profile with FAILING-PAIRS, the (KEY . TEXT)
pairs of the failure, and expect the single failure EXPECTED-FAILURE, then
start a fresh application on the same database and directory."
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db"))
           (before (%spine-konbini-thread-set)))
       (spine-migrate! path)
       (let ((failed (apply #'spine-application path failing-pairs)))
         (is eq :stopped (start-application! failed))
         (is equal (list expected-failure)
             (final-report-failures (application-final-report failed)))
         (true (final-report-complete? (application-final-report failed)))
         (is = 1 (application-exit-status failed))
         (is eq :stopped (stop-application! failed) "a second stop is harmless")
         (false (konbini.service.spine-store:spine-store-pool
                 (spine-service failed "spine-store"))))
       ;; Nothing of the failed start outlives it.
       (true (fk-wait-until (lambda () (%spine-no-new-thread? before)))
             "a thread outlived the failed start")
       ;; A fresh application in the same image and on the same files.
       (let ((again (spine-application path)))
         (is eq :running (start-application! again))
         (let ((store (spine-service again "spine-store")))
           (konbini.service.spine-store:add-note! store "after a failed start")
           (is = 1 (konbini.service.spine-store:count-notes store)))
         (is equal '(200 (:content-type "text/plain") "pong")
             (dp-without-id (handle-request! again :get "/api/v1/spine-echo/ping")))
         (is eq :stopped (stop-application! again))
         (is = 0 (application-exit-status again))
         (is equal '() (final-report-failures (application-final-report again)))
         (true (final-report-complete? (application-final-report again))))
       (true (fk-wait-until (lambda () (%spine-no-new-thread? before)))
             "a thread outlived the final stop")))))

(define-test spine-a-fresh-application-starts-after-a-late-step-failure
  ;; ADR 0007 AC 3. The health fault fails the initial readiness report: the
  ;; pool, the readiness probe and the worker all exist by then.
  (%spine-fresh-start-after-failure! '(("spine-store.test.fail-step" . "health"))
                                     '("spine-store" . "not_ready")))

(define-test spine-a-fresh-application-starts-after-a-start-step-failure
  (%spine-fresh-start-after-failure! '(("spine-store.test.fail-step" . "start"))
                                     '("spine-store" . "start_failed")))

(define-test spine-a-fresh-application-starts-after-a-worker-fails-before-its-report
  (%spine-fresh-start-after-failure!
   '(("spine-store.test.worker-fault" . "error-before-report"))
   '("spine-store" . "start_failed")))

(define-test spine-a-stalled-uncancellable-critical-worker-ends-the-application
  ;; ADR 0007 AC 7, through the real store and the real coordinator, in real
  ;; time: the worker stalls after its report (2 s threshold), the
  ;; cancellation is ignored (cancel wait 1 s), the terminal condition is
  ;; APP-10, and no replacement generation starts beside the stuck thread.
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db")))
       (spine-migrate! path)
       (let ((application (spine-application
                           path '("spine-store.test.worker-fault" . "stall-ignoring-cancel")
                           ;; Armed once the application runs: a stall that
                           ;; began before a slow start's readiness report
                           ;; would fail the start instead.
                           '("spine-store.test.worker-fault-armed" . "false")
                           '("application.worker.restart-max" . "1")
                           '("application.worker.cancel-wait-ms" . "1000")
                           '("application.shutdown.request-drain-ms" . "0")
                           '("application.shutdown.grace-ms" . "1000"))))
         (is eq :running (start-application! application))
         (let ((store (spine-service application "spine-store")))
           (konbini.service.spine-store:arm-worker-fault! store)
           (unwind-protect
                (progn
                  (true (fk-wait-until (lambda () (eq :draining (application-state application))))
                        "the stalled worker did not begin the shutdown")
                  (let ((observation (first (konbini.service.spine-store:spine-store-worker-observations
                                             store))))
                    (is = 1 (konbini.lib.lifecycle:worker-observation-generation observation)
                        "a replacement generation started")
                    (true (konbini.lib.lifecycle:worker-observation-thread-alive? observation)))
                  (is eq :stopped (stop-application! application))
                  (let ((observation (first (konbini.service.spine-store:spine-store-worker-observations
                                             store))))
                    (is = 1 (konbini.lib.lifecycle:worker-observation-generation observation))
                    (true (konbini.lib.lifecycle:worker-observation-thread-alive? observation)))
                  (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-11" "APP-15")
                      (application-rows application))
                  (is equal '(("spine-store" . "worker_restart_budget_exhausted")
                              ("application" . "shutdown_deadline_exceeded"))
                      (final-report-failures (application-final-report application)))
                  (false (final-report-complete? (application-final-report application)))
                  ;; The live thread keeps its handles: nothing was released
                  ;; beneath it.
                  (true (member :worker
                                (cdr (assoc "spine-store"
                                            (final-report-unreleased
                                             (application-final-report application))
                                            :test #'string=))))
                  (is = 1 (application-exit-status application)))
             (konbini.service.spine-store:release-stuck-worker! store))
           (true (fk-wait-until
                  (lambda ()
                    (notany #'konbini.lib.lifecycle:worker-observation-thread-alive?
                            (konbini.service.spine-store:spine-store-worker-observations
                             store)))))
           (%spine-close-left-handles! store path)))))))

;;; serve refuses a corrupt or read-only database before any traffic (ADR
;;; 0005): nothing is bound, nothing is written, the exit status is nonzero.

(defun %spine-directory-listing (directory)
  "The sorted names of the files in DIRECTORY."
  (sort (mapcar #'file-namestring (uiop:directory-files directory)) #'string<))

(defun %spine-overwrite! (path offset bytes)
  "Write the octet vector BYTES into the file at PATH from OFFSET."
  (with-open-file (stream path :direction :io :if-exists :overwrite
                               :element-type '(unsigned-byte 8))
    (file-position stream offset)
    (write-sequence bytes stream)))

(defun %spine-garbage (count)
  "An octet vector of COUNT bytes that are no valid page of a database."
  (make-array count :element-type '(unsigned-byte 8) :initial-element #xA5))

(defun %spine-refused-start (damage! &key (restore! (constantly nil)) read-only-directory?)
  "Migrate a database, call DAMAGE! on its path, start the spine profile on
it and return (values APPLICATION LISTENS BYTES-BEFORE LISTING-BEFORE
BYTES-AFTER LISTING-AFTER). RESTORE! is called on the path afterwards so the
temporary directory can be removed."
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db"))
           (listens (list 0)))
       (spine-migrate! path)
       (funcall damage! path)
       (when read-only-directory?
         (uiop:run-program (list "chmod" "500" directory)))
       (let* ((before (alexandria:read-file-into-byte-vector path))
              (listing-before (%spine-directory-listing directory))
              (application (%spine-recording-application path listens)))
         (unwind-protect
              (progn
                (start-application! application)
                (unless (eq :stopped (application-state application))
                  (stop-application! application))
                (values application listens before listing-before
                        (alexandria:read-file-into-byte-vector path)
                        (%spine-directory-listing directory)))
           (uiop:run-program (list "chmod" "700" directory))
           (funcall restore! path)))))))

;; The start refuses at FAILURE, a (SERVICE . REASON) pair, and leaves the
;; database file as it was. Opening a connection on a write-ahead database may
;; leave the -wal and -shm files beside it: nothing else may appear or go.
(defun %spine-check-refused (damage! failure &rest keys)
  (multiple-value-bind (application listens before listing-before after listing-after)
      (apply #'%spine-refused-start damage! keys)
    (false (member "APP-04" (application-rows application) :test #'string=)
           "the application reached :running")
    (is = 0 (first listens) "a listener was bound")
    (is eq :stopped (application-state application))
    (is equal (list failure) (final-report-failures (application-final-report application)))
    (true (final-report-complete? (application-final-report application)))
    (is = 1 (application-exit-status application))
    (true (equalp before after) "the database file changed")
    (is equal listing-before
        (remove-if (lambda (name)
                     (and (not (member name listing-before :test #'string=))
                          (or (alexandria:ends-with-subseq "-wal" name)
                              (alexandria:ends-with-subseq "-shm" name))))
                   listing-after))))

(define-test spine-serve-refuses-a-database-with-a-destroyed-header-at-preflight
  (%spine-check-refused (lambda (path) (%spine-overwrite! path 0 (%spine-garbage 100)))
                        '("spine-store" . "preflight_failed")))

(define-test spine-serve-refuses-a-database-with-a-destroyed-history-page-at-preflight
  ;; Page 2 of the migrated store database; the history read cannot read it.
  (%spine-check-refused (lambda (path) (%spine-overwrite! path 4096 (%spine-garbage 4096)))
                        '("spine-store" . "preflight_failed")))

(define-test spine-serve-refuses-a-database-with-a-destroyed-history-index-page-before-routing
  ;; Page 3 is the index of the history table. The preflight's history read
  ;; does not use it; the readiness probe's ordered read does, so the refusal
  ;; is the start's first readiness report, before the listener. A damaged
  ;; page that no startup step reads is not refused: serve runs no integrity
  ;; check (failure ledger, MD-LIF-50).
  (%spine-check-refused (lambda (path) (%spine-overwrite! path 8192 (%spine-garbage 4096)))
                        '("spine-store" . "not_ready")))

(define-test spine-serve-refuses-a-read-only-database-file
  (%spine-check-refused (lambda (path) (uiop:run-program (list "chmod" "400" path)))
                        '("spine-store" . "preflight_failed")
                        :restore! (lambda (path) (uiop:run-program (list "chmod" "600" path)))))

(define-test spine-serve-refuses-a-database-in-a-read-only-directory
  (%spine-check-refused (lambda (path) (declare (ignore path)))
                        '("spine-store" . "preflight_failed")
                        :read-only-directory? t))

;;; The capabilities of the spine profile (Phase 2, WP11)

(defun spine-capabilities ()
  "The conses (CAPABILITY-SPEC . SERVICE-SPEC) of the spine profile."
  (mounted-capabilities (profile-services (konbini.app.spine:make-spine-profile))))

(define-test spine-the-profile-binds-the-two-test-capabilities-at-their-default-mounts
  "ADR 0003 AC 2 and AC 3, for the test capabilities: each capability is bound by
the profile, with a default mount of its own, and both are mounts of the version
root that the library accepts."
  (is equal '((:spine-store "/api/v1/spine-store" :spine-store)
              (:spine-echo "/api/v1/spine-echo" :spine-echo))
      (mapcar (lambda (entry)
                (list (capability-spec-id (car entry))
                      (capability-spec-default-mount (car entry))
                      (service-spec-id (cdr entry))))
              (spine-capabilities)))
  (dolist (entry (spine-capabilities))
    (is eq nil (konbini.lib.http:mount-fault (capability-spec-default-mount (car entry))))))

(define-test spine-the-default-mounts-and-manifests-compose-into-one-route-table
  (let* ((entries (spine-capabilities))
         (mounts (konbini.lib.http:validate-mounts
                  (mapcar (lambda (entry)
                            (cons (capability-spec-id (car entry))
                                  (capability-spec-default-mount (car entry))))
                          entries)))
         (manifests (mapcar (lambda (entry)
                              (cons (capability-spec-id (car entry))
                                    (konbini.lib.http:read-route-manifest
                                     (funcall (capability-spec-manifest (car entry))))))
                            entries))
         (table (konbini.lib.http:compose-route-table mounts manifests)))
    (is = 11 (length (konbini.lib.http:route-table-routes table)))
    (is equal '("/api/v1/spine-echo/collect" "/api/v1/spine-echo/exhaust"
                "/api/v1/spine-echo/exhaust-heap" "/api/v1/spine-echo/exhaust-heap-slowly"
                "/api/v1/spine-echo/hold" "/api/v1/spine-echo/ping"
                "/api/v1/spine-echo/private" "/api/v1/spine-echo/spawn-error"
                "/api/v1/spine-echo/submit" "/api/v1/spine-store/arm-worker-fault"
                "/api/v1/spine-store/hold-connection")
        (mapcar #'konbini.lib.http:route-path-template (konbini.lib.http:route-table-routes table)))
    (dolist (route (konbini.lib.http:route-table-routes table))
      (let ((operation (konbini.lib.http:route-operation route)))
        (is eq (if (string= "spine-echo.private" (konbini.lib.http:operation-id operation))
                   :required
                   :none)
            (konbini.lib.http:operation-authentication operation))))))

(define-test spine-a-disabled-echo-has-no-routes-and-its-mount-key-is-refused
  "ADR 0003, EV 8, on the real profile: a disabled capability answers the
ordinary 404, and ADR 0009: it rejects its owned configuration."
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "store.db")))
       (spine-migrate! path)
       (let ((application (spine-application path '("application.service.spine-echo.enabled"
                                                    . "false"))))
         (is eq :running (start-application! application))
         (is equal '(404 "not_found")
             (dp-summary (handle-request! application :get "/api/v1/spine-echo/ping")))
         (is equal (dp-summary (handle-request! application :get "/api/v1/spine-echo/ping"))
             (dp-summary (handle-request! application :get "/api/v1/unknown/ping")))
         (stop-application! application))
       (fail (spine-configuration path '("application.service.spine-echo.enabled" . "false")
                                  '("application.capability.spine-echo.mount" . "/api/v1/e"))
             konbini.lib.config:invalid-configuration)))))

(define-test spine-a-mount-moves-the-spine-routes
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "store.db")))
       (spine-migrate! path)
       (let ((application (spine-application
                           path '("application.capability.spine-echo.mount" . "/api/v1/echoes"))))
         (is eq :running (start-application! application))
         (is equal "pong" (third (handle-request! application :get "/api/v1/echoes/ping")))
         (is = 404 (first (handle-request! application :get "/api/v1/spine-echo/ping")))
         (stop-application! application))))))

;;; The one fixture operation that requires authentication (Phase 2, WP14)

(defun spine-post-private (application &rest headers)
  "POST a JSON body to /private of the echo, with HEADERS besides."
  (let ((chunks (list (sb-ext:string-to-octets "{}" :external-format :utf-8))))
    (handle-request! application :post "/api/v1/spine-echo/private"
                     :headers (append '(("content-type" . "application/json")) headers)
                     :peer-address "127.0.0.1"
                     :read-chunk (lambda () (pop chunks)))))

(define-test spine-the-private-operation-is-401-in-the-built-profile-and-passes-a-fixture
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "store.db")))
       (spine-migrate! path)
       ;; as the build makes it: no authenticator is given
       (let ((application (spine-application path)))
         (is eq :running (start-application! application))
         (let ((response (spine-post-private application
                                             (cons "authorization"
                                                   (st-bearer +fixture-subject-id+)))))
           (is equal '(401 "unauthorized") (dp-summary response))
           (is equal "Bearer" (dp-header response :www-authenticate)))
         (stop-application! application))
       (let ((application
               (make-application (konbini.app.spine:make-spine-profile)
                                 (spine-configuration path)
                                 :listen-function (dp-null-listen-function)
                                 :authenticator #'st-authenticate)))
         (is eq :running (start-application! application))
         (let ((response (spine-post-private application
                                             (cons "authorization"
                                                   (st-bearer +fixture-subject-id+)))))
           (is = 200 (first response))
           (is equal "private" (third response))
           (is eq nil (dp-header response :www-authenticate)))
         (is = 401 (first (spine-post-private application)))
         (stop-application! application))))))

(define-test spine-a-cancelled-hold-is-the-503-problem-service-unavailable
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "store.db")))
       (spine-migrate! path)
       (let ((application (spine-application path '("spine-echo.test.hold-ms" . "5000"))))
         (is eq :running (start-application! application))
         (setf (konbini.app::application-runtime-requests-cancelled? application) t)
         (let ((response (handle-request! application :get "/api/v1/spine-echo/hold"
                                          :peer-address "127.0.0.1")))
           (is equal '(503 "service_unavailable") (dp-summary response))
           (is equal "application/problem+json" (dp-header response :content-type)))
         (stop-application! application))))))

(defun spine-document (path &rest pairs)
  "The document the spine profile with PAIRS set serves, started on PATH."
  (let ((application (apply #'spine-application path pairs)))
    (is eq :running (start-application! application))
    (prog1 (oa-document (oa-ask application))
      (stop-application! application))))

(defun spine-document-names (document)
  "The paths, the tag names and the schema names of DOCUMENT, as one list."
  (append (mapcar #'car (konbini.lib.json:json-object-members (oa-at document "paths")))
          (map 'list (lambda (tag) (oa-at tag "name")) (oa-at document "tags"))
          (mapcar #'car (konbini.lib.json:json-object-members
                         (oa-at document "components" "schemas")))))

(define-test the-spine-profile-composes-and-compares-with-the-echo-and-without-it
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db"))
           (echo '("spine-echo" "/api/v1/spine-echo/ping" "spine-echo.Pong")))
       (spine-migrate! path)
       (flet ((found (names)
                (remove-if-not (lambda (name) (member name names :test #'string=)) echo))
              (mentions-echo? (names)
                (some (lambda (name) (search "spine-echo" name)) names)))
         (let ((with (spine-document-names (spine-document path)))
               (without (spine-document-names
                         (spine-document
                          path (cons (service-enabled-key "spine-echo") "false")))))
           (is equal echo (found with))
           (false (mentions-echo? without))
           (true (member "spine-store" without :test #'string=))))))))
