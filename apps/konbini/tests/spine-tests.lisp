(in-package #:konbini.app.tests)

;;;; The spine profile through the real coordinator, the real fixtures and
;;;; real databases (Phase 1 plan, WP7: "the store fixture on temporary
;;;; databases, and two instances side by side").

(defun call-with-spine-directory (function)
  "Call FUNCTION with the native namestring, ending in a slash, of a fresh
temporary directory, and remove it afterwards."
  (let ((directory (ensure-directories-exist
                    (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "konbini-spine-~36R-~36R/"
                                              (get-universal-time)
                                              (random (expt 36 8) (make-random-state t)))
                                      (uiop:temporary-directory))))))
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
  (assemble-profile-configuration
   (konbini.app.spine:make-spine-profile)
   :reader (let ((variables (mapcar (lambda (pair)
                                      (cons (konbini.lib.config:environment-name (car pair))
                                            (cdr pair)))
                                    (acons "spine-store.database.path" path pairs))))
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
               (assemble-profile-configuration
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

(defun spine-konbini-threads ()
  "The number of live threads the supervisors and workers of this image own."
  (count-if (lambda (thread) (search "konbini" (sb-thread:thread-name thread)))
            (sb-thread:list-all-threads)))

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
             (threads (spine-konbini-threads)))
         (is eq :stopped (start-application! application))
         ;; No supervisor or worker thread outlives the stopped application.
         (true (fk-wait-until (lambda () (= threads (spine-konbini-threads))))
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
                             store)))))))))))

;;; A request that holds a pool connection across a shutdown (Phase 1 plan,
;;; WP10; ADR 0007, "Request admission and bounded shutdown": "an in-flight
;;; request's pool connection is never forcibly closed beneath that request").

(defun spine-hold-request-thread (application)
  "A thread that makes the store's holding request; its value is the response."
  (dp-request-thread application :get "/api/spine-store/hold-connection"))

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
                                                  "/api/spine-store/hold-connection")))
                ;; The request finishes on its connection, then the pool goes
                (konbini.service.spine-store:release-held-connections! store)
                (is equal '(200 (:content-type "text/plain") "0")
                    (sb-thread:join-thread request :default :timeout :timeout 10))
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
                    (sb-thread:join-thread request :default :timeout :timeout 10))
                (is = 0 (application-in-flight application)))
           (konbini.service.spine-store:release-held-connections! store)
           (sb-thread:join-thread request :default nil :timeout 10)
           ;; The application released nothing; the test closes what it left.
           (konbini.lib.sqlite:close-pool! pool)))))))
