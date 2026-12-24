(in-package #:konbini.service.spine-store.tests)

;;;; The store's worker (ADR 0007, "Workers and supervision") through the
;;;; store's own protocol methods: real threads, a real database, and a
;;;; clock the test moves. The supervisor ticks by itself in real time and
;;;; reads that clock.

(defstruct (test-clock (:constructor make-test-clock ()))
  (lock (sb-thread:make-mutex :name "test clock") :read-only t)
  (now 0 :type integer))

(defun clock-function (clock)
  (lambda () (sb-thread:with-mutex ((test-clock-lock clock)) (test-clock-now clock))))

(defun advance-clock! (clock ms)
  (sb-thread:with-mutex ((test-clock-lock clock)) (incf (test-clock-now clock) ms)))

(defstruct (event-log (:constructor make-event-log ()))
  (lock (sb-thread:make-mutex :name "event log") :read-only t)
  (events '() :type list))

(defun log-function (log)
  (lambda (event name critical?)
    (sb-thread:with-mutex ((event-log-lock log))
      (push (list event name critical?) (event-log-events log)))))

(defun logged-events (log)
  (sb-thread:with-mutex ((event-log-lock log)) (reverse (event-log-events log))))

(defun eventually? (predicate)
  "True when PREDICATE becomes true within ten seconds."
  (serapeum:nlet wait ((tries 500))
    (cond ((funcall predicate) t)
          ((zerop tries) nil)
          (t (sleep 0.02) (wait (1- tries))))))

(defun fault-reached? (store)
  "True once the first generation of STORE's worker acts on its fault, within
ten seconds. A stall is measured from the worker's last heartbeat on the
test's clock, so the clock moves only after that heartbeat (FL-BND-03)."
  (eventually? (lambda ()
                 (= 1 (konbini.service.spine-store:spine-store-worker-faults-reached store)))))

(defun worker-store (path clock log &rest options)
  "A store on PATH whose worker reads CLOCK and reports to LOG."
  (make-spine-store :name "spine-store" :process-generation "generation-1"
                    :configuration (apply #'slice-for path options)
                    :clock (clock-function clock)
                    :worker-settings '(:restart-max 2 :restart-window-seconds 3600
                                       :cancel-wait-ms 5000)
                    :jitter (constantly 0)
                    :report-worker-event (log-function log)))

(defun the-worker (store)
  (first (spine-store-worker-observations store)))

(defun worker-state (store)
  (let ((observation (the-worker store)))
    (and observation (worker-observation-state observation))))

(defun worker-generation (store)
  (worker-observation-generation (the-worker store)))

(defun worker-thread-alive? (store)
  (worker-observation-thread-alive? (the-worker store)))

(defun konbini-worker-threads ()
  (count-if (lambda (thread) (search "konbini" (sb-thread:thread-name thread)))
            (sb-thread:list-all-threads)))

(defun tear-down! (store ledger &key (deadline-ms 1000000))
  "Drain, stop and release STORE as the coordinator does; the values of the
release."
  (drain-service! store)
  (stop-service! store (open-context :deadline-ms deadline-ms))
  (release-handles! ledger))

(define-test the-worker-starts-last-reads-through-its-own-connection-and-stops
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (clock (make-test-clock))
           (log (make-event-log))
           (store (worker-store path clock log))
           (ledger (make-handle-ledger))
           (threads (konbini-worker-threads)))
      (is equal '() (spine-store-worker-observations store))
      (start-service! store (open-context) ledger)
      (is equal '(:request-pool :readiness-probe :worker) (ledger-held-kinds ledger))
      (let ((observation (the-worker store)))
        (is equal "note-keeper" (worker-observation-name observation))
        (true (worker-observation-critical? observation))
        (is = 1 (worker-observation-generation observation))
        (true (member (worker-observation-state observation) '(:idle :running))
              "the start returned before the worker's initial report"))
      (true (health-ready? (service-health store)))
      (true (eventually? (lambda () (eql 0 (spine-store-worker-seen-count store)))))
      (add-note! store "seen by the worker")
      (true (eventually? (lambda () (eql 1 (spine-store-worker-seen-count store))))
            "the worker did not read the note through its own connection")
      ;; The worker's connection is one more than the pool's two and the probe.
      (true (> (descriptors-on path) 0))
      (is equal '(() () ()) (multiple-value-list (tear-down! store ledger)))
      (is equal '() (ledger-held-kinds ledger))
      (is = 0 (descriptors-on path) "a connection outlived the stop")
      (is = threads (konbini-worker-threads))
      (is equal '() (logged-events log) "a clean stop reported a worker event"))))

(define-test a-critical-worker-that-fails-before-its-report-fails-the-start
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (log (make-event-log))
           (store (worker-store path (make-test-clock) log
                                :worker-fault "error-before-report"))
           (ledger (make-handle-ledger))
           (threads (konbini-worker-threads)))
      (fail (start-service! store (open-context) ledger) 'worker-initial-report-failed)
      (is equal '(:request-pool :readiness-probe :worker) (ledger-held-kinds ledger))
      (is equal '(() () ()) (multiple-value-list (tear-down! store ledger)))
      (is = 0 (descriptors-on path))
      (is = threads (konbini-worker-threads)))))

(define-test a-noncritical-worker-that-fails-leaves-the-store-degraded-and-ready
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (log (make-event-log))
           (store (worker-store path (make-test-clock) log
                                :worker-fault "error-before-report" :worker-critical :false))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (true (eventually? (lambda () (logged-events log))))
      (is equal '(:worker-failure "note-keeper" nil) (first (logged-events log)))
      (let ((health (service-health store)))
        (true (health-ready? health))
        (true (konbini.lib.lifecycle:health-degraded? health)))
      (is equal '(() () ()) (multiple-value-list (tear-down! store ledger))))))

(define-test a-worker-that-fails-once-is-restarted-as-a-new-generation
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (clock (make-test-clock))
           (log (make-event-log))
           (store (worker-store path clock log :worker-fault "error-after-report"
                                               :worker-fault-generations 1))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (true (eventually? (lambda () (equal '((:worker-failure "note-keeper" t))
                                           (logged-events log)))))
      (false (health-ready? (service-health store)) "unready while the worker is down")
      ;; No restart before the backoff of one second on the store's clock.
      (sleep 0.5)
      (is = 1 (worker-generation store))
      (advance-clock! clock 1000)
      (true (eventually? (lambda () (and (= 2 (worker-generation store))
                                         (member (worker-state store) '(:idle :running))))))
      (true (health-ready? (service-health store)))
      (true (eventually? (lambda () (eql 0 (spine-store-worker-seen-count store)))))
      (is equal '((:worker-failure "note-keeper" t)) (logged-events log))
      (is equal '(() () ()) (multiple-value-list (tear-down! store ledger)))
      (is = 0 (descriptors-on path)))))

(define-test a-worker-that-always-fails-exhausts-its-budget
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (clock (make-test-clock))
           (log (make-event-log))
           (store (worker-store path clock log :worker-fault "exit"))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      ;; restart-max is 2: two restarts, then the third failure is terminal.
      (dotimes (restart 2)
        (true (eventually? (lambda () (= (1+ restart) (length (logged-events log))))))
        (advance-clock! clock 5000)
        (true (eventually? (lambda () (= (+ 2 restart) (worker-generation store))))))
      (true (eventually? (lambda () (equal '(:worker-terminal "note-keeper" t)
                                           (first (last (logged-events log)))))))
      (is eq :terminal (worker-state store))
      (is = 4 (length (logged-events log)) "three failures and one terminal condition")
      (advance-clock! clock 100000)
      (sleep 0.5)
      (is = 3 (worker-generation store) "a terminal worker was restarted")
      (is equal '(() () ()) (multiple-value-list (tear-down! store ledger))))))

(define-test a-stalled-worker-that-heeds-its-cancellation-is-restarted
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (clock (make-test-clock))
           (log (make-event-log))
           (store (worker-store path clock log :worker-fault "stall"
                                               :worker-fault-generations 1))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (true (fault-reached? store))
      ;; At the threshold of two seconds exactly it is not stalled.
      (advance-clock! clock 2000)
      (sleep 0.5)
      (is equal '() (logged-events log))
      (advance-clock! clock 1)
      (true (eventually? (lambda () (equal '((:worker-failure "note-keeper" t))
                                           (logged-events log)))))
      (true (eventually? (lambda () (not (worker-thread-alive? store))))
            "the stalled worker did not heed its cancellation")
      ;; The tick that finds the thread dead fixes the restart's due time, and
      ;; reports nothing; move the clock until the restart has happened.
      (true (eventually? (lambda ()
                           (or (= 2 (worker-generation store))
                               (progn (advance-clock! clock 250) nil)))))
      (true (eventually? (lambda () (and (= 2 (worker-generation store))
                                         (member (worker-state store) '(:idle :running))))))
      (is equal '((:worker-failure "note-keeper" t)) (logged-events log))
      (is equal '(() () ()) (multiple-value-list (tear-down! store ledger))))))

(define-test a-stalled-worker-that-outlasts-the-cancel-wait-is-terminal-and-stays-held
  ;; MD-LIF-32: no connection is closed beneath a live worker. The release
  ;; of the :WORKER handle refuses while the thread lives.
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (clock (make-test-clock))
           (log (make-event-log))
           (store (worker-store path clock log :worker-fault "stall-ignoring-cancel"))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (unwind-protect
           (progn
             (true (fault-reached? store))
             (advance-clock! clock 2001)
             (true (eventually? (lambda () (= 1 (length (logged-events log))))))
             (advance-clock! clock 4999)
             (sleep 0.5)
             (is = 1 (length (logged-events log)) "terminal before the cancel wait ended")
             (advance-clock! clock 1)
             (true (eventually? (lambda () (equal '((:worker-failure "note-keeper" t)
                                                    (:worker-terminal "note-keeper" t))
                                                  (logged-events log)))))
             (is = 1 (worker-generation store) "a replacement beside a live thread")
             (true (worker-thread-alive? store))
             ;; The stop's deadline has passed: it returns, and the handle is refused.
             (drain-service! store)
             (stop-service! store (open-context :deadline-ms 0))
             (is equal '(() () (:worker)) (multiple-value-list (release-handles! ledger)))
             (is equal '(:worker) (ledger-held-kinds ledger))
             (true (> (descriptors-on path) 0) "the live worker's connection was closed"))
        (release-stuck-worker! store))
      (true (eventually? (lambda () (not (worker-thread-alive? store)))))
      (is equal '(() () ()) (multiple-value-list (release-handles! ledger)))
      (is = 0 (descriptors-on path)))))

(define-test an-unarmed-fault-waits-working-until-it-is-armed
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (log (make-event-log))
           (store (worker-store path (make-test-clock) log
                                :worker-fault "exit" :worker-fault-armed :false))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (true (eventually? (lambda () (eql 0 (spine-store-worker-seen-count store)))))
      (sleep 0.3)
      (is equal '() (logged-events log))
      (true (health-ready? (service-health store)))
      (konbini.service.spine-store:arm-worker-fault! store)
      (true (eventually? (lambda () (equal '((:worker-failure "note-keeper" t))
                                           (logged-events log)))))
      (is equal '(() () ()) (multiple-value-list (tear-down! store ledger))))))

(define-test the-store-declares-its-workers-keys-and-threshold
  (is equal '(2) (konbini.service.spine-store:spine-store-stall-thresholds-seconds))
  (is equal '("spine-store.test.fail-step" "spine-store.test.hold-start-ms"
              "spine-store.test.hold-connection-ms"
              "spine-store.test.worker-fault" "spine-store.test.worker-fault-generations"
              "spine-store.test.worker-critical" "spine-store.test.worker-fault-armed"
              "spine-store.test.report-fault")
      (mapcar #'konbini.lib.config:declaration-key (spine-store-declarations "spine-store"))))

;;; Work package 11a: the heap choice and the report fault

(defun declaration-named (key)
  (find key (spine-store-declarations "spine-store")
        :key #'konbini.lib.config:declaration-key :test #'string=))

(define-test the-worker-fault-key-has-the-heap-choice-last
  ;; The heap fault ends the process, so it is declared here and not run.
  (is equal '(:enumeration "none" "error-before-report" "error-after-report" "exit"
              "stall" "stall-ignoring-cancel" "storage" "heap")
      (konbini.lib.config:declaration-type (declaration-named "spine-store.test.worker-fault"))))

(define-test the-report-fault-key-is-a-boolean-that-defaults-to-false
  (is eq :boolean (konbini.lib.config:declaration-type
                   (declaration-named "spine-store.test.report-fault")))
  (flet ((slice (&rest variables)
           (konbini.lib.config:config-slice
            (konbini.lib.config:assemble-configuration
             (spine-store-declarations "spine-store") :reader (lambda () variables))
            "spine-store")))
    (is eq :false (cdr (assoc "spine-store.test.report-fault" (slice) :test #'string=)))
    (is eq :true (cdr (assoc "spine-store.test.report-fault"
                             (slice '("KONBINI_SPINE_STORE_TEST_REPORT_FAULT" . "true"))
                             :test #'string=)))))

(define-test the-event-function-reports-to-the-application-unless-report-fault-is-true
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (log (make-event-log)))
      (flet ((event-function (report-fault)
               (konbini.service.spine-store:spine-store-worker-event-function
                (make-spine-store :name "spine-store" :process-generation "generation-1"
                                  :configuration (cons (cons "spine-store.test.report-fault"
                                                             report-fault)
                                                       (slice-for path))
                                  :report-worker-event (log-function log)))))
        (funcall (event-function :false) :worker-failure "note-keeper" t)
        (is equal '((:worker-failure "note-keeper" t)) (logged-events log))
        (handler-case (progn (funcall (event-function :true) :worker-failure "note-keeper" t)
                             (true nil "no fault was signalled"))
          (spine-store-fault (condition)
            (is equal "report" (spine-store-fault-step condition))))
        (is = 1 (length (logged-events log)))))))

(define-test a-slice-without-the-report-fault-key-means-false
  (with-temporary-directory (directory)
    (let ((log (make-event-log)))
      (funcall (konbini.service.spine-store:spine-store-worker-event-function
                (make-spine-store :name "spine-store" :process-generation "generation-1"
                                  :configuration (slice-for (migrated-database directory))
                                  :report-worker-event (log-function log)))
               :worker-failure "note-keeper" t)
      (is = 1 (length (logged-events log))))))

;;; After the review of 2026-12-22

(define-test a-release-right-after-a-failed-start-leaves-no-thread
  ;; The coordinator releases the ledger of a failed start before it drains.
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (clock (make-test-clock))
           (log (make-event-log))
           (store (worker-store path clock log :worker-fault "error-before-report"))
           (ledger (make-handle-ledger))
           (threads (konbini-worker-threads)))
      (fail (start-service! store (open-context) ledger) 'worker-initial-report-failed)
      (is equal '(() () ()) (multiple-value-list (release-handles! ledger)))
      (true (eventually? (lambda () (= threads (konbini-worker-threads))))
            "a supervisor or worker thread outlived the release")
      (advance-clock! clock 100000)
      (sleep 0.5)
      (is = threads (konbini-worker-threads) "a generation started after the release")
      (is = 0 (descriptors-on path)))))

(define-test an-idle-worker-on-a-moving-clock-is-never-stalled
  ;; ADR 0007 AC 36, first sentence: the worker's loop keeps its heartbeat.
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (clock (make-test-clock))
           (log (make-event-log))
           (store (worker-store path clock log))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      ;; Six seconds on the store's clock, three thresholds, in small steps.
      (dotimes (step 12)
        (advance-clock! clock 500)
        (sleep 0.2))
      (is equal '() (logged-events log))
      (is = 1 (worker-generation store))
      (is equal '(() () ()) (multiple-value-list (tear-down! store ledger))))))

(define-test a-faulted-drain-still-cancels-the-worker
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (store (worker-store path (make-test-clock) (make-event-log) :fail-step "drain"))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (fail (drain-service! store) 'spine-store-fault)
      (true (eventually? (lambda () (not (worker-thread-alive? store))))
            "the faulted drain left a worker nothing cancelled")
      (stop-service! store (open-context))
      (is equal '(() () ()) (multiple-value-list (release-handles! ledger))))))

(define-test a-faulted-stop-has-waited-for-the-worker
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (store (worker-store path (make-test-clock) (make-event-log) :fail-step "stop"))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (fail (stop-service! store (open-context)) 'spine-store-fault)
      (false (worker-thread-alive? store) "the stop signalled its fault before it waited")
      (is equal '(() () ()) (multiple-value-list (release-handles! ledger))))))
