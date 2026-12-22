(in-package #:konbini.service.spine-store.tests)

;;;; The injected failures, the hold, drain and stop.

(defmacro signals-step ((step) form)
  "Assert that FORM signals SPINE-STORE-FAULT for STEP."
  `(handler-case (progn ,form (true nil "no fault was signalled"))
     (spine-store-fault (condition)
       (is equal ,step (spine-store-fault-step condition)))))

(defun started-with (directory fail-step)
  "A migrated database in DIRECTORY, a store on it with FAIL-STEP, and a ledger."
  (let ((path (migrated-database directory)))
    (values (store-at path :fail-step fail-step) (make-handle-ledger) path)))

(define-test the-preflight-fault-leaves-no-connection
  (with-temporary-directory (directory)
    (multiple-value-bind (store ledger path) (started-with directory "preflight")
      (signals-step ("preflight") (preflight-service! store (open-context)))
      (is = 0 (descriptors-on path))
      (is eq nil (ledger-held-kinds ledger)))))

(define-test the-start-fault-leaves-the-pool-recorded
  (with-temporary-directory (directory)
    (multiple-value-bind (store ledger path) (started-with directory "start")
      (signals-step ("start") (start-service! store (open-context) ledger))
      (is equal '(:request-pool) (ledger-held-kinds ledger))
      (let ((pool (spine-store-pool store)))
        (true pool)
        (release-handles! ledger)
        (true (pool-closed? pool))
        (is eq nil (spine-store-pool store))
        (is = 0 (descriptors-on path))))))

(define-test the-health-fault-answers-not-ready-and-signals-nothing
  (with-temporary-directory (directory)
    (multiple-value-bind (store ledger) (started-with directory "health")
      (start-service! store (open-context) ledger)
      (let ((health (service-health store)))
        (false (health-ready? health))
        (is equal '(:fault) (health-reasons health)))
      (settle! store)
      (release-handles! ledger))))

(define-test the-drain-fault-signals
  (with-temporary-directory (directory)
    (multiple-value-bind (store ledger) (started-with directory "drain")
      (start-service! store (open-context) ledger)
      (signals-step ("drain") (drain-service! store))
      (settle! store)
      (release-handles! ledger))))

(define-test the-stop-fault-signals-and-an-unfaulted-stop-is-harmless
  (with-temporary-directory (directory)
    (multiple-value-bind (store) (started-with directory "stop")
      (signals-step ("stop") (stop-service! store (open-context))))
    (let ((store (store-at (path-in directory "never.db"))))
      (is eq nil (multiple-value-list (stop-service! store (open-context))))
      (is eq nil (spine-store-pool store)))))

(define-test the-release-fault-fails-the-pool-after-closing-it
  (with-temporary-directory (directory)
    (multiple-value-bind (store ledger path) (started-with directory "release")
      (start-service! store (open-context) ledger)
      (settle! store)
      (let ((pool (spine-store-pool store)))
        (multiple-value-bind (failed late) (release-handles! ledger)
          (is equal '(:request-pool) failed)
          (is eq nil late))
        (true (pool-closed? pool))
        (is eq nil (spine-store-pool store))
        (is eq nil (ledger-held-kinds ledger))
        (is = 0 (descriptors-on path))))))

(define-test the-hold-ends-at-an-abort
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (store (store-at path :hold-start-ms 5000))
           (ledger (make-handle-ledger))
           (begun (get-internal-real-time))
           (context (open-context
                     :stop-requested? (lambda ()
                                        (> (- (get-internal-real-time) begun)
                                           (* 0.1 internal-time-units-per-second))))))
      (fail (start-service! store context ledger) 'operation-aborted)
      (true (< (- (get-internal-real-time) begun) internal-time-units-per-second))
      (is equal '(:request-pool) (ledger-held-kinds ledger))
      (release-handles! ledger))))

(define-test the-hold-ends-at-the-deadline
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (store (store-at path :hold-start-ms 5000))
           (ledger (make-handle-ledger))
           (reads 0)
           (clock (lambda () (if (< (incf reads) 2) 0 1000)))
           (begun (get-internal-real-time)))
      (fail (start-service! store (open-context :clock clock :deadline-ms 500) ledger)
          'operation-deadline-exceeded)
      (true (< (- (get-internal-real-time) begun) internal-time-units-per-second))
      (is equal '(:request-pool) (ledger-held-kinds ledger))
      (release-handles! ledger))))

(define-test a-short-hold-completes-the-start
  (with-temporary-directory (directory)
    (let ((store (store-at (migrated-database directory) :hold-start-ms 30))
          (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (is equal '(:request-pool :readiness-probe :worker) (ledger-held-kinds ledger))
      (settle! store)
      (release-handles! ledger))))

(define-test drain-closes-admission
  (with-temporary-directory (directory)
    (let ((store (store-at (migrated-database directory)))
          (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (add-note! store "before")
      (is eq nil (multiple-value-list (drain-service! store)))
      (fail (add-note! store "after") 'spine-store-draining)
      (is = 1 (count-notes store))
      (settle! store)
      (release-handles! ledger))))
