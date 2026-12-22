(in-package #:konbini.service.spine-echo.tests)

(defun echo-named (&optional (name "spine-echo") (fail-step "none"))
  "An echo of NAME with FAIL-STEP."
  (make-spine-echo :name name :process-generation "generation-1"
                   :configuration (list (cons (concatenate 'string name ".test.fail-step")
                                              fail-step))))

(defun open-context ()
  "A context that neither aborts nor expires."
  (make-operation-context :deadline-ms 1000000 :clock (constantly 0)))

(defmacro signals-step ((step) form)
  "Assert that FORM signals SPINE-ECHO-FAULT for STEP."
  `(handler-case (progn ,form (true nil "no fault was signalled"))
     (spine-echo-fault (condition)
       (is equal ,step (spine-echo-fault-step condition)))))

(define-test the-service-defines-its-packages
  (true (find-package "KONBINI.SERVICE.SPINE-ECHO"))
  (true (find-package "KONBINI.SERVICE.SPINE-ECHO.HTTP")))

(define-test the-declaration-is-the-fixtures-own-key
  (let ((declarations (spine-echo-declarations "spine-echo")))
    (is equal '("spine-echo.test.fail-step")
        (mapcar #'konbini.lib.config:declaration-key declarations))
    (is equal "spine-echo" (konbini.lib.config:declaration-owner (first declarations)))))

(define-test construction-has-no-side-effect
  (let ((echo (echo-named)))
    (is equal "spine-echo" (spine-echo-name echo))
    (is equal "generation-1" (spine-echo-process-generation echo))
    (false (spine-echo-started? echo))))

(define-test start-records-one-handle-whose-release-clears-the-flag
  (let ((echo (echo-named)) (ledger (make-handle-ledger)))
    (is eq nil (multiple-value-list (preflight-service! echo (open-context))))
    (is eq nil (multiple-value-list (start-service! echo (open-context) ledger)))
    (is equal '(:echo-state) (ledger-held-kinds ledger))
    (true (spine-echo-started? echo))
    (let ((health (service-health echo)))
      (true (health-ready? health))
      (is eq nil (health-reasons health)))
    (is eq nil (multiple-value-list (drain-service! echo)))
    (is eq nil (multiple-value-list (stop-service! echo (open-context))))
    (multiple-value-bind (failed late) (release-handles! ledger)
      (is eq nil failed)
      (is eq nil late))
    (false (spine-echo-started? echo))
    (is equal '(:not-started) (health-reasons (service-health echo)))))

(define-test an-unstarted-echo-is-not-ready
  (let ((health (service-health (echo-named))))
    (false (health-ready? health))
    (is equal '(:not-started) (health-reasons health))))

(define-test the-preflight-fault-signals
  (signals-step ("preflight") (preflight-service! (echo-named "spine-echo" "preflight")
                                                  (open-context))))

(define-test the-start-fault-signals-and-records-nothing
  (let ((echo (echo-named "spine-echo" "start")) (ledger (make-handle-ledger)))
    (signals-step ("start") (start-service! echo (open-context) ledger))
    (is eq nil (ledger-held-kinds ledger))
    (false (spine-echo-started? echo))))

(define-test the-health-fault-answers-not-ready
  (let ((echo (echo-named "spine-echo" "health")) (ledger (make-handle-ledger)))
    (start-service! echo (open-context) ledger)
    (let ((health (service-health echo)))
      (false (health-ready? health))
      (is equal '(:fault) (health-reasons health)))
    (release-handles! ledger)))

(define-test the-drain-and-stop-faults-signal
  (signals-step ("drain") (drain-service! (echo-named "spine-echo" "drain")))
  (signals-step ("stop") (stop-service! (echo-named "spine-echo" "stop") (open-context))))

(define-test an-aborted-operation-signals-before-the-work
  (let ((echo (echo-named)) (ledger (make-handle-ledger))
        (context (make-operation-context :deadline-ms 1 :clock (constantly 0)
                                         :stop-requested? (constantly t))))
    (fail (preflight-service! echo context) 'operation-aborted)
    (fail (start-service! echo context ledger) 'operation-aborted)
    (is eq nil (ledger-held-kinds ledger))))

(define-test two-instances-are-independent
  (let ((a (echo-named "spine-echo")) (b (echo-named "spine-echo"))
        (ledger-a (make-handle-ledger)) (ledger-b (make-handle-ledger)))
    (start-service! a (open-context) ledger-a)
    (start-service! b (open-context) ledger-b)
    (release-handles! ledger-a)
    (false (spine-echo-started? a))
    (true (spine-echo-started? b))
    (true (health-ready? (service-health b)))
    (release-handles! ledger-b)))

(define-test construction-accepts-keywords-added-later-and-ignores-them
  (let ((plain (echo-named))
        (extra (make-spine-echo :name "spine-echo" :process-generation "generation-1"
                                :configuration (list (cons "spine-echo.test.fail-step" "none"))
                                :listener :later :another 2))
        (ledger (make-handle-ledger)))
    (is equal (spine-echo-name plain) (spine-echo-name extra))
    (is equal (spine-echo-process-generation plain) (spine-echo-process-generation extra))
    (false (spine-echo-started? extra))
    (start-service! extra (open-context) ledger)
    (true (health-ready? (service-health extra)))
    (is equal '(:echo-state) (ledger-held-kinds ledger))
    (release-handles! ledger)))
