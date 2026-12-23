(in-package #:konbini.lib.lifecycle.tests)

;;; The protocol's operations: the context, the deadline and the health.

(defun fake-clock (&optional (start 0))
  "Two values: a clock function, and a function that sets the time it reads."
  (let ((now start))
    (values (lambda () now)
            (lambda (time) (setf now time)))))

(defun context-at (time &key (deadline-ms 1000) (stop-requested? (constantly nil)))
  (make-operation-context :deadline-ms deadline-ms
                          :clock (fake-clock time)
                          :stop-requested? stop-requested?))

(defmacro condition-type-of (form)
  "The type of the condition FORM signals, or NIL when it returns."
  `(handler-case (progn ,form nil)
     (condition (condition) (type-of condition))))

(define-test the-context-keeps-what-it-was-given
  (let* ((clock (lambda () 5))
         (stop (lambda () t))
         (context (make-operation-context :deadline-ms 77 :clock clock
                                          :stop-requested? stop)))
    (is = 77 (operation-context-deadline-ms context))
    (is eq clock (operation-context-clock context))
    (is eq stop (operation-context-stop-requested? context))
    (false (funcall (operation-context-stop-requested?
                     (make-operation-context :deadline-ms 1 :clock clock))))))

(define-test the-context-rejects-wrong-types
  (let ((clock (lambda () 0)))
    (fail (make-operation-context :deadline-ms 1.5 :clock clock) type-error)
    (fail (make-operation-context :deadline-ms "1" :clock clock) type-error)
    (fail (make-operation-context :clock clock) type-error)
    (fail (make-operation-context :deadline-ms 1 :clock 'not-a-function) type-error)
    (fail (make-operation-context :deadline-ms 1) type-error)
    (fail (make-operation-context :deadline-ms 1 :clock clock :stop-requested? t)
          type-error)
    (fail (make-operation-context :deadline-ms 1 :clock clock :stop-requested? nil)
          type-error)))

(define-test remaining-time-is-the-deadline-less-the-clock
  (is = 1000 (operation-remaining-ms (context-at 0)))
  (is = 1 (operation-remaining-ms (context-at 999)))
  (is = 1010 (operation-remaining-ms (context-at -10))))

(define-test remaining-time-is-never-negative
  (is = 0 (operation-remaining-ms (context-at 1000)))
  (is = 0 (operation-remaining-ms (context-at 1001)))
  (is = 0 (operation-remaining-ms (context-at 999999))))

(define-test remaining-time-reads-the-clock-each-call
  (multiple-value-bind (clock set-time) (fake-clock 0)
    (let ((context (make-operation-context :deadline-ms 100 :clock clock)))
      (is = 100 (operation-remaining-ms context))
      (funcall set-time 40)
      (is = 60 (operation-remaining-ms context)))))

(define-test check-operation-deadline-boundary-is-at-or-past
  (is eq nil (condition-type-of (check-operation! (context-at 999))))
  (is eq 'operation-deadline-exceeded
      (condition-type-of (check-operation! (context-at 1000))))
  (is eq 'operation-deadline-exceeded
      (condition-type-of (check-operation! (context-at 1001)))))

(define-test check-operation-returns-no-value
  (is = 0 (length (multiple-value-list (check-operation! (context-at 0))))))

(define-test a-shutdown-request-aborts
  (is eq 'operation-aborted
      (condition-type-of
       (check-operation! (context-at 0 :stop-requested? (constantly t))))))

(define-test an-abort-with-the-deadline-is-an-abort
  (is eq 'operation-aborted
      (condition-type-of
       (check-operation! (context-at 1000 :stop-requested? (constantly t)))))
  (is eq 'operation-aborted
      (condition-type-of
       (check-operation! (context-at 5000 :stop-requested? (constantly t))))))

(define-test the-shutdown-request-is-read-on-each-check
  (let* ((stopped? nil)
         (context (context-at 0 :stop-requested? (lambda () stopped?))))
    (check-operation! context)
    (setf stopped? t)
    (fail (check-operation! context) operation-aborted)))

(define-test the-two-conditions-are-errors-and-distinct
  (true (subtypep 'operation-aborted 'error))
  (true (subtypep 'operation-deadline-exceeded 'error))
  (false (subtypep 'operation-aborted 'operation-deadline-exceeded))
  (false (subtypep 'operation-deadline-exceeded 'operation-aborted)))

(define-test a-ready-health
  (let ((health (make-health :ready? t)))
    (true (health-ready? health))
    (false (health-degraded? health))
    (is equal '() (health-reasons health))))

(define-test a-ready-and-degraded-health-says-why
  (let ((health (make-health :ready? t :degraded? t :reasons '(:cache-cold))))
    (true (health-ready? health))
    (true (health-degraded? health))
    (is equal '(:cache-cold) (health-reasons health))))

(define-test an-unready-health-says-why
  (let ((health (make-health :ready? nil :reasons '(:pool-saturated :worker-down))))
    (false (health-ready? health))
    (false (health-degraded? health))
    (is equal '(:pool-saturated :worker-down) (health-reasons health)))
  (let ((health (make-health :degraded? t :reasons '(:pool-saturated))))
    (false (health-ready? health))
    (true (health-degraded? health))))

(define-test an-unready-health-without-a-reason-is-a-type-error
  (fail (make-health) type-error)
  (fail (make-health :ready? nil :reasons '()) type-error)
  (fail (make-health :degraded? t) type-error))

(define-test a-ready-health-with-reasons-is-a-type-error
  (fail (make-health :ready? t :reasons '(:why)) type-error))

(define-test reasons-must-be-a-list-of-keywords
  (fail (make-health :ready? nil :reasons '("pool")) type-error)
  (fail (make-health :ready? nil :reasons '(:ok pool)) type-error)
  (fail (make-health :ready? nil :reasons :pool) type-error)
  (fail (make-health :ready? nil :reasons "pool") type-error)
  (fail (make-health :ready? nil :reasons '(:a . :b)) type-error)
  (fail (make-health :ready? t :reasons '(1)) type-error))

(define-test the-flags-must-be-booleans
  (fail (make-health :ready? 1) type-error)
  (fail (make-health :ready? t :degraded? :yes :reasons '(:x)) type-error))

(define-test the-reasons-list-is-a-copy
  (let* ((given (list :a :b))
         (health (make-health :ready? nil :reasons given)))
    (false (eq given (health-reasons health)))
    (setf (first given) :changed)
    (is equal '(:a :b) (health-reasons health))))

(defclass bare-service () ())

(define-test the-protocol-operations-have-no-default-method
  (let ((service (make-instance 'bare-service))
        (context (context-at 0))
        (ledger (make-handle-ledger)))
    (fail (preflight-service! service context) error)
    (fail (start-service! service context ledger) error)
    (fail (service-health service) error)
    (fail (drain-service! service) error)
    (fail (stop-service! service context) error)
    (fail (service-health 42) error)))

(defclass healthy-service () ())

(defmethod service-health ((service healthy-service) &optional context)
  (declare (ignore context))
  (make-health :ready? t))

(define-test a-method-is-reached-once-one-exists
  (true (health-ready? (service-health (make-instance 'healthy-service))))
  (fail (service-health (make-instance 'bare-service)) error))
