(in-package #:konbini.service.spine-store)

;;;; The typed conditions of the store fixture.

(define-condition spine-store-fault (error)
  ((step :initarg :step :reader spine-store-fault-step))
  (:report (lambda (condition stream)
             (format stream "The spine-store fixture was told to fail at ~A."
                     (spine-store-fault-step condition))))
  (:documentation "A failure a test asked for with the test.fail-step key. STEP
is the name of the operation that signalled it."))

(define-condition spine-store-not-started (error)
  ()
  (:report "The spine-store has no request pool: it is not started.")
  (:documentation "ADD-NOTE! or COUNT-NOTES on a store that is not started."))

(define-condition spine-store-draining (error)
  ()
  (:report "The spine-store is draining and admits no work.")
  (:documentation "ADD-NOTE! on a store after DRAIN-SERVICE!."))

(define-condition spine-store-history-not-current (error)
  ((state :initarg :state :reader spine-store-history-not-current-state))
  (:report (lambda (condition stream)
             (format stream "The migration history is ~(~A~), not current."
                     (spine-store-history-not-current-state condition))))
  (:documentation "Preflight found a database whose migration history is
readable but not current (ADR 0005: serve never migrates). STATE is the
state the sqlite library judged, :FRESH or :PENDING."))
