(in-package #:konbini.service.fake-koseki)

(define-condition fake-koseki-not-started (error)
  ()
  (:report "The service has no request pool: it is not started.")
  (:documentation "A read of the accounts of a service that is not started."))

(define-condition fake-koseki-history-not-current (error)
  ((state :initarg :state :reader fake-koseki-history-not-current-state))
  (:report (lambda (condition stream)
             (format stream "The migration history is ~(~A~), not current."
                     (fake-koseki-history-not-current-state condition))))
  (:documentation "Preflight found a database whose migration history is
readable but not current (ADR 0005: serve never migrates)."))
