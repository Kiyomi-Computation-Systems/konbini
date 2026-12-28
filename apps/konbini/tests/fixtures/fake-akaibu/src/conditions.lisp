(in-package #:konbini.service.fake-akaibu)

(define-condition fake-akaibu-not-started (error)
  ()
  (:report "The service has no request pool: it is not started.")
  (:documentation "An operation on the items of a service that is not
started."))

(define-condition fake-akaibu-history-not-current (error)
  ((state :initarg :state :reader fake-akaibu-history-not-current-state))
  (:report (lambda (condition stream)
             (format stream "The migration history is ~(~A~), not current."
                     (fake-akaibu-history-not-current-state condition))))
  (:documentation "Preflight found a database whose migration history is
readable but not current (ADR 0005: serve never migrates)."))
