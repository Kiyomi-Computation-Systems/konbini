(in-package #:konbini.service.koseki)

(define-condition koseki-history-not-current (error)
  ((state :initarg :state :reader koseki-history-not-current-state))
  (:report (lambda (condition stream)
             (format stream "The migration history is ~(~A~), not current."
                     (koseki-history-not-current-state condition))))
  (:documentation "Preflight found a database whose migration history is readable but not
current, and serve never migrates (ADR 0005). STATE is what konbini.lib.sqlite judged,
:FRESH or :PENDING."))
