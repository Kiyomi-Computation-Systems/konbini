(in-package #:konbini.lib.logging)

(define-condition invalid-event (error)
  ((reason :initarg :reason :reader invalid-event-reason
           :documentation "A keyword: :LEVEL, :CODE, :TIME, :FIELD-NAME,
:RESERVED-FIELD-NAME, :DUPLICATE-FIELD-NAME or :FIELDS."))
  (:report (lambda (condition stream)
             (format stream "The log event is not valid (~(~A~))."
                     (invalid-event-reason condition))))
  (:documentation "MAKE-EVENT, MAKE-SINK or LOG-EVENT! was given a level,
time, code or field list that the code of a caller wrote wrongly. The report names the reason only,
never a field's name or value."))
