(in-package #:konbini.lib.openapi)

;;;; The conditions of this library.

(define-condition document-invalid (error)
  ((reason :initarg :reason :initform :unspecified :reader document-invalid-reason
           :documentation "A keyword that says which rule is broken.")
   (pointer :initarg :pointer :initform "" :reader document-invalid-pointer
            :documentation "The JSON Pointer (RFC 6901) of the place in the document; the
empty string is the root.")
   (detail :initarg :detail :initform nil :reader document-invalid-detail
           :documentation "For :BAD-PATH, what is wrong with the path; otherwise NIL."))
  (:documentation "A document breaks a rule of ADR 0008. It carries the place
and the rule, and nothing of the values.")
  (:report (lambda (condition stream)
             (format stream "The document is refused at ~S (~(~A~)~@[, ~(~A~)~])."
                     (document-invalid-pointer condition)
                     (document-invalid-reason condition)
                     (document-invalid-detail condition)))))

(define-condition fragment-invalid (document-invalid)
  ()
  (:documentation "A capability fragment is refused by CHECK-FRAGMENT."))

(define-condition base-invalid (document-invalid)
  ()
  (:documentation "The application base document is refused by CHECK-BASE."))

(define-condition canonical-unwritable (error)
  ((reason :initarg :reason :initform :unspecified :reader canonical-unwritable-reason
           :documentation "One of :NOT-A-TRANSPORT-VALUE and :NUMBER-OUT-OF-RANGE."))
  (:documentation "A value has no canonical form. It carries the reason and
nothing of the value.")
  (:report (lambda (condition stream)
             (format stream "The value has no canonical form (~(~A~))."
                     (canonical-unwritable-reason condition)))))
