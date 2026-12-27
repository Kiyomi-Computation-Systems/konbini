(in-package #:konbini.lib.openapi)

;;;; The conditions of this library.

(define-condition document-invalid (error)
  ((reason :initarg :reason :initform :unspecified :reader document-invalid-reason
           :documentation "A keyword that says which rule is broken.")
   (pointer :initarg :pointer :initform "" :reader document-invalid-pointer
            :documentation "The JSON Pointer (RFC 6901) of the place in the document; the
empty string is the root.")
   (detail :initarg :detail :initform nil :reader document-invalid-detail
           :documentation "For :BAD-PATH, what is wrong with the path, a keyword; for
:STRUCTURE, the JSON Pointer, a string, of the keyword of the official schema
that refused the document; otherwise NIL."))
  (:documentation "A document breaks a rule of ADR 0008. It carries the place
and the rule, and nothing of the values.")
  (:report (lambda (condition stream)
             ;; A pointer is written as it is: its case is part of it.
             (let ((detail (document-invalid-detail condition)))
               (format stream "The document is refused at ~S (~(~A~)~@[, ~A~])."
                       (document-invalid-pointer condition)
                       (document-invalid-reason condition)
                       (if (and detail (symbolp detail))
                           (string-downcase detail)
                           detail))))))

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

(define-condition structure-invalid (document-invalid)
  ()
  (:documentation "A document is refused by CHECK-STRUCTURE: it does not hold
to the official OpenAPI schema. The reason is :STRUCTURE, the pointer is the
place in the document, and the detail is the JSON Pointer, a string, of the
keyword of the official schema that refused it."))

(define-condition schema-invalid (error)
  ((reason :initarg :reason :initform :unspecified :reader schema-invalid-reason
           :documentation "One of :NOT-A-SCHEMA, :UNKNOWN-KEYWORD, :BAD-KEYWORD-VALUE,
:BAD-REFERENCE, :MISSING-REFERENCE, :REFERENCE-LOOP, :TOO-DEEP, :BAD-PATTERN
and :UNKNOWN-FORMAT.")
   (pointer :initarg :pointer :initform "" :reader schema-invalid-pointer
            :documentation "The JSON Pointer (RFC 6901) of the schema, in the document
that holds it, at which the fault stands.")
   (keyword :initarg :keyword :initform nil :reader schema-invalid-keyword
            :documentation "The name of the keyword at fault, a string, or NIL when the
fault is not one keyword's."))
  (:documentation "A schema cannot be evaluated: it is outside the profile it
was read under. This is a fault of the schema, never of an instance. It
carries the place and the rule, and nothing of the values.")
  (:report (lambda (condition stream)
             (format stream "The schema at ~S cannot be evaluated (~(~A~)~@[, keyword ~A~])."
                     (schema-invalid-pointer condition)
                     (schema-invalid-reason condition)
                     (schema-invalid-keyword condition)))))
