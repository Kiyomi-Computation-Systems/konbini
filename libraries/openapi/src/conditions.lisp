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

;;; The triple stands here because the report below reads it.
(defstruct (route-triple (:constructor %make-route-triple (method template operation-id))
                         (:predicate route-triple?)
                         (:conc-name triple-)
                         (:copier nil))
  "(HTTP method, canonical path template, operationId)."
  (method "" :type string :read-only t)
  (template "" :type string :read-only t)
  (operation-id "" :type string :read-only t))

(define-condition comparison-failed (error)
  ((reason :initarg :reason :initform :unspecified :reader comparison-failed-reason
           :documentation "One of ADR 0008's three names: :DOCUMENTED-ROUTE-MISSING,
:UNDOCUMENTED-ROUTE and :OPERATION-CONTRACT-MISMATCH.")
   (triple :initarg :triple :initform nil :reader comparison-failed-triple
           :documentation "The ROUTE-TRIPLE at fault: the documented operation that
has no route, the route that has no operation, or, for a mismatch, the
route."))
  (:documentation "The routes and the documented operations are not the same
set (ADR 0008, \"Route manifest and coverage gate\"). It carries public
names only.")
  (:report (lambda (condition stream)
             (let ((triple (comparison-failed-triple condition)))
               (format stream "The routes and the document disagree (~(~A~))~@[: ~A ~A ~A~]."
                       (comparison-failed-reason condition)
                       (and triple (string-upcase (triple-method triple)))
                       (and triple (triple-template triple))
                       (and triple (triple-operation-id triple)))))))

(define-condition composition-failed (error)
  ((reason :initarg :reason :initform :unspecified :reader composition-failed-reason
           :documentation "A keyword that says which rule is broken; COMPOSE lists
them.")
   (capability :initarg :capability :initform nil :reader composition-failed-capability
               :documentation "The capability, a string, whose fragment is at fault, or
NIL when the fault is the base's or no one fragment's.")
   (pointer :initarg :pointer :initform "" :reader composition-failed-pointer
            :documentation "The JSON Pointer of the place: in the fragment when
CAPABILITY is given and the fault is found before the fragments are joined,
otherwise in the composed document.")
   (detail :initarg :detail :initform nil :reader composition-failed-detail
           :documentation "A public name that tells the fault apart, a string, or NIL:
the tag, the component key, the operation identifier, the status, the
reference."))
  (:documentation "The document cannot be composed (ADR 0008, \"Composition
and boot contract\"). It carries places and public names, and nothing else of
the values.")
  (:report (lambda (condition stream)
             (format stream "The document cannot be composed (~(~A~))~@[, capability ~A~] at ~S~@[: ~A~]."
                     (composition-failed-reason condition)
                     (composition-failed-capability condition)
                     (composition-failed-pointer condition)
                     (composition-failed-detail condition)))))

(define-condition embedded-document-unavailable (error)
  ((source :initarg :source :reader embedded-document-unavailable-source)
   (reason :initarg :reason :reader embedded-document-unavailable-reason))
  (:documentation "EMBEDDED-DOCUMENT could not read the JSON of a source
document while compiling. SOURCE is the source's name from the repository
root; REASON is :NO-ROOT, :NO-SOURCE, :NOT-GENERATED or :STALE.")
  (:report (lambda (condition stream)
             (format stream "The OpenAPI source ~A cannot be compiled in (~(~A~)): run `make ~
                             openapi-sources`, and name the source in the Makefile's ~
                             OPENAPI_SOURCES."
                     (embedded-document-unavailable-source condition)
                     (embedded-document-unavailable-reason condition)))))
