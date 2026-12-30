(in-package #:konbini.lib.idempotency)

;;;; No condition holds or reports a value: a subject, a path, a key and a
;;;; response are a person's.

(define-condition idempotency-error (error) ()
  (:documentation "The parent of every condition of this library. Each is a fault
of the calling code and not a state of the database."))

(define-condition idempotency-value-invalid (idempotency-error)
  ((member :initarg :member :reader idempotency-value-invalid-member
           :documentation "The argument that is wrong, as a keyword: :SUBJECT,
:METHOD, :PATH, :OPERATION, :KEY, :BODY, :QUERY, :VALIDATOR, :STATUS, :HEADERS,
:MEDIA-TYPE, or for a value that is not of the type :NAME (a RECORD-NAME), :REQUEST (a
KEYED-REQUEST), :RESPONSE (a STORED-RESPONSE) or :CONNECTION (a
KONBINI.LIB.SQLITE:CONNECTION)."))
  (:report (lambda (condition stream)
             (format stream "The ~(~A~) of an idempotency record is invalid."
                     (idempotency-value-invalid-member condition))))
  (:documentation "A value that a record cannot hold. It is no TYPE-ERROR because
the report of one prints the value."))

(define-condition write-transaction-required (idempotency-error) ()
  (:report "The idempotency records are written, and looked for again, inside a write transaction only.")
  (:documentation "A call outside a write transaction, which would commit apart
from the effects it belongs to (ADR 0003)."))

(define-condition record-already-stored (idempotency-error) ()
  (:report "The request has a stored response that is not expired.")
  (:documentation "STORE-RESPONSE! found a record that is not expired under the
same name: the operation did not call RECHECK-REQUEST in this transaction, or
went on after it found the record. The transaction must not commit."))
