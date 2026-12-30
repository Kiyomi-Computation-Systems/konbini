(in-package #:konbini.lib.deletion)

(define-condition deletion-error (error) ()
  (:documentation "The parent of every condition of this library. Each is a fault of the
calling code and not a state of the database."))

(define-condition deletion-value-invalid (deletion-error)
  ((member :initarg :member :reader deletion-value-invalid-member
           :documentation "The argument that is wrong, as a keyword: :CONNECTION, :SUBJECT,
:OPERATION, :DELETE-FUNCTION, :LIST-FUNCTION, or :DATA-SUBJECTS for what a LIST-FUNCTION answered."))
  (:report (lambda (condition stream)
             (format stream "The ~(~A~) of a deletion is invalid."
                     (deletion-value-invalid-member condition))))
  (:documentation "A value that this library cannot use. It is no TYPE-ERROR because the
report of one prints the value."))

(define-condition purge-transaction-required (deletion-error) ()
  (:report "A subject is purged inside a write transaction only.")
  (:documentation "A purge outside a write transaction, where the delete and the receipt
could commit apart (ADR 0012)."))
