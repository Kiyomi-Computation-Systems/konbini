(in-package #:konbini.service.spine-echo)

(define-condition spine-echo-fault (error)
  ((step :initarg :step :reader spine-echo-fault-step))
  (:report (lambda (condition stream)
             (format stream "The spine-echo fixture was told to fail at ~A."
                     (spine-echo-fault-step condition))))
  (:documentation "A failure a test asked for with the test.fail-step key. STEP
is the name of the operation that signalled it."))
