(in-package #:konbini.service.koseki)

;;;; An admitted attempt that is always settled (ADR 0014, "Counting at admission"). Shell.

(defun call-with-attempt (budget ticket function)
  "The values of FUNCTION, called with SETTLE, a function of one outcome of ATTEMPT-SETTLEMENT that
settles TICKET of BUDGET with it. However FUNCTION ends, by a value, a condition, a THROW or the end
of its thread, a ticket it has not settled is settled :REFUNDED. The first settlement stands: an
error after (SETTLE :FAILED) refunds nothing. So settle :FAILED as soon as the verification has
said no, and :SIGNED-IN only once the transaction has committed."
  (%require-unprinted budget 'attempt-budget)
  (%require-unprinted ticket 'attempt-ticket)
  ;; A settlement takes the ticket and then each budget's unit. An interrupt between them would
  ;; leave a unit held under a spent ticket, so none is let in, here or in the cleanup.
  (flet ((settle (outcome)
           (sb-sys:without-interrupts (settle-attempt! budget ticket outcome))))
    (sb-sys:without-interrupts
      (unwind-protect
           (sb-sys:with-local-interrupts
             (%require-unprinted function 'function)
             (funcall function #'settle))
        (settle :refunded)))))

(defmacro with-attempt ((settle budget ticket) &body body)
  "BODY in which (SETTLE OUTCOME), a local function, settles TICKET: see CALL-WITH-ATTEMPT."
  (alexandria:with-gensyms (function outcome)
    `(call-with-attempt ,budget ,ticket
                        (lambda (,function)
                          (flet ((,settle (,outcome) (funcall ,function ,outcome)))
                            (declare (ignorable #',settle))
                            ,@body)))))
