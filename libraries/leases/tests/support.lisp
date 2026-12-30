(in-package #:konbini.lib.leases.tests)

;;;; Helpers shared by the test files.

(defparameter *now* 1800000000000
  "The instant at which an event of a test happens, in Unix milliseconds.")

(defun after (seconds &optional (from *now*))
  "The instant SECONDS after FROM."
  (+ from (* 1000 seconds)))

(defun policy-of (mode &rest overrides)
  "A policy that charges MODE: a lease of 300 seconds, limit 3, backoff 60 to 200
seconds, 2 free recoveries; but for OVERRIDES."
  (apply #'make-lease-policy
         (append overrides (list :charging-mode mode :lease-seconds 300 :limit 3
                                 :backoff-base-seconds 60 :backoff-cap-seconds 200
                                 :free-recovery-limit 2))))

(defun waiting-of (mode &rest overrides)
  "A lease that waits, due, under a policy that charges MODE, but for OVERRIDES."
  (apply #'make-lease
         (append overrides (list :state :waiting :attempt 0 :process-recoveries 0
                                 :failure-count (ecase mode (:attempt nil) (:failures 0))))))

(defun leased-of (mode &rest overrides)
  "A live lease under a policy that charges MODE, taken by the generation \"g1\"
with the token \"own\", that expires a second after *NOW*; but for OVERRIDES."
  (apply #'waiting-of mode
         (append overrides (list :state :leased :attempt 1 :token "own" :generation "g1"
                                 :expires-at-ms (after 1)))))

(defun fields (lease)
  "The slots of LEASE as a fresh property list."
  (list :state (lease-state lease) :attempt (lease-attempt lease) :token (lease-token lease)
        :expires-at-ms (lease-expires-at-ms lease) :generation (lease-generation lease)
        :process-recoveries (lease-process-recoveries lease)
        :failure-count (lease-failure-count lease) :next-due-ms (lease-next-due-ms lease)))

(defun with-fields (lease &rest changes)
  "The property list FIELDS gives for LEASE, with CHANGES in place."
  (let ((all (fields lease)))
    (mapcan (lambda (slot) (list slot (getf changes slot (getf all slot))))
            '(:state :attempt :token :expires-at-ms :generation :process-recoveries
              :failure-count :next-due-ms))))

(defun answer (function &rest arguments)
  "The outcome of FUNCTION and the fields of the lease it returns, as a list."
  (multiple-value-bind (outcome lease) (apply function arguments)
    (list outcome (fields lease))))

(defun unchanged? (outcome lease function &rest arguments)
  "True when FUNCTION answers OUTCOME and LEASE itself."
  (multiple-value-bind (answered after) (apply function arguments)
    (and (eq outcome answered) (eq lease after))))

(defun signalled (function &rest arguments)
  "The error that calling FUNCTION signals, or NIL."
  (handler-case (progn (apply function arguments) nil)
    (error (condition) condition)))

(defmacro both-modes ((mode) &body body)
  "BODY once with MODE bound to each charging mode."
  `(dolist (,mode '(:attempt :failures)) ,@body))
