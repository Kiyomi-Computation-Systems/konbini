(in-package #:konbini.lib.leases)

;;;; No condition holds or reports a token.

(define-condition lease-error (error) ()
  (:documentation "The parent of every condition of this library. Each is a fault
of the calling code or of a stored row, and never an outcome of an event."))

(define-condition invalid-lease (lease-error)
  ((member :initarg :member :reader invalid-lease-member
           :documentation "The slot that does not fit the state, as a keyword:
:TOKEN, :EXPIRES-AT-MS, :GENERATION or :ATTEMPT."))
  (:report (lambda (condition stream)
             (format stream "The ~(~A~) of a lease does not fit its state."
                     (invalid-lease-member condition))))
  (:documentation "The slots of a lease contradict its state: a leased item
without a token, an expiry, a generation or an attempt, or an item that is not
leased and has a token or an expiry."))

(define-condition invalid-argument (lease-error)
  ((name :initarg :name :reader invalid-argument-name
         :documentation "The argument that is wrong, as a keyword of its name, such
as :TOKEN, :NOW-MS or :LEASE-SECONDS."))
  (:report (lambda (condition stream)
             (format stream "The argument ~A of a lease function is invalid."
                     (invalid-argument-name condition))))
  (:documentation "An argument is absent, of the wrong type or outside its bounds.
It is no TYPE-ERROR because the report of one prints the value, and a caller that
swaps two arguments could have put a token there."))

(define-condition lease-mode-mismatch (lease-error)
  ((charging-mode :initarg :charging-mode :reader lease-mode-mismatch-charging-mode)
   (failure-count :initarg :failure-count :reader lease-mode-mismatch-failure-count))
  (:report (lambda (condition stream)
             (format stream "A policy that charges ~A met a lease with ~
~:[no failure count~;a failure count of ~:*~D~]."
                     (ecase (lease-mode-mismatch-charging-mode condition)
                       (:attempt "the attempt")
                       (:failures "failures"))
                     (lease-mode-mismatch-failure-count condition))))
  (:documentation "The failure count of a lease does not fit the charging mode of
the policy: it is missing under a policy that charges failures, or present under
one that charges the attempt. The attempt is never charged in its place."))
