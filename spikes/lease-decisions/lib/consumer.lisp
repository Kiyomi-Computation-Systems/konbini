;;;; What a caller in callers/ supplies: one struct for its durable thing
;;;; (with the thing's current work item inside), methods on the generic
;;;; functions below, row examples, and misfits. CALLERS.org explains each.

(in-package #:lease-decisions)

;;; The protocol. Every event function returns three values: the new thing
;;; (the argument itself when nothing is written), an outcome keyword, and
;;; the ID of the transition-table row it applied, or NIL when none applies.

(defgeneric new-thing (kind id now)
  (:documentation "A fresh thing of KIND, a keyword, with work that is
waiting and due at NOW, attempt 0 and process-recoveries 0."))

(defgeneric thing-kind (thing))

(defgeneric thing-id (thing))

(defgeneric thing-lease (thing)
  (:documentation "The thing's current work item as the library's lease value
(the adapter of ADR 0018), or NIL when the thing has no work item now."))

(defgeneric thing-outcome (thing)
  (:documentation "NIL while the thing's work can still be worked on.
Otherwise :succeeded, :failed (ended by exhausted attempts or failures) or
:dropped (cancelled or discarded)."))

(defgeneric thing-charged (thing)
  (:documentation "The count this consumer charges failures to, as an
integer: the attempt count, or the service's failure count."))

(defgeneric claim-thing (thing policy now &key token generation others)
  (:documentation "The service's claim. OTHERS is every other thing on the
work tables the same worker claims from. Outcome :claimed, or the reason it
was not."))

(defgeneric step-thing (thing policy token now result)
  (:documentation "A step by the lease holder that presents TOKEN. RESULT is
:ok (the next checkpoint, or the completion when none is left), :retryable (a
retryable failure), or a keyword of the caller's own."))

(defgeneric recover-thing (thing policy now generation)
  (:documentation "The service's recovery step on this thing. Outcome
:not-leased or :not-expired when there is nothing to recover."))

(defgeneric release-thing (thing policy token now)
  (:documentation "The drain release by the holder of TOKEN."))

(defgeneric tend-thing (thing policy now)
  (:documentation "The service's own scheduling that is not a lease event,
for example making the next work item for a thing that is due again. Returns
the new thing only.")
  (:method (thing policy now) (declare (ignore policy now)) thing))

(defgeneric thing-next-due (thing)
  (:documentation "For a thing with no work item now: the time at which the
service's own scheduling will make one, or NIL. The simulator uses it only
to move its clock.")
  (:method (thing) (declare (ignore thing)) nil))

(defgeneric checkpoints (kind)
  (:documentation "The largest number of checkpoints one work item of KIND
passes before its completion.")
  (:method (kind) (declare (ignore kind)) 0))

(defgeneric lease-rows (kind)
  (:documentation "The IDs of the transition-table rows of KIND's model that
this caller implements, as a list of strings."))

;;; Row examples: one row of a transition table, run once, with the effects
;;; the table states checked on the result.

(defvar *examples* '()
  "Entries (kind id name thunk), newest first.")

(defun register-example! (kind id name thunk)
  (push (list kind id name thunk) *examples*))

(defmacro define-example (kind id name &body body)
  "An example of row ID of KIND's table. BODY returns true when the row's
stated effects hold. Use EXPECT inside BODY for a readable failure."
  `(register-example! ,kind ,id ,name (lambda () ,@body)))

(define-condition expectation-failed (error)
  ((what :initarg :what :reader expectation-failed-what))
  (:report (lambda (condition stream)
             (format stream "expected ~A" (expectation-failed-what condition)))))

(defmacro expect (form)
  `(or ,form (error 'expectation-failed :what ',form)))

;;; Misfits: where the caller could not be written on the functions as they
;;; are, or had to decide something about a lease by itself.

(defvar *misfits* '()
  "Entries (kind id class text), newest first.")

(defun register-misfit! (kind id class text)
  (check-type class (member :function-must-change :adr-0018-text
                            :decided-outside-library
                            :library-part-unused :model-text))
  (push (list kind id class text) *misfits*))

(defmacro define-misfit (kind id class text)
  "Record a misfit of KIND at row ID. CLASS is
:function-must-change      the row cannot be written unless lib/leases.lisp
                           changes; say what change;
:adr-0018-text             lib/leases.lisp fits the row, but only with
                           something ADR 0018's description of the library
                           does not have or states differently;
:decided-outside-library   the caller computes a lease field or a lease
                           decision itself that ADR 0018 gives to the library;
:library-part-unused       a library result the caller must discard or undo;
:model-text                the model's row and ADR 0007 disagree, or the row
                           cannot be read one way."
  `(register-misfit! ,kind ,id ,class ,text))
