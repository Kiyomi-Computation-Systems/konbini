;;;; The request-admission gate (ADR 0007, "Request admission and bounded
;;;; shutdown", "In-flight limit"). Shell code: a gate is mutable and locked.
;;;; One application owns one gate; no variable of this file holds a gate.
;;;;
;;;; The gate counts admitted /api requests only. The dispatcher never asks it
;;;; about GET /health or GET /health/ready: those are exempt and are never
;;;; counted (see dispatch.lisp).

(in-package #:konbini.app)

(defstruct (admission-gate (:constructor %make-admission-gate) (:copier nil)
                           (:conc-name %gate-) (:predicate admission-gate?))
  "A request-admission gate. Use the exported functions; the slots change
only under the gate's own mutex."
  (limit 1 :read-only t :type (integer 1))
  (mutex (sb-thread:make-mutex :name "admission gate") :read-only t)
  (queue (sb-thread:make-waitqueue :name "admission gate") :read-only t)
  (open? nil :type boolean)
  (in-flight 0 :type (integer 0)))

(defun make-admission-gate (limit)
  "A fresh gate that admits at most LIMIT requests at once, an integer of at
least 1 (application.request.max-in-flight); anything else is a TYPE-ERROR.
The gate is closed and counts no request. It has no side effect."
  (check-type limit (integer 1))
  (%make-admission-gate :limit limit))

(defun open-admission-gate! (gate)
  "Open GATE: from now on ADMIT-REQUEST! admits while the count is below the
limit. Opening an open gate changes nothing. Return no value. Safe from any
thread."
  (check-type gate admission-gate)
  (sb-thread:with-mutex ((%gate-mutex gate))
    (setf (%gate-open? gate) t))
  (values))

(defun close-admission-gate! (gate)
  "Close GATE: from now on ADMIT-REQUEST! refuses. A request already admitted
stays counted until it is released. Closing a closed gate changes nothing.
Return no value. Safe from any thread."
  (check-type gate admission-gate)
  (sb-thread:with-mutex ((%gate-mutex gate))
    (setf (%gate-open? gate) nil))
  (values))

(defun admission-gate-open? (gate)
  "True when GATE is open. Safe from any thread."
  (check-type gate admission-gate)
  (sb-thread:with-mutex ((%gate-mutex gate))
    (%gate-open? gate)))

(defun admission-in-flight (gate)
  "The number of requests GATE has admitted and not yet released. Safe from
any thread."
  (check-type gate admission-gate)
  (sb-thread:with-mutex ((%gate-mutex gate))
    (%gate-in-flight gate)))

(defun admit-request! (gate)
  "Admit one request through GATE: true, and the count goes up by one, when
the gate is open and the count is below the limit; NIL, and nothing changes,
when the gate is closed or the count already equals the limit. The look and
the count are one step, so more than LIMIT requests are never admitted at
once, whatever the number of threads that ask. Every true answer must be
followed by exactly one RELEASE-REQUEST!; CALL-WITH-ADMISSION does both. Safe
from any thread."
  (check-type gate admission-gate)
  (sb-thread:with-mutex ((%gate-mutex gate))
    (when (and (%gate-open? gate)
               (< (%gate-in-flight gate) (%gate-limit gate)))
      (incf (%gate-in-flight gate))
      t)))

(defun release-request! (gate)
  "Release one request that ADMIT-REQUEST! admitted through GATE: the count
goes down by one and every thread in WAIT-FOR-ADMITTED-REQUESTS! is woken.
Return no value. It works on a closed gate too. A release with the count at 0
signals ADMISSION-NOT-HELD and changes nothing: it is a defect of the caller.
Safe from any thread."
  (check-type gate admission-gate)
  (sb-thread:with-mutex ((%gate-mutex gate))
    (unless (plusp (%gate-in-flight gate))
      (error 'admission-not-held))
    (decf (%gate-in-flight gate))
    (sb-thread:condition-broadcast (%gate-queue gate)))
  (values))

(defun call-with-admission (gate admitted refused)
  "Ask GATE for one admission. When it admits, call ADMITTED, a function of no
arguments, and return its values; the request is released when ADMITTED
returns and also when it is left by any non-local exit (an ERROR, a THROW, a
condition that unwinds the thread): the release is in the cleanup of an
UNWIND-PROTECT, so the request is counted exactly \"from admission until its
response or unwind completes\" (ADR 0007). When it refuses, call REFUSED, a
function of no arguments, and return its values; nothing is counted and
ADMITTED is not called. Neither function is called while the gate's mutex is
held. It handles no condition."
  (check-type gate admission-gate)
  (check-type admitted function)
  (check-type refused function)
  (if (admit-request! gate)
      (unwind-protect (funcall admitted)
        (release-request! gate))
      (funcall refused)))

;;; CONDITION-WAIT with a timeout returns NIL WITHOUT the mutex when neither a
;;; wake-up nor the re-acquisition came in time, so WITH-MUTEX must not wrap
;;; it: the cleanup releases the mutex only if this thread holds it.
(defun %sleep-on-gate! (gate)
  "Sleep on GATE's wait queue for at most 20 ms, and only while the count is
above 0 (read under the mutex). Return no value."
  (let ((mutex (%gate-mutex gate)))
    (sb-thread:grab-mutex mutex)
    (unwind-protect
         (when (plusp (%gate-in-flight gate))
           (sb-thread:condition-wait (%gate-queue gate) mutex :timeout 0.02))
      (when (sb-thread:holding-mutex-p mutex)
        (sb-thread:release-mutex mutex))))
  (values))

(defun wait-for-admitted-requests! (gate clock deadline-ms)
  "Wait until GATE counts no request, or until CLOCK, a function of no
arguments that returns monotonic milliseconds, is at or past DEADLINE-MS, an
integer on that clock. True when the count reached 0; NIL when the deadline
came first, the count being read once more at the deadline. With the count
already 0 it returns true at once without reading the clock; with the
deadline already reached and a request counted it returns NIL at once.

It never waits on CLOCK itself: it sleeps on the gate's wait queue in real
time, for at most 20 ms at a stretch, and reads CLOCK again after each, so a
test's fake clock ends the wait as soon as the test moves it. It does not
close the gate and cancels nothing. Safe from any thread."
  (check-type gate admission-gate)
  (check-type clock function)
  (check-type deadline-ms integer)
  (flet ((idle? ()
           (sb-thread:with-mutex ((%gate-mutex gate))
             (zerop (%gate-in-flight gate)))))
    (nlet wait ()
      (cond ((idle?) t)
            ((>= (funcall clock) deadline-ms) (idle?))
            (t
             (%sleep-on-gate! gate)
             (wait))))))
