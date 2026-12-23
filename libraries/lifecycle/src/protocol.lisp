;;;; The imperative-shell protocol of ADR 0007, "Lifecycle protocol and
;;;; states": the operations a service implements and the context each
;;;; waiting operation receives. A service's methods do the work; the
;;;; application decides the order, applies the service table and owns the
;;;; release of recorded handles (see ledger.lisp).

(in-package #:konbini.lib.lifecycle)

(define-condition operation-deadline-exceeded (error)
  ()
  (:report "The deadline of a lifecycle operation has passed.")
  (:documentation "CHECK-OPERATION! found the deadline of its context passed.
A service lets it propagate; the application records SVC-07 with reason
deadline_exceeded."))

(define-condition operation-aborted (error)
  ()
  (:report "The shutdown request was observed during a lifecycle operation.")
  (:documentation "CHECK-OPERATION! found the shutdown request. A service
lets it propagate; the application records SVC-07 with reason
startup_aborted, which is an abort and not a failure."))

(defstruct (operation-context (:constructor %make-operation-context) (:copier nil))
  "What a waiting lifecycle operation receives: an absolute monotonic
deadline, the clock that deadline is read against, and the application's
shutdown request."
  (deadline-ms 0 :read-only t :type integer)
  (clock (constantly 0) :read-only t :type function)
  (stop-requested? (constantly nil) :read-only t :type function))

(defun make-operation-context (&key deadline-ms clock (stop-requested? (constantly nil)))
  "An OPERATION-CONTEXT. DEADLINE-MS is an absolute time on CLOCK, a function
of no arguments that returns monotonic milliseconds as an integer.
STOP-REQUESTED? is a function of no arguments that is true once the
application's shutdown was requested; it must be safe to call from any
thread. A DEADLINE-MS that is not an integer or a CLOCK or STOP-REQUESTED?
that is not a function is a TYPE-ERROR."
  (check-type deadline-ms integer)
  (check-type clock function)
  (check-type stop-requested? function)
  (%make-operation-context :deadline-ms deadline-ms :clock clock
                           :stop-requested? stop-requested?))

(defun operation-remaining-ms (context)
  "The milliseconds left before CONTEXT's deadline, 0 when it has passed:
the bound a service gives to a wait it makes inside an operation."
  (max 0 (- (operation-context-deadline-ms context)
            (funcall (operation-context-clock context)))))

(defun check-operation! (context)
  "Signal OPERATION-ABORTED when CONTEXT's shutdown request is set, else
OPERATION-DEADLINE-EXCEEDED when its deadline has been reached (the clock is
at or past it), else return no value. The shutdown request is looked at
first, so an abort that arrives with the deadline is an abort. A service
calls it between the acquisitions of START-SERVICE! and between the checks
of PREFLIGHT-SERVICE!."
  (cond ((funcall (operation-context-stop-requested? context))
         (error 'operation-aborted))
        ((>= (funcall (operation-context-clock context))
             (operation-context-deadline-ms context))
         (error 'operation-deadline-exceeded))
        (t (values))))

(defstruct (health (:constructor %make-health) (:copier nil))
  "A service's health observation (ADR 0007, SERVICE-HEALTH): READY? says
whether every readiness-critical component of the service is ready;
DEGRADED? that a noncritical component is not; REASONS is a list of
keywords, safe to print, that say why not, empty when ready and not
degraded."
  (ready? nil :read-only t :type boolean)
  (degraded? nil :read-only t :type boolean)
  (reasons '() :read-only t :type list))

(defun make-health (&key ready? degraded? (reasons '()))
  "A HEALTH. REASONS must be a list of keywords, else TYPE-ERROR; the list is
copied. A health that is READY? and not DEGRADED? with reasons, or one that
is not READY? without a reason, is a TYPE-ERROR too: an observation says why."
  (check-type ready? boolean)
  (check-type degraded? boolean)
  (unless (and (alexandria:proper-list-p reasons) (every #'keywordp reasons))
    (error 'type-error :datum reasons :expected-type '(proper-list keyword)))
  (when (and ready? (not degraded?) reasons)
    (error 'type-error :datum reasons :expected-type 'null))
  (when (and (not ready?) (null reasons))
    (error 'type-error :datum reasons :expected-type '(cons keyword list)))
  (%make-health :ready? ready? :degraded? degraded? :reasons (copy-list reasons)))

(defgeneric preflight-service! (service context)
  (:documentation "The bounded, non-mutating boot checks of SERVICE, a value
its constructor returned (ADR 0007, PREFLIGHT-SERVICE and SVC-02): target
database availability and current migration history under ADR 0005, required
local dependencies, the service's own configuration invariants. It returns
no value when every check passed. It signals an ERROR when one did not, and
OPERATION-ABORTED or OPERATION-DEADLINE-EXCEEDED from CHECK-OPERATION!. It
closes any bootstrap resource it opened before it returns or signals, and
leaves no pool, worker, client or listener. It never migrates. There is no
default method."))

(defgeneric start-service! (service context ledger)
  (:documentation "Acquire the runtime resources of SERVICE in the order of
SVC-04: the request pool, then clients and caches, then workers. Right after
each acquisition, and before the next begins, it records the handle on
LEDGER with RECORD-HANDLE!. It calls CHECK-OPERATION! between acquisitions
and bounds every wait by OPERATION-REMAINING-MS. It returns no value once
every readiness-critical worker reported healthy (the initial-report rule).
On any ERROR it only signals: it releases nothing itself, because the
caller releases the ledger, each recorded handle once and in reverse order
(SVC-06, SVC-07). There is no default method."))

(defgeneric service-health (service &optional context)
  (:documentation "A HEALTH for SERVICE. It is called only while the service
is :RUNNING. Its readiness path may make bounded local checks and calls no
external provider. It signals nothing for an unready service: unready is an
answer. There is no default method.

CONTEXT, when given, is an OPERATION-CONTEXT whose deadline is what is left of
the application's readiness budget (ADR 0007, \"Liveness, readiness, and
degradation\"): the service bounds every wait of the check by
OPERATION-REMAINING-MS of it as well as by its own limits, and answers unready
when nothing is left. Its stop request is never set. Without CONTEXT only the
service's own limits bound the check. A method takes it as an optional
parameter."))

(defgeneric drain-service! (service)
  (:documentation "Close SERVICE's work admission and work-claim gates,
request cancellation of its workers and inhibit their replacement (SVC-09).
It does not wait. It returns no value. There is no default method."))

(defgeneric stop-service! (service context)
  (:documentation "What SERVICE must do before its recorded handles are
released: stop its supervisor and wait, at most to CONTEXT's deadline, for
its workers (SVC-11). It releases no recorded handle: the caller releases
the ledger afterwards. It must be safe on a service that never started or
whose start failed. It returns no value. There is no default method."))
