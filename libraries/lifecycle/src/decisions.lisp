(in-package #:konbini.lib.lifecycle)

;;; The pure decisions over the tables.

(defun application-transition (state event)
  "The application table's answer for EVENT in STATE: the target state and
the ID of the row that applies, a string such as \"APP-09\". The target is
STATE itself where the row leaves the state unchanged. Signal
INVALID-LIFECYCLE-TRANSITION when the table lists no row for the pair."
  (check-type state lifecycle-state)
  (check-type event application-event)
  (error 'invalid-lifecycle-transition
         :machine :application :state state :event event))

(defun service-transition (state event &key preflight-passed? release-context)
  "The service table's answer for EVENT in STATE: the target state and the ID
of the row that applies, a string such as \"SVC-11\". The target is STATE
itself where the row leaves the state unchanged. Signal
INVALID-LIFECYCLE-TRANSITION when the table lists no row for the pair.

PREFLIGHT-PASSED? says whether \"preflight passed\" is recorded (SVC-03). It
decides :START-SERVICE in :PREFLIGHTING and is ignored elsewhere.

RELEASE-CONTEXT says where a :RELEASE-ERROR arose in :PREFLIGHTING or
:STARTING, and is required there: :BOOTSTRAP-CLOSE (in :PREFLIGHTING only) and
:FAILURE-RELEASE belong to SVC-06, :ABORT-RELEASE to SVC-07. It is ignored for
every other pair."
  (declare (ignore preflight-passed?))
  (check-type state lifecycle-state)
  (check-type event service-event)
  (check-type release-context (or null release-context))
  (error 'invalid-lifecycle-transition
         :machine :service :state state :event event))

(defun exit-status (applied-rows &key release-error-during-abort?)
  "The exit status of `serve`, 0 or 1, for a run in which the application rows
APPLIED-ROWS (a list of IDs such as \"APP-08\") were applied.
RELEASE-ERROR-DURING-ABORT? says that a release reported an error while a
start was being aborted (SVC-07), which is a failure although the abort is
not."
  (declare (ignore release-error-during-abort?))
  (check-type applied-rows list)
  0)
