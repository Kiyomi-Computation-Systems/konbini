(defpackage #:konbini.lib.lifecycle
  (:documentation "The lifecycle state tables of ADR 0007 (\"Lifecycle protocol
and states\") as pure decisions, with the shell protocol and the handle ledger
that the startup coordinator uses.

The decisions perform no I/O, read no clock and hold no state: a decision
takes a state, an event and the event's guard inputs, and returns the target
state and the ID of the table row that applies. The protocol (the generic
functions and the operation context) and the ledger are shell code, not
pure: the ledger is mutable and locked, and the context carries a clock and
a request function. Each says so where it is exported.

An event in a state that the tables do not list for it signals
INVALID-LIFECYCLE-TRANSITION, as the record requires. The decisions do not
tell a pair that the record calls a programming error from one it says cannot
occur: both are unlisted, and both signal.

A decision names a row; it does not run it. Three things follow for the
shell that calls it:

- A release error before :RUNNING is asked in the state the service was in
  when its failing or aborted step began (:PREFLIGHTING or :STARTING), with
  its RELEASE-CONTEXT. The answer names the row whose release it was (SVC-06
  or SVC-07): it records the error with that row, and is not a second
  application of the row's effects.
- :STOP-SERVICE in :STARTING answers SVC-13 and :STOPPING. The record's
  start ends first as SVC-07, in :FAILED with reason startup_aborted, and
  the shell reports that before it goes on.
- The application rows APP-05, APP-06 and APP-17 are each followed at once
  by APP-07. A failure or a worker terminal condition has no row in
  :FAILED, so the shell applies the pair as one step.")
  (:use #:common-lisp)
  (:import-from #:alexandria #:ensure-list)
  (:import-from #:serapeum #:nlet)
  (:import-from #:trivia #:ematch)
  (:export
   ;; Vocabulary
   #:+lifecycle-states+
   #:lifecycle-state
   #:+application-events+
   #:application-event
   #:+service-events+
   #:service-event
   #:+release-contexts+
   #:release-context
   ;; The condition
   #:invalid-lifecycle-transition
   #:invalid-lifecycle-transition-machine
   #:invalid-lifecycle-transition-state
   #:invalid-lifecycle-transition-event
   #:unknown-lifecycle-row
   #:unknown-lifecycle-row-id
   #:ambiguous-lifecycle-table
   #:ambiguous-lifecycle-table-rows
   ;; Decisions
   #:application-transition
   #:service-transition
   #:exit-status
   ;; The shell protocol (protocol.lisp). Unlike the decisions above, this
   ;; part is shell code: its operations have effects.
   #:operation-context
   #:make-operation-context
   #:operation-context-deadline-ms
   #:operation-context-clock
   #:operation-context-stop-requested?
   #:operation-remaining-ms
   #:check-operation!
   #:operation-deadline-exceeded
   #:operation-aborted
   #:health
   #:make-health
   #:health-ready?
   #:health-degraded?
   #:health-reasons
   #:preflight-service!
   #:start-service!
   #:service-health
   #:drain-service!
   #:stop-service!
   ;; The handle ledger (ledger.lisp)
   #:handle-ledger
   #:handle-ledger?
   #:make-handle-ledger
   #:record-handle!
   #:ledger-held-kinds
   #:release-handles!
   #:handle-still-held
   ;; Worker supervision: the pure decisions (supervision.lisp)
   #:+restart-backoff-cap-ms+
   #:restart-backoff-ms
   #:restart-budget-exhausted?
   #:heartbeat-stalled?
   #:supervisor-tick-ms
   #:supervision-step
   ;; Worker supervision: the supervisor (supervisor.lisp), shell code
   #:worker-initial-report-failed
   #:worker-initial-report-failed-worker
   #:worker-declaration
   #:make-worker-declaration
   #:worker-declaration-name
   #:worker-declaration-critical?
   #:worker-declaration-stall-threshold-ms
   #:worker-declaration-function
   #:worker-context
   #:worker-context-name
   #:worker-context-generation
   #:worker-cancelled?
   #:worker-cancellation
   #:worker-report!
   #:*worker-event-reason*
   #:worker-heartbeat!
   #:worker-progress!
   #:worker-observation
   #:worker-observation-name
   #:worker-observation-critical?
   #:worker-observation-state
   #:worker-observation-generation
   #:worker-observation-restarts
   #:worker-observation-reason
   #:worker-observation-thread-alive?
   #:worker-observation-heartbeat-age-ms
   #:worker-observation-progress-age-ms
   #:supervisor
   #:supervisor?
   #:make-supervisor
   #:start-supervisor!
   #:supervisor-tick!
   #:drain-supervisor!
   #:stop-supervisor!
   #:supervisor-observations
   #:supervisor-health))
