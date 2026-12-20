;;;; Declarations for the two lifecycle tables of
;;;; .plans/decisions/0007-service-lifecycle-worker-supervision-and-health.org.
;;;; DECLARING.org explains the form.

(in-package #:transition-tables)

(define-machine "lifecycle/application"
  :file ".plans/decisions/0007-service-lifecycle-worker-supervision-and-health.org"
  :tables ("Application transitions")
  :series ("APP")
  :states (":new" ":constructed" ":preflighting" ":starting" ":running"
           ":draining" ":stopping" ":failed" ":stopped")
  :atoms ((startup-prerequisites "configuration is valid, the activation plan is selected, the database locks are taken, and the dependency graph and mounts are valid")
          (all-constructed "every enabled service is :constructed")
          (all-preflight-passed "every preflight passed")
          (startup-ready "every readiness-critical component is ready and the listener is bound")
          (coordinator-error "the lifecycle coordinator reported an error")
          (critical-worker-terminal "a readiness-critical worker (of a service that has already started) exhausted its restart budget, or stayed stalled for application.worker.cancel-wait-ms after cancellation was requested"))
  :rows (("APP-01" :when ((startup-prerequisites t)))
         ("APP-02" :when ((all-constructed t)))
         ("APP-03" :when ((all-preflight-passed t)))
         ("APP-04" :when ((startup-ready t)))
         ("APP-05" :when ())
         ("APP-06" :when ())
         ("APP-07" :when ())
         ("APP-08" :when ())
         ("APP-09" :when ())
         ("APP-10" :when (:or ((coordinator-error t))
                              ((critical-worker-terminal t)))
                   :note "Three clauses: a coordinator error, an exhausted budget, a stall past the cancellation wait that counts as one. The last two share the atom critical-worker-terminal, as the ADR says the stall 'counts as an exhausted budget'.")
         ("APP-11" :when ())
         ("APP-12" :when ())
         ("APP-13" :when ())
         ("APP-14" :when ())
         ("APP-15" :when ())
         ("APP-16" :when ())
         ("APP-17" :event "Worker terminal condition"
                   :when ((critical-worker-terminal t)))
         ("APP-18" :event "Worker terminal condition"
                   :when ((critical-worker-terminal t)))
         ("APP-19" :event "Worker terminal condition"
                   :when ((critical-worker-terminal t))))
  :otherwise
  (;; Events whose guard restates the event: with the guard false the event
   ;; is not the one the row names.
   (:events ("Construction completes") :states (":constructed")
    :when ((all-constructed nil)) :kind :not-applicable
    :why "the event is the completion of construction; with a service not yet constructed it has not occurred")
   (:events ("Preflight completes") :states (":preflighting")
    :when ((all-preflight-passed nil)) :kind :not-applicable
    :why "the event is the completion of preflight; a failed preflight is the Failure event")
   (:events ("Startup completes") :states (":starting")
    :when ((startup-ready nil)) :kind :not-applicable
    :why "the event is the completion of startup; with a component not ready it has not occurred")
   (:events ("Terminal failure") :states (":running")
    :when ((coordinator-error nil) (critical-worker-terminal nil)) :kind :not-applicable
    :why "the event is named by its guard; with neither condition there is no terminal failure")
   (:events ("serve starts") :states (":new")
    :when ((startup-prerequisites nil)) :kind :stated :outcome "Failure (APP-05)"
    :cite "If any is held, startup fails with the safe reason =database_lock_held= (APP-05)")
   (:events ("Failure") :states (":running") :kind :stated
    :outcome "APP-10, under its event name Terminal failure"
    :cite "The lifecycle coordinator reported an =error=")
   ;; The ADR's general rule: an event in a state not listed for it.
   (:events ("serve starts")
    :states (":constructed" ":preflighting" ":starting" ":running" ":draining"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Construction completes")
    :states (":new" ":preflighting" ":starting" ":running" ":draining"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Preflight completes")
    :states (":new" ":constructed" ":starting" ":running" ":draining"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Startup completes")
    :states (":new" ":constructed" ":preflighting" ":running" ":draining"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Terminal failure")
    :states (":new" ":constructed" ":preflighting" ":starting" ":draining"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Admitted requests finish, or the request-drain budget passes")
    :states (":new" ":constructed" ":preflighting" ":starting" ":running"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Cleanup begins")
    :states (":new" ":constructed" ":preflighting" ":starting" ":running"
             ":draining" ":stopping" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Every resource is released")
    :states (":new" ":constructed" ":preflighting" ":starting" ":running"
             ":draining" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Shutdown deadline passes")
    :states (":new" ":constructed" ":preflighting" ":starting" ":running"
             ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   ;; Statements of the ADR that are about one event.
   (:events ("Startup deadline passes")
    :states (":running" ":draining" ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "the startup deadline no longer applies"
    :cite "The startup deadline no longer applies once the application has left =:starting=.")
   (:events ("Failure") :states (":failed" ":stopped")
    :kind :stated :outcome "a failure cannot occur"
    :cite "A failure cannot occur in =:failed= or =:stopped=, because no lifecycle step runs there.")
   (:events ("Worker terminal condition")
    :when ((critical-worker-terminal nil)) :kind :stated
    :outcome "not an application event; only the service's health observation changes"
    :cite "A terminal condition of a noncritical worker is not an application event in any state: only its service's health observation changes")
   (:events ("Worker terminal condition")
    :states (":new" ":constructed" ":preflighting") :kind :stated
    :outcome "no row needed: no worker exists"
    :cite "A worker terminal condition needs no row for =:new=, =:constructed=, or =:preflighting=, where no worker exists")
   (:events ("Worker terminal condition") :states (":running")
    :when ((critical-worker-terminal t)) :kind :stated :outcome "APP-10"
    :cite "in =:running= it is APP-10")
   (:events ("Worker terminal condition") :states (":failed")
    :when ((critical-worker-terminal t)) :kind :stated
    :outcome "failed is left at once by APP-07; the condition is observed in stopping (APP-18)"
    :cite "=:failed= is left at once by APP-07, so the condition is observed in =:stopping= (APP-18)")))

(define-machine "lifecycle/service"
  :file ".plans/decisions/0007-service-lifecycle-worker-supervision-and-health.org"
  :tables ("Service transitions")
  :series ("SVC")
  :states (":new" ":constructed" ":preflighting" ":starting" ":running"
           ":draining" ":stopping" ":failed" ":stopped")
  :atoms ((config-valid "validated configuration and explicit dependencies")
          (preflight-ok "every check passed and the bootstrap resource is closed")
          (preflight-recorded "'preflight passed' is recorded")
          (initial-reports-ok "every readiness-critical worker reported healthy idle or running")
          (failure "what the reported failure is: an error from a check, acquisition, drain or release step; a worker crash, stall, exhausted budget or stall past the cancellation wait; a safe failure observation as a readiness-critical worker's initial report; a failed local readiness check"
                   :step-error :release-error :worker :initial-report :readiness-check))
  :rows (("SVC-01" :when ((config-valid t)))
         ("SVC-02" :when ())
         ("SVC-03" :when ((preflight-ok t)))
         ("SVC-04" :when ((preflight-recorded t)))
         ("SVC-05" :when ((initial-reports-ok t)))
         ("SVC-06" :when ((failure :step-error :initial-report))
                   :note "'A check or acquisition reported an error' is failure=error; the worker's initial-report failure is failure=initial-report.")
         ("SVC-07" :when ())
         ("SVC-08" :when ((failure :worker :readiness-check)))
         ("SVC-09" :when ())
         ("SVC-10" :when ())
         ("SVC-11" :when ())
         ("SVC-12" :when ())
         ("SVC-13" :when ())
         ("SVC-14" :when ((failure :release-error))
                   :note "'A drain or release step reported an error' shares failure=error with the check and acquisition errors of SVC-06.")
         ("SVC-15" :when ())
         ("SVC-16" :when ())
         ("SVC-17" :when ())
         ("SVC-18" :when ((failure :worker))
                   :note "'The event is not the initial report of a readiness-critical worker' is failure other than initial-report, which the single failure atom gives.")
         ("SVC-19" :when ((failure :worker))))
  :otherwise
  (;; Events whose guard restates the event.
   (:events ("Preflight passes") :states (":preflighting")
    :when ((preflight-ok nil)) :kind :not-applicable
    :why "the event is the passing of preflight; a failed check is the Failure event")
   (:events ("Start completes") :states (":starting")
    :when ((initial-reports-ok nil)) :kind :not-applicable
    :why "the event is the completion of start; with initial reports outstanding it has not occurred")
   ;; The ADR's general rule: an event in a state not listed for it.
   (:events ("make-service")
    :states (":constructed" ":preflighting" ":starting" ":running" ":draining"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("preflight-service")
    :states (":new" ":preflighting" ":starting" ":running" ":draining"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Preflight passes")
    :states (":new" ":constructed" ":starting" ":running" ":draining"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("start-service")
    :states (":new" ":constructed" ":starting" ":running" ":draining"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Start completes")
    :states (":new" ":constructed" ":preflighting" ":running" ":draining"
             ":stopping" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Failure") :states (":new" ":constructed")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Deadline passes, or the shutdown request is observed")
    :states (":new" ":constructed" ":running" ":draining" ":stopping" ":failed"
             ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Every owned resource is released")
    :states (":new" ":constructed" ":preflighting" ":starting" ":running"
             ":draining" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   (:events ("Stop deadline passes")
    :states (":new" ":constructed" ":preflighting" ":starting" ":running"
             ":draining" ":failed" ":stopped")
    :kind :stated :outcome "invalid-lifecycle-transition, state unchanged"
    :cite "an event in a state not listed for it is a programming error and signals the typed condition =invalid-lifecycle-transition= without changing state")
   ;; Statements of the ADR that are about one event.
   (:events ("drain-service") :states (":new") :kind :stated
    :outcome "invalid-lifecycle-transition: no service value exists"
    :cite "It does not list =:new= either, because no service value exists there.")
   (:events ("drain-service") :states (":starting") :kind :stated
    :outcome "invalid-lifecycle-transition"
    :cite "a =drain-service= call in =:starting= signals =invalid-lifecycle-transition=")
   (:events ("stop-service") :states (":new") :kind :stated
    :outcome "no row: no service value exists to stop"
    :cite "a service in =:new= has no service value yet, so there is nothing to call =stop-service= on.")
   ;; Failure kinds that cannot arise in a state.
   (:events ("Failure") :states (":preflighting")
    :when ((failure :worker)) :kind :stated
    :outcome "no row: no worker exists"
    :cite "In =:new=, =:constructed=, and =:preflighting= no worker exists.")
   (:events ("Failure")
    :states (":preflighting" ":starting" ":draining" ":stopping" ":failed" ":stopped")
    :when ((failure :readiness-check)) :kind :stated
    :outcome "no row: a failed check is an event only in SVC-08"
    :cite "so a failed check is an event only in SVC-08")
   (:events ("Failure") :states (":failed" ":stopped")
    :when ((failure :step-error :release-error)) :kind :stated
    :outcome "no row: the event comes only from a worker thread still exiting"
    :cite "In =:failed= and =:stopped= the event comes only from a thread that is still exiting, or that outlived an incomplete stop (SVC-16).")
   (:events ("Failure") :states (":draining" ":stopping")
    :when ((failure :step-error)) :kind :not-applicable
    :why "checks and acquisitions are steps of preflight and start (SVC-02, SVC-04); none runs while a service drains or stops")
   (:events ("Failure") :states (":running" ":draining" ":stopping" ":failed" ":stopped")
    :when ((failure :initial-report)) :kind :not-applicable
    :why "an initial report is made while the start waits for it, in :starting (SVC-06, SVC-18)")))
