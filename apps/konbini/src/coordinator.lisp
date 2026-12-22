;;;; The startup coordinator and teardown (ADR 0007, "Startup and
;;;; partial-failure ordering", "Partial-failure ordering", and the
;;;; application and service tables). Shell code.
;;;;
;;;; Worker events (work package 9) reach the coordinator through
;;;; REPORT-WORKER-EVENT!, from any thread, under the record mutex alone. A
;;;; critical worker's terminal condition is APP-10 in :RUNNING, APP-18 in
;;;; :DRAINING and :STOPPING and APP-19 in :STOPPED, each applied by the
;;;; reporting thread. In :STARTING the reporting thread records the failure
;;;; and a flag and the starting thread applies APP-17, then APP-07, at its
;;;; next look: the lifecycle mutex is never taken by a reporter, and the
;;;; step in progress is not interrupted.
;;;;
;;;; Not here yet, by the Phase 1 plan: the listener, the admission gate and
;;;; request drain (work package 10), the supervisors and workers themselves
;;;; (a service owns them), Koseki first and deletion reconciliation (Phase
;;;; 3), mounts and route ownership (Phase 2). So APP-04 publishes :RUNNING
;;;; without a listener, and APP-11 follows APP-09 (or APP-10) at once
;;;; because no request is admitted.

(in-package #:konbini.app)

;;; Recording. The application row, failure and abort lists change only under
;;; the record mutex, so a request from another thread sees a whole state.

(defun %now (application)
  "The time on APPLICATION's clock."
  (funcall (application-runtime-clock application)))

(defun %apply-application-events! (application events)
  "Apply EVENTS, in order, to APPLICATION through the application table and
record each row. The caller holds the record mutex."
  (dolist (event events)
    (multiple-value-bind (target id)
        (konbini.lib.lifecycle:application-transition
         (application-runtime-state application) event)
      (setf (application-runtime-state application) target)
      (push id (application-runtime-applied-rows application)))))

(defun %apply-application! (application &rest events)
  "Apply EVENTS, in order and as one step, to APPLICATION."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (%apply-application-events! application events))
  (values))

(defun %apply-service-locked! (entry event &key release-context)
  "Apply EVENT to the service ENTRY through the service table, record the row
and return its ID. The caller holds the record mutex."
  (multiple-value-bind (target id)
      (konbini.lib.lifecycle:service-transition
       (service-runtime-state entry) event
       :preflight-passed? (service-runtime-preflight-passed? entry)
       :release-context release-context)
    (setf (service-runtime-state entry) target)
    (push id (service-runtime-applied-rows entry))
    id))

(defun %apply-service! (entry event &key release-context)
  "Apply EVENT to the service ENTRY as one step under the record mutex and
return the ID of the row. A service's rows are written by the coordinator's
thread and by threads that report worker events, so the state and the rows
change only here and in REPORT-WORKER-EVENT!. No protocol method of the
service runs inside it."
  (sb-thread:with-mutex ((service-runtime-record-mutex entry))
    (%apply-service-locked! entry event :release-context release-context)))

(defun %service-state (entry)
  "The state of the service ENTRY, read under the record mutex."
  (sb-thread:with-mutex ((service-runtime-record-mutex entry))
    (service-runtime-state entry)))

(defun %mark-preflight-passed! (entry)
  "Record that the preflight of the service ENTRY passed."
  (sb-thread:with-mutex ((service-runtime-record-mutex entry))
    (setf (service-runtime-preflight-passed? entry) t))
  (values))

(defun %record-failure! (application component reason)
  "Record that COMPONENT, \"application\" or a service name, failed with REASON."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (push (cons component reason) (application-runtime-failures application)))
  (values))

(defun %record-abort! (application name)
  "Record that the shutdown request aborted the service NAME."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (push name (application-runtime-aborts application)))
  (values))

(defun %record-release-error-during-abort! (application)
  "Record that a release reported an error while a start was being aborted."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (setf (application-runtime-release-error-during-abort? application) t))
  (values))

(defun %succeeds? (thunk)
  "Call THUNK; true unless it signals an ERROR. Nothing else is handled."
  (handler-case (progn (funcall thunk) t)
    (error () nil)))

(defun %set-shutdown-deadline! (application)
  "Set the shutdown deadline of APPLICATION: now plus the grace period."
  (setf (application-runtime-shutdown-deadline-ms application)
        (+ (%now application)
           (konbini.lib.config:config-value (application-runtime-configuration application)
                                            "application.shutdown.grace-ms")))
  (values))

;;; The checks between steps

(defun %interruption (application)
  "NIL, or :WORKER-TERMINAL when a critical worker has reported a terminal
condition, else :ABORT when the shutdown request is set, else :DEADLINE when
the startup deadline has been reached. They are looked at in that order."
  (cond ((application-runtime-worker-terminal? application) :worker-terminal)
        ((application-runtime-stop-requested? application) :abort)
        ((>= (%now application) (application-runtime-startup-deadline-ms application))
         :deadline)
        (t nil)))

(defun %checkpoint! (application tag)
  "Leave the startup for TAG with :WORKER-TERMINAL, :ABORT or :DEADLINE when
one is due."
  (let ((interruption (%interruption application)))
    (when interruption
      (throw tag interruption))))

(defun %fail! (application tag component reason)
  "Record the failure REASON of COMPONENT and leave the startup for TAG."
  (%record-failure! application component reason)
  (throw tag :fail))

;;; Startup

(defun %take-locks! (application tag)
  "Startup step 2: take the database lock of each service of the plan's lock
names, in order."
  (let ((configuration (application-runtime-configuration application)))
    (dolist (name (plan-lock-names (application-runtime-plan application)))
      (%checkpoint! application tag)
      (let ((path (konbini.lib.config:config-value
                   configuration (format nil "~A.database.path" name))))
        (push (handler-case (funcall (application-runtime-lock-function application) path)
                (konbini.lib.sqlite:database-lock-held ()
                  (%fail! application tag name "database_lock_held"))
                (error ()
                  (%fail! application tag name "database_lock_unavailable")))
              (application-runtime-locks application))))))

(defun %worker-settings (configuration)
  "A fresh property list of the three worker keys of CONFIGURATION, for a
service's supervisor."
  (list :restart-max (konbini.lib.config:config-value
                      configuration "application.worker.restart-max")
        :restart-window-seconds (konbini.lib.config:config-value
                                 configuration "application.worker.restart-window-seconds")
        :cancel-wait-ms (konbini.lib.config:config-value
                         configuration "application.worker.cancel-wait-ms")))

(defun %worker-reporter (application name)
  "The report function of the service NAME: a function of three arguments, an
event, a worker name and whether the worker is critical, that calls
REPORT-WORKER-EVENT!. It returns no value."
  (lambda (event worker-name critical?)
    (report-worker-event! application name event worker-name critical?)))

(defun %construct-services! (application tag)
  "Startup step 3, after APP-01: construct each enabled service in start
order and enter it in the registry."
  (let ((configuration (application-runtime-configuration application)))
    (dolist (spec (activation-plan-enabled (application-runtime-plan application)))
      (%checkpoint! application tag)
      (let* ((name (service-spec-name spec))
             (service (handler-case
                          (funcall (service-spec-constructor spec)
                                   :name name
                                   :configuration (konbini.lib.config:config-slice
                                                   configuration name)
                                   :process-generation (application-runtime-generation
                                                        application)
                                   :clock (application-runtime-clock application)
                                   :worker-settings (%worker-settings configuration)
                                   :jitter (application-runtime-jitter application)
                                   :report-worker-event
                                   (%worker-reporter application name))
                        (error () (%fail! application tag name "construction_failed")))))
        ;; A constructor that returns NIL has failed, as one that signals.
        (unless service
          (%fail! application tag name "construction_failed"))
        (let ((entry (%make-service-runtime
                      :spec spec :service service
                      :record-mutex (application-runtime-record-mutex application)
                      :ledger (konbini.lib.lifecycle:make-handle-ledger))))
          ;; SVC-01 and the entry in the registry are one step: a report
          ;; that finds the entry finds it constructed
          (sb-thread:with-mutex ((application-runtime-record-mutex application))
            (%apply-service-locked! entry :make-service)
            (push entry (application-runtime-registry application))))))))

(defun %release-failed-step! (application entry step-state context)
  "Release the ledger of ENTRY, newest handle first. A release error is
recorded against the service; the table is asked for its row in STEP-STATE,
the state the failed step began in, with CONTEXT."
  (multiple-value-bind (failed late)
      (konbini.lib.lifecycle:release-handles! (service-runtime-ledger entry))
    (declare (ignore late))
    (dolist (kind failed)
      (declare (ignore kind))
      (konbini.lib.lifecycle:service-transition step-state :release-error
                                                :release-context context)
      (%record-failure! application (service-runtime-name entry) "release_failed")
      (when (eq context :abort-release)
        (%record-release-error-during-abort! application)))))

(defun %end-step! (application tag entry step kind)
  "The failed step STEP of the service ENTRY ended as KIND, :FAIL,
:DEADLINE or :ABORT. Apply SVC-06 or SVC-07, record it, release the ledger
and leave the startup for TAG."
  (let* ((name (service-runtime-name entry))
         (step-state (%service-state entry))
         (reason (ecase kind
                   (:fail (ecase step (:preflight "preflight_failed") (:start "start_failed")))
                   (:deadline "deadline_exceeded")
                   (:abort "startup_aborted"))))
    (%apply-service! entry (if (eq kind :fail) :step-error :deadline-or-shutdown-request))
    (setf (service-runtime-reason entry) reason)
    (if (eq kind :abort)
        (%record-abort! application name)
        (%record-failure! application name reason))
    (%release-failed-step! application entry step-state
                           (if (eq kind :abort) :abort-release :failure-release))
    (throw tag kind)))

(defun %run-step! (application tag entry step function)
  "Call FUNCTION, one step of the service ENTRY, and end the startup through
%END-STEP! when it signals. Only an ERROR is handled."
  (let ((kind (handler-case (progn (funcall function) nil)
                (konbini.lib.lifecycle:operation-aborted () :abort)
                (konbini.lib.lifecycle:operation-deadline-exceeded () :deadline)
                (error () :fail))))
    (when kind
      (%end-step! application tag entry step kind))))

(defun %operation-context (application deadline-ms stop-requested?)
  "The OPERATION-CONTEXT of APPLICATION for DEADLINE-MS."
  (konbini.lib.lifecycle:make-operation-context
   :deadline-ms deadline-ms
   :clock (application-runtime-clock application)
   :stop-requested? stop-requested?))

(defun %startup-context (application)
  "The context of a preflight or a start: the startup deadline, and the
request or a critical worker's terminal condition, either of which ends the
step at its next check."
  (%operation-context application (application-runtime-startup-deadline-ms application)
                      (lambda ()
                        (or (application-runtime-stop-requested? application)
                            (application-runtime-worker-terminal? application)))))

(defun %preflight-services! (application tag)
  "Startup step 4, after APP-02: preflight each service in order."
  (dolist (entry (reverse (application-runtime-registry application)))
    (%checkpoint! application tag)
    (%apply-service! entry :preflight-service)
    (%run-step! application tag entry :preflight
                (lambda ()
                  (konbini.lib.lifecycle:preflight-service!
                   (service-runtime-service entry) (%startup-context application))))
    (%apply-service! entry :preflight-passes)
    (%mark-preflight-passed! entry)))

(defun %start-services! (application tag)
  "Startup step 5, after APP-03: start each service in order."
  (dolist (entry (reverse (application-runtime-registry application)))
    (%checkpoint! application tag)
    (%apply-service! entry :start-service)
    (%run-step! application tag entry :start
                (lambda ()
                  (konbini.lib.lifecycle:start-service!
                   (service-runtime-service entry) (%startup-context application)
                   (service-runtime-ledger entry))))
    (%apply-service! entry :start-completes)))

(defun %collect-readiness! (application tag)
  "Startup step 6: ask each service for its health, in order. A service that
is not ready, or whose health signals, ends the startup."
  (dolist (entry (reverse (application-runtime-registry application)))
    (%checkpoint! application tag)
    (unless (handler-case (konbini.lib.lifecycle:health-ready?
                           (konbini.lib.lifecycle:service-health (service-runtime-service entry)))
              (error () nil))
      (%apply-service! entry :readiness-check-failure)
      (setf (service-runtime-reason entry) "not_ready")
      (%fail! application tag (service-runtime-name entry) "not_ready"))))

(defun %publish-running! (application tag)
  "APP-04, unless the shutdown request or the startup deadline came first. The
look and the row are one step: a request cannot fall between them."
  (let ((interruption
          (sb-thread:with-mutex ((application-runtime-record-mutex application))
            (or (%interruption application)
                (progn (%apply-application-events! application '(:startup-completes))
                       nil)))))
    (when interruption
      (throw tag interruption))))

(defun %startup-steps! (application tag)
  "Steps 1 to 6 of the startup. A failure, an abort or a deadline leaves
through a throw to TAG."
  (let ((configuration (application-runtime-configuration application))
        (profile (application-runtime-profile application)))
    ;; Step 1
    (setf (application-runtime-startup-deadline-ms application)
          (+ (%now application)
             (konbini.lib.config:config-value configuration "application.startup.deadline-ms")))
    (%checkpoint! application tag)
    (setf (application-runtime-plan application)
          (handler-case (make-activation-plan profile
                                              (configuration-settings profile configuration))
            ;; ACTIVATION-INVALID, or a configuration that was not assembled
            ;; for this profile (UNKNOWN-CONFIG-KEY and the like).
            (error ()
              (%fail! application tag "application" "invalid_activation"))))
    (setf (application-runtime-generation application)
          (handler-case (make-process-generation (application-runtime-random-octets application))
            (error () (%fail! application tag "application" "random_source_unavailable"))))
    ;; Step 2
    (%checkpoint! application tag)
    (%take-locks! application tag)
    ;; Step 3
    (%checkpoint! application tag)
    (%apply-application! application :serve-starts)
    (%construct-services! application tag)
    ;; Step 4
    (%checkpoint! application tag)
    (%apply-application! application :construction-completes)
    (%preflight-services! application tag)
    ;; Step 5
    (%checkpoint! application tag)
    (%apply-application! application :preflight-completes)
    (%start-services! application tag)
    ;; Step 6
    (%checkpoint! application tag)
    (%collect-readiness! application tag)
    (%publish-running! application tag)))

;;; Teardown

(defun %record-teardown-failure! (application entry reason)
  "Record a drain, stop or release error REASON of the service ENTRY: SVC-14
for the service and APP-12 for the application."
  (%apply-service! entry :release-error)
  (unless (service-runtime-reason entry)
    (setf (service-runtime-reason entry) reason))
  (%apply-application! application :failure)
  (%record-failure! application (service-runtime-name entry) reason))

(defun %teardown-service! (application entry)
  "One service's turn of the teardown: drain, stop, then release its ledger
under the shutdown deadline. A drain error of a service that SVC-09 moved to
:DRAINING is recorded at once (SVC-14); for any other state the table has no
row for it, and it is recorded once the service is stopping."
  (let* ((service (service-runtime-service entry))
         (deadline-ms (application-runtime-shutdown-deadline-ms application))
         (clock (application-runtime-clock application)))
    (%apply-service! entry :drain-service)
    (let ((drained? (%succeeds? (lambda () (konbini.lib.lifecycle:drain-service! service))))
          (draining? (eq :draining (%service-state entry))))
      (when (and (not drained?) draining?)
        (%record-teardown-failure! application entry "drain_failed"))
      (%apply-service! entry :stop-service)
      (unless (or drained? draining?)
        (%record-teardown-failure! application entry "drain_failed")))
    (unless (%succeeds?
             (lambda ()
               (konbini.lib.lifecycle:stop-service!
                service (%operation-context application deadline-ms (constantly nil)))))
      (%record-teardown-failure! application entry "stop_failed"))
    (multiple-value-bind (failed late refused)
        (konbini.lib.lifecycle:release-handles! (service-runtime-ledger entry)
                                                :clock clock :deadline-ms deadline-ms)
      (dolist (kind failed)
        (declare (ignore kind))
        (%record-teardown-failure! application entry "release_failed"))
      ;; A refused release is not an error of the release: the handle is
      ;; still held, and the stop is incomplete (SVC-16).
      (dolist (kind refused)
        (declare (ignore kind))
        (unless (service-runtime-reason entry)
          (setf (service-runtime-reason entry) "release_refused"))
        (%record-failure! application (service-runtime-name entry) "release_refused"))
      (%apply-service! entry (if (or late refused)
                                 :stop-deadline-passes
                                 :resources-released)))))

(defun %drain-only! (application entry)
  "The turn of a service that the shutdown deadline left none: drain it,
which does not wait and tells its workers of the shutdown. It is not stopped
and nothing of its is released. A drain error is recorded, with SVC-14 when
SVC-09 moved the service to :DRAINING."
  (%apply-service! entry :drain-service)
  (unless (%succeeds? (lambda ()
                        (konbini.lib.lifecycle:drain-service! (service-runtime-service entry))))
    (if (eq :draining (%service-state entry))
        (%record-teardown-failure! application entry "drain_failed")
        (progn (%apply-application! application :failure)
               (%record-failure! application (service-runtime-name entry) "drain_failed")))))

(defun %teardown-services! (application)
  "Drain, stop and release every service of the registry, newest first. True
when every service had its turn; NIL when the shutdown deadline was found
passed before one. Such a service is still drained, and so is every later
one, but it is not stopped and nothing of its is released: nothing is
forced."
  (let ((every-turn? t))
    (dolist (entry (application-runtime-registry application) every-turn?)
      (if (>= (%now application) (application-runtime-shutdown-deadline-ms application))
          (progn (setf every-turn? nil)
                 (%drain-only! application entry))
          (%teardown-service! application entry)))))

(defun %finish! (application every-turn?)
  "APP-14 when EVERY-TURN? and every ledger is empty, else APP-15, with the
reason \"shutdown_deadline_exceeded\" when the deadline has passed and
\"resources_still_held\" when a release was refused before it."
  (let ((complete? (and every-turn?
                        (every (lambda (entry)
                                 (null (konbini.lib.lifecycle:ledger-held-kinds
                                        (service-runtime-ledger entry))))
                               (application-runtime-registry application)))))
    (setf (application-runtime-complete? application) complete?)
    (if complete?
        (%apply-application! application :resources-released)
        (progn (%record-failure!
                application "application"
                (if (>= (%now application) (application-runtime-shutdown-deadline-ms application))
                    "shutdown_deadline_exceeded"
                    "resources_still_held"))
               (%apply-application! application :shutdown-deadline-passes)))
    (values)))

(defun %cleanup! (application)
  "The cleanup of APP-07 or APP-08, or the shutdown after APP-11: set the
shutdown deadline, tear the registry down and apply APP-14 or APP-15."
  (%set-shutdown-deadline! application)
  (%finish! application (%teardown-services! application)))

;;; The operations

(defun %fail-startup! (application outcome)
  "Apply the application rows of a startup that ended as OUTCOME. Whatever
ended it, a request, the deadline or a failed step, it is APP-17 when a
critical worker has reported a terminal condition by then, as it is when a
check finds the condition: the look and the rows are one step."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (cond ((or (eq outcome :worker-terminal)
               (application-runtime-worker-terminal? application))
           (%apply-application-events! application
                                       '(:worker-terminal-condition :cleanup-begins)))
          (t
           (ecase outcome
             (:abort (%apply-application-events! application '(:signal-or-stop)))
             (:deadline
              (push (cons "application" "startup_deadline_exceeded")
                    (application-runtime-failures application))
              (%apply-application-events! application
                                          '(:startup-deadline-passes :cleanup-begins)))
             (:fail (%apply-application-events! application
                                                '(:failure :cleanup-begins))))))))

(defun %record-stop-request! (application claim?)
  "Set the shutdown request flag of APPLICATION and record the row of its
state, as one step. When CLAIM? and APP-10 has left the application
:DRAINING with no STOP-APPLICATION! yet, the call that continues that
shutdown claims it instead, and records no row."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (setf (application-runtime-stop-requested? application) t)
    (cond ((and claim?
                (eq :draining (application-runtime-state application))
                (application-runtime-worker-shutdown-pending? application))
           (setf (application-runtime-worker-shutdown-pending? application) nil))
          ((member (application-runtime-state application)
                   '(:failed :draining :stopping :stopped))
           (%apply-application-events! application '(:signal-or-stop)))))
  (values))

(defun request-stop! (application)
  "Record the shutdown request on APPLICATION and return no value. It only
sets a flag and records a row; it runs no teardown and waits for no step of
a start or a teardown, but it takes the record mutex, which is held only for
an instant and never across a step. It is safe from any thread and must not
be called from a signal handler: the listener's package gets the request from
the handler to a thread, which calls it. What follows depends on the state
when it is called:

- before :RUNNING, with START-APPLICATION! in progress on another thread:
  the coordinator observes the request between steps, and the step in
  progress observes it through its OPERATION-CONTEXT; APP-08 is applied by
  the starting thread, unless a critical worker has reported a terminal
  condition by then: that is APP-17 (see START-APPLICATION!);
- :RUNNING: nothing more happens until STOP-APPLICATION! is called;
- :FAILED, :DRAINING or :STOPPING: APP-13 is recorded (also in :DRAINING
  after APP-10: the request is recorded, and STOP-APPLICATION! still
  continues that shutdown);
- :STOPPED: APP-16 is recorded.

A request on an application that START-APPLICATION! has not been called on
makes a later START-APPLICATION! apply APP-08 from :NEW."
  (check-type application application-runtime)
  (%record-stop-request! application nil))

(defun %apply-worker-terminal! (application entry)
  "Apply the critical terminal condition of a worker of the service ENTRY, by
the state of APPLICATION. The caller holds the record mutex."
  (let ((state (application-runtime-state application))
        (failure (cons (service-runtime-name entry) "worker_restart_budget_exhausted")))
    (case state
      (:running
       ;; APP-10: the failure, and the shutdown request, as REQUEST-STOP! sets
       ;; it. The teardown is the next STOP-APPLICATION!'s.
       (%apply-application-events! application '(:worker-terminal-condition))
       (push failure (application-runtime-failures application))
       ;; The first transition that enters :DRAINING sets the deadline.
       (%set-shutdown-deadline! application)
       (setf (application-runtime-stop-requested? application) t
             (application-runtime-worker-shutdown-pending? application) t))
      (:starting
       ;; APP-17 is applied by the starting thread. Ask the table, which
       ;; answers; nothing is applied here.
       (konbini.lib.lifecycle:application-transition state :worker-terminal-condition)
       (push failure (application-runtime-failures application))
       (setf (application-runtime-worker-terminal? application) t))
      ((:draining :stopping)
       ;; APP-18
       (%apply-application-events! application '(:worker-terminal-condition))
       (push failure (application-runtime-failures application)))
      (:stopped
       ;; APP-19: the row only
       (%apply-application-events! application '(:worker-terminal-condition)))
      (t
       ;; :NEW, :CONSTRUCTED, :PREFLIGHTING, :FAILED: the table has no row
       ;; and signals INVALID-LIFECYCLE-TRANSITION
       (konbini.lib.lifecycle:application-transition state :worker-terminal-condition)))
    (values)))

(defun report-worker-event! (application service-name event worker-name critical?)
  "Report an event of a worker of the service SERVICE-NAME to APPLICATION and
return no value. It is safe from any thread, takes the record mutex and no
other, runs no protocol method and no teardown, and never waits for a start or
a teardown in progress. A service's supervisor calls it through the report
function that MAKE-SERVICE-SPEC says its constructor receives.

EVENT is :WORKER-FAILURE (a worker crashed, stalled, or exhausted its restart
budget: only the service's health observation changes) or :WORKER-TERMINAL (a
worker exhausted its restart budget, or stayed stalled for the cancel wait).
WORKER-NAME is a string; CRITICAL? is true for a readiness-critical worker.
TYPE-ERROR for an argument of another type. WORKER-REPORT-INVALID when no
service of that name has been constructed, or EVENT is another keyword.

:WORKER-FAILURE applies the service table's row to the service and records
it: SVC-18 in :STARTING, SVC-08 in :RUNNING, SVC-19 in :DRAINING, :STOPPING,
:FAILED and :STOPPED. The state never changes. For a state the table has no
row for, INVALID-LIFECYCLE-TRANSITION propagates to the caller and nothing is
recorded: it is a programming error.

:WORKER-TERMINAL of a noncritical worker does nothing: it is not an
application event in any state. Of a critical worker, by the application's
state at that moment, in one step:

- :RUNNING, APP-10: the application is :DRAINING, the failure
  (SERVICE-NAME . \"worker_restart_budget_exhausted\") is recorded and the
  shutdown request is set, as REQUEST-STOP! sets it. No teardown runs: the
  next STOP-APPLICATION! does it, applies no APP-09 and records no APP-13,
  and the exit status is nonzero.
- :STARTING: the failure is recorded and a flag is set. The starting thread
  applies APP-17 and APP-07 at its next look, between two steps or before
  APP-04; the step in progress is not interrupted (see START-APPLICATION!).
- :DRAINING, :STOPPING, APP-18: the failure is recorded, the state does not
  change and the teardown goes on.
- :STOPPED, APP-19: the row is recorded and nothing else changes: not the
  failures, the final report or the exit status.
- :NEW, :CONSTRUCTED, :PREFLIGHTING and :FAILED: no worker can exist, and
  INVALID-LIFECYCLE-TRANSITION propagates."
  (check-type application application-runtime)
  (check-type service-name string)
  (check-type event keyword)
  (check-type worker-name string)
  (check-type critical? boolean)
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (let ((entry (find service-name (application-runtime-registry application)
                       :key #'service-runtime-name :test #'string=)))
      (cond ((null entry)
             (error 'worker-report-invalid :reason :unknown-service
                                           :service service-name :event event))
            ((eq event :worker-failure)
             (%apply-service-locked! entry :worker-failure))
            ((not (eq event :worker-terminal))
             (error 'worker-report-invalid :reason :unknown-event
                                           :service service-name :event event))
            (critical? (%apply-worker-terminal! application entry)))))
  (values))

(defun start-application! (application)
  "Run startup steps 1 to 6 of ADR 0007 for APPLICATION on the calling
thread and return its state: :RUNNING, or :STOPPED when startup failed or
was aborted, in which case cleanup has already run. Calling it on an
application that is not :NEW signals INVALID-LIFECYCLE-TRANSITION and
changes nothing.

The steps, with the rows they apply:

1. The startup deadline is set: the clock now plus
   application.startup.deadline-ms. The activation plan is made from the
   configuration (MAKE-ACTIVATION-PLAN of CONFIGURATION-SETTINGS). The
   process generation is chosen.
2. The database lock of each of PLAN-LOCK-NAMES is taken with the lock
   function, in that order, on the path of the service's
   <name>.database.path. Nothing has been constructed or opened before
   this. The locks are kept on the runtime and never released.
3. APP-01, then each enabled service is constructed in start order (SVC-01)
   with the keyword arguments MAKE-SERVICE-SPEC lists: its name, its
   CONFIG-SLICE, the generation, the application's clock, a fresh property
   list of the three application.worker keys, the jitter function and its own
   report function (REPORT-WORKER-EVENT!). It is entered in the registry when
   its constructor returned.
4. APP-02, then each service is preflighted in the same order (SVC-02; a
   pass records SVC-03). No preflight begins before every service is
   constructed.
5. APP-03, then each service is started in the same order (SVC-04, SVC-05).
6. The initial readiness report: SERVICE-HEALTH of each service, in order.
   When every one is ready, APP-04.

Between any two steps, and between any two services inside a step, and again
in the one step with APP-04, the coordinator looks first for a terminal
condition that a critical worker reported, then for the shutdown request, then
for the startup deadline: when more than one is due at one check, the first
wins (APP-17, APP-08, APP-06). Every
PREFLIGHT-SERVICE! and START-SERVICE! receives an OPERATION-CONTEXT with the
startup deadline, the application's clock and its shutdown request.

Failure (APP-05, then APP-07 at once). An ERROR from any step is handled
here; nothing but ERROR is. The safe reasons, each recorded against
\"application\" unless a service is named:

| Where | Reason | Recorded against |
| the plan cannot be made (ACTIVATION-INVALID, or the configuration was not assembled for this profile) | \"invalid_activation\" | application |
| the random source fails | \"random_source_unavailable\" | application |
| a lock is held (DATABASE-LOCK-HELD) | \"database_lock_held\" | the service |
| the lock function signals another error | \"database_lock_unavailable\" | the service |
| a constructor signals, or returns NIL | \"construction_failed\" | the service; it stays out of the registry |
| a preflight signals | \"preflight_failed\" | the service (SVC-06) |
| a start signals | \"start_failed\" | the service (SVC-06) |
| a preflight or start signals OPERATION-DEADLINE-EXCEEDED | \"deadline_exceeded\" | the service (SVC-07) |
| a service is not ready at step 6, or its SERVICE-HEALTH signals | \"not_ready\" | the service (SVC-08: it stays :RUNNING until cleanup) |
| a critical worker reports a terminal condition while the application is :STARTING | \"worker_restart_budget_exhausted\" | the service that reported (APP-17) |

The startup deadline (APP-06, then APP-07): when the coordinator finds the
deadline passed between steps, or a service's step ended with
\"deadline_exceeded\", the application records \"startup_deadline_exceeded\".

Worker terminal condition (APP-17, then APP-07 at once): a critical worker's
REPORT-WORKER-EVENT! while the application is :STARTING, that is from APP-03
to APP-04, records the failure and a flag, from the reporting thread. The
starting thread applies the rows when it next looks: the step in progress is
not interrupted, and it ends as it ends. The application never reaches
:RUNNING. A report from an earlier state, in which no worker can exist, is
refused by the table (see REPORT-WORKER-EVENT!). The cleanup is that of any
failed start, and the exit status is 1.

Abort (APP-08): when the coordinator finds the shutdown request, or a
service's step signalled OPERATION-ABORTED. That service ends in :FAILED
with reason \"startup_aborted\" (SVC-07) and is listed in the report's
aborts, not its failures. No later step begins. Only OPERATION-ABORTED makes
a step an abort: a step that signals an ordinary ERROR after the shutdown
request was set is a failure (SVC-06, recorded as the table above says). A
step that returns normally after the request was set ends its row normally
(SVC-03 or SVC-05); the abort is found at the next check, and nothing is
listed in the report's aborts.

On SVC-06 and SVC-07 the coordinator releases the service's ledger at once,
newest handle first. A release error there is recorded as
\"release_failed\" against the service; during an abort it also sets the
flag that makes the exit status nonzero.

Cleanup, after APP-07 or APP-08 (APP-07 follows APP-05, APP-06 and APP-17): the shutdown deadline is set, the clock
now plus application.shutdown.grace-ms; then, for every service in the
registry, in reverse order of construction, the one that failed included:
DRAIN-SERVICE! (SVC-09 for a service that had reached :RUNNING, SVC-10,
without effect on its state, for every other), then STOP-SERVICE! and the
release of its ledger (SVC-11 or SVC-12, then SVC-15 or SVC-16), as
STOP-APPLICATION! describes, including where a drain error is recorded for
each state. Then APP-14 or APP-15.

Every row applied is appended to APPLICATION-ROWS, and each service's to
its SERVICE-RUNTIME-ROWS, in the order applied."
  (check-type application application-runtime)
  (sb-thread:with-mutex ((application-runtime-mutex application))
    ;; APP-01 is the only row for :serve-starts: any other state signals
    (konbini.lib.lifecycle:application-transition (application-runtime-state application)
                                                  :serve-starts)
    (let* ((tag (list :startup))
           (outcome (catch tag (%startup-steps! application tag) :running)))
      (unless (eq outcome :running)
        (%fail-startup! application outcome)
        (%cleanup! application))))
  (application-state application))

(defun %begin-shutdown! (application)
  "APP-09 and APP-11 from :RUNNING, or APP-11 alone from :DRAINING after
APP-10, as one step: a terminal condition reported at this moment is APP-10
before it or APP-18 after it, and APP-09 is never applied over APP-10."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (%apply-application-events!
     application
     (ecase (application-runtime-state application)
       (:running '(:signal-or-stop :requests-drained))
       (:draining '(:requests-drained)))))
  (values))

(defun stop-application! (application)
  "Record the shutdown request as REQUEST-STOP! does, then, if APPLICATION is
:RUNNING, or :DRAINING after APP-10, shut it down on the calling thread;
return its state.

Shutdown from :RUNNING:

1. APP-09: the shutdown deadline is set, the clock now plus
   application.shutdown.grace-ms. After APP-10 (a critical worker's terminal
   condition) the application is already :DRAINING: the call applies no
   APP-09 and records no APP-13 for itself, keeps the deadline that APP-10
   set when it was reported, and goes on with 2. The exit status is then 1. The look at the state and the row are
   one step, so a terminal condition reported at that moment is APP-10 before
   it or APP-18 after it, never both APP-09 and APP-10.
2. APP-11, at once: no request is admitted in this work package.
3. For each service in the registry, in reverse order of construction:
   DRAIN-SERVICE! (SVC-09), then STOP-SERVICE! with an OPERATION-CONTEXT
   whose deadline is the shutdown deadline (SVC-11), then the release of its
   ledger with the same clock and deadline. A ledger emptied in time is
   SVC-15. Handles left because the deadline passed, or because their
   release function refused with HANDLE-STILL-HELD, are SVC-16, and the
   service is listed in the report's unreleased. A refusal is
   \"release_refused\" against the service; it is not an error of the
   release, and adds no SVC-14.
4. APP-14 when every ledger is empty; APP-15 otherwise, or when the
   shutdown deadline is found passed before a service's turn. That service
   and every later one is still drained (SVC-09 or SVC-10), because a
   drain does not wait and tells a service's workers of the shutdown; it
   is not stopped and nothing of its is released: nothing is forced.

An ERROR from a drain is \"drain_failed\", from a stop \"stop_failed\", and a
release error \"release_failed\". Each is one entry in the report, against
the service, and applies SVC-14 to the service and APP-12 to the
application; the remaining steps and services still run. A drain error of a
service that SVC-09 moved to :DRAINING is recorded at once, as SVC-14 and
APP-12, before its SVC-11. A drain error of a service in :CONSTRUCTED,
:PREFLIGHTING or :FAILED has no row in the table: SVC-10 and SVC-12 are
applied, and it is recorded as SVC-14 once the service is :STOPPING.
Nothing but ERROR is handled. APP-15 records, against the application,
\"shutdown_deadline_exceeded\" when the deadline has passed and
\"resources_still_held\" when a release was refused before it.

A terminal condition of a critical worker reported during the teardown is
APP-18: the failure is recorded, the state does not change and the teardown
goes on. After :STOPPED it is APP-19 and changes nothing.

Teardown runs once. A second call, a call while another thread is tearing
down or starting, or a call on a stopped application waits for that thread
to finish and then finds nothing to do: the request is recorded as APP-13
or APP-16 and no drain, stop or release is repeated. In :NEW, with
START-APPLICATION! never called, it applies APP-08 and then APP-14: there
is nothing to release. That also leaves the application :STOPPED, so a later
START-APPLICATION! on it signals INVALID-LIFECYCLE-TRANSITION.

What it does not do:

- While another thread is inside a start step that does not return, the call
  waits without limit. It waits for the lifecycle mutex that
  START-APPLICATION! holds; the shutdown deadline is set only when the
  starting thread observes the request. REQUEST-STOP! is the call that
  never blocks behind a step.
- After a serious condition that is not an ERROR, or a non-local exit
  (THROW), left START-APPLICATION! or a teardown, the application stays in
  the state it was in. A later STOP-APPLICATION! cleans nothing up and may
  record no row. The record says such a condition ends the process, so the
  state is not repaired here."
  (check-type application application-runtime)
  (%record-stop-request! application t)
  (sb-thread:with-mutex ((application-runtime-mutex application))
    (case (application-runtime-state application)
      ((:running :draining)
       ;; :DRAINING under the lifecycle mutex is APP-10: every other
       ;; teardown holds the mutex until :STOPPED. APP-10 set the deadline.
       (when (eq :running (application-runtime-state application))
         (%set-shutdown-deadline! application))
       (%begin-shutdown! application)
       (%finish! application (%teardown-services! application)))
      (:new
       (%apply-application! application :signal-or-stop)
       (%cleanup! application))))
  (application-state application))
