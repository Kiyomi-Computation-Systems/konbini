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
;;;; The listener, the admission gate and the request drain (work package
;;;; 10) are step 6 of the startup and the first half of the shutdown. The gate
;;;; is made closed and opened in the one step that applies APP-04; it is closed
;;;; in the one step that applies APP-09, or APP-10 for the thread that reports
;;;; it. The lock order is the record mutex, then the gate's own mutex; the gate
;;;; never takes the record mutex. The listener's stop function is called once
;;;; in the application's life, by %STOP-LISTENER!. The event function is called
;;;; (through %EMIT!) only after the record mutex has been released.
;;;;
;;;; The locks cover the deletion participants, enabled or not, and the workers' claim
;;;; gate is the application's state (Phase 3 plan, WP33; %TAKE-LOCKS!, %CLAIM-GATE).
;;;;
;;;; Not here yet, by the Phase 1 plan: the supervisors and workers themselves
;;;; (a service owns them), Koseki first and deletion reconciliation (Phase 3).
;;;;
;;;; Mounts (Phase 2, ADR 0003): startup step 2 validates the mounts of the enabled
;;;; capabilities and composes the route table from their manifests, before any
;;;; service is constructed; step 6 calls the handler factories.

(in-package #:konbini.app)

;;; Recording. The application row, failure and abort lists change only under
;;; the record mutex, so a request from another thread sees a whole state.

(defun %now (application)
  "The time on APPLICATION's clock."
  (funcall (application-runtime-clock application)))

(defun %emit! (application level code &rest fields)
  "Report the event CODE at LEVEL with the property list FIELDS through the
application's event function. The caller holds neither the record mutex nor
the gate's mutex. An ERROR the function signals is not handled."
  (apply (application-runtime-on-event application) level code fields)
  (values))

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
names, in order. A disabled one whose database directory does not exist or cannot be
written has none (ADR 0005, \"Who takes the lock\"): nothing can be written there, and
its directory is not a condition of the start. When that changes while the application
runs, the first opening of the database takes its lock (%CALL-WITH-DELETION-OPENING)."
  (let* ((configuration (application-runtime-configuration application))
         (plan (application-runtime-plan application))
         (disabled (mapcar #'service-spec-name (activation-plan-disabled plan))))
    (dolist (name (plan-lock-names plan))
      (%checkpoint! application tag)
      (let ((path (konbini.lib.config:config-value configuration (database-path-key name))))
        (when (or (not (member name disabled :test #'string=))
                  (konbini.lib.sqlite:database-directory-writable? path))
          (push (handler-case (funcall (application-runtime-lock-function application) path)
                  (konbini.lib.sqlite:database-lock-held ()
                    (%fail! application tag name "database_lock_held"))
                  (error ()
                    (%fail! application tag name "database_lock_unavailable")))
                (application-runtime-locks application)))))))

(defun %worker-settings (configuration)
  "A fresh property list of the four worker keys of CONFIGURATION: three for a
service's supervisor and the limit of its free lease recoveries."
  (list :restart-max (konbini.lib.config:config-value
                      configuration "application.worker.restart-max")
        :restart-window-seconds (konbini.lib.config:config-value
                                 configuration "application.worker.restart-window-seconds")
        :cancel-wait-ms (konbini.lib.config:config-value
                         configuration "application.worker.cancel-wait-ms")
        :max-free-recoveries (konbini.lib.config:config-value
                              configuration "application.worker.max-free-recoveries")))

(defun %worker-reporter (application name)
  "The report function of the service NAME: a function of three arguments, an
event, a worker name and whether the worker is critical, that calls
REPORT-WORKER-EVENT!. Called from a supervisor's ON-EVENT, it passes on the
supervisor's reason. It returns no value."
  (lambda (event worker-name critical?)
    (report-worker-event! application name event worker-name critical?
                          konbini.lib.lifecycle:*worker-event-reason*)))

(defun %claim-gate (application)
  "The work-claim gate of APPLICATION, :CLAIMS-OPEN? of a constructor: a function of no
argument that is true while APPLICATION is :RUNNING. The state is the gate, so it opens in
the one step that applies APP-04 and closes in the one that applies APP-09, or APP-10,
for every worker of every service and before any service drains (ADR 0007, \"Drain and
leased work\")."
  (lambda () (eq :running (application-state application))))

(defun %service-logger (on-event name)
  "The log function of the service NAME: a function of one argument, a
KONBINI.LIB.LOGGING event, that reports it through ON-EVENT, an event function as
MAKE-APPLICATION takes it, with the field \"service\" NAME first. A field \"service\" of the
event's own is dropped, so that a service cannot name another. The sink stamps
the line with its own time. An event with one of the application's own codes is an
EVENT-CODE-RESERVED (MD-LIF-91). It returns no value."
  (lambda (event)
    (check-type event konbini.lib.logging:event)
    (when (application-event-code? (konbini.lib.logging:event-code event))
      (error 'event-code-reserved :service name
                                  :code (konbini.lib.logging:event-code event)))
    (apply on-event
           (konbini.lib.logging:event-level event)
           (konbini.lib.logging:event-code event)
           "service" name
           (mappend (lambda (field)
                      (if (string= (car field) "service")
                          '()
                          (list (car field) (cdr field))))
                    (konbini.lib.logging:event-fields event)))
    (values)))

(defun %construct-service (spec configuration
                           &key generation clock jitter report-worker-event wall-clock
                             random-octets on-event claims-open? deletion-participants
                             purge-participant)
  "The value the constructor of SPEC returns, called as MAKE-SERVICE-SPEC says, with
its slice of CONFIGURATION. The one call of a constructor: `serve` makes it for each
enabled service, and an operator command of a service for its own. An ERROR of the
constructor is not handled, and NIL, which is no service, is returned."
  (let ((name (service-spec-name spec)))
    (funcall (service-spec-constructor spec)
             :name name
             :configuration (konbini.lib.config:config-slice configuration name)
             :process-generation generation
             :clock clock
             :worker-settings (%worker-settings configuration)
             :jitter jitter
             :report-worker-event report-worker-event
             :wall-clock wall-clock
             :random-octets random-octets
             :log-event (%service-logger on-event name)
             :claims-open? claims-open?
             :deletion-participants deletion-participants
             :purge-participant purge-participant)))

(defun %construct-services! (application tag)
  "Startup step 3, after APP-01: construct each enabled service in start
order and enter it in the registry."
  (let ((configuration (application-runtime-configuration application)))
    (dolist (spec (activation-plan-enabled (application-runtime-plan application)))
      (%checkpoint! application tag)
      (let* ((name (service-spec-name spec))
             (service (handler-case
                          (%construct-service
                           spec configuration
                           :generation (application-runtime-generation application)
                           :clock (application-runtime-clock application)
                           :jitter (application-runtime-jitter application)
                           :report-worker-event (%worker-reporter application name)
                           :wall-clock (application-runtime-wall-clock application)
                           :random-octets (application-runtime-random-octets application)
                           :on-event (application-runtime-on-event application)
                           :claims-open? (%claim-gate application)
                           :deletion-participants (participant-identifiers
                                                   (application-runtime-profile application))
                           :purge-participant (make-participant-port application))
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

(defun %take-authenticator! (application tag entry)
  "Startup step 5, right after the service ENTRY has started: when it is the one
that authenticates, ask its specification's AUTHENTICATOR for the function and
keep it. One that signals an ERROR, or answers no function, ends the startup
with \"authenticator_failed\" against the service; the event names the type of what
it signalled and nothing else of it."
  (let ((name (service-runtime-name entry)))
    (when (equal name (application-runtime-authenticating-service application))
      (let ((function (handler-case (funcall (service-spec-authenticator
                                              (service-runtime-spec entry))
                                             (service-runtime-service entry))
                        (error (condition)
                          (%refuse-start! application tag "authenticator_failed" name
                                          "The function of :AUTHENTICATOR signalled an error."
                                          "condition" (%condition-type condition))))))
        (unless (functionp function)
          (%refuse-start! application tag "authenticator_failed" name
                          "The function of :AUTHENTICATOR answered no function."))
        (sb-thread:with-mutex ((application-runtime-record-mutex application))
          (setf (application-runtime-service-authenticator application) function)))))
  (values))

(defun %report-unknown-subjects! (application counts)
  "The event \"unknown_subject_data\" when a participant of COUNTS, (PARTICIPANT . NUMBER), holds data of
subjects that the service with the tombstones does not know: the number for each, and no subject (ADR 0012)."
  (when (some (lambda (count) (plusp (cdr count))) counts)
    (%emit! application :warn "unknown_subject_data"
            "subjects" (%joined (mapcar (lambda (count) (format nil "~A=~D" (car count) (cdr count)))
                                        counts)))))

(alexandria:define-constant +repair-actions+
    '((:readmitted . "readmitted") (:tombstone-recorded . "tombstone_recorded") (:purged . "purged"))
  :test #'equal
  :documentation "What \"deletion_repaired\" says for each ACTION of an ON-REPAIR (reconciliation.lisp).")

(defun %report-repair! (application action participant operation)
  "The event \"deletion_repaired\": an ON-REPAIR. It is told no subject, so it holds none."
  (apply #'%emit! application :info "deletion_repaired"
         "action" (cdr (assoc action +repair-actions+)) "operation_id" operation
         (and participant (list "participant" participant))))

(defun %report-repairs! (application readmitted tombstones purged)
  "The event \"deletions_reconciled\": an ON-SUMMARY, which is called only when something was repaired."
  (%emit! application :info "deletions_reconciled"
          "readmitted" readmitted "tombstones_recorded" tombstones "purged" purged))

(defun %reconcile-deletions! (application tag entry)
  "Startup step 5, when the service of ENTRY has the reconciliation port: RECONCILE-AT-START!, after it has
started and before any other service does (ADR 0007, \"Deletion reconciliation at startup\"). A failure
ends the startup with \"deletion_reconciliation_failed\" against the service whose database could not be
reconciled, a participant's or that of ENTRY; the event says the participant's identifier and the word of the
cause. Each repair is an event, and their numbers one more."
  (let ((spec (service-runtime-spec entry))
        (participants (profile-participants (application-runtime-profile application))))
    (when (service-spec-reconciliation spec)
      (multiple-value-bind (outcome participant reason)
          (reconcile-at-start! spec (service-runtime-service entry)
                               :participants participants
                               :configuration (application-runtime-configuration application)
                               :checkpoint (lambda () (%checkpoint! application tag))
                               :on-unknown (lambda (counts)
                                             (%report-unknown-subjects! application counts))
                               :on-repair (lambda (action participant operation)
                                            (%report-repair! application action participant operation))
                               :on-summary (lambda (readmitted tombstones purged)
                                             (%report-repairs! application readmitted tombstones purged)))
        (when (eq :failed outcome)
          (let ((failed (find participant participants
                              :key #'service-spec-deletion-participant :test #'equal)))
            (apply #'%refuse-start! application tag "deletion_reconciliation_failed"
                   (service-spec-name (or failed spec))
                   "The reconciliation of deletions did not finish."
                   (append (and participant (list "participant" participant))
                           (list "detail" reason)))))))))

(defun %start-services! (application tag)
  "Startup step 5, after APP-03: start each service in order, take the
authenticator of the one that has it, and reconcile the deletions right after the
one that has the tombstones."
  (dolist (entry (reverse (application-runtime-registry application)))
    (%checkpoint! application tag)
    (%apply-service! entry :start-service)
    (%run-step! application tag entry :start
                (lambda ()
                  (konbini.lib.lifecycle:start-service!
                   (service-runtime-service entry) (%startup-context application)
                   (service-runtime-ledger entry))))
    (%apply-service! entry :start-completes)
    (%take-authenticator! application tag entry)
    (%reconcile-deletions! application tag entry)))

(defun %collect-readiness! (application tag)
  "Startup step 6, the initial readiness report: ask each service for its
health, in order, with the startup context. A service that is not ready, or
whose health signals, ends the startup."
  (dolist (entry (reverse (application-runtime-registry application)))
    (%checkpoint! application tag)
    (unless (handler-case (konbini.lib.lifecycle:health-ready?
                           (konbini.lib.lifecycle:service-health
                            (service-runtime-service entry) (%startup-context application)))
              (error () nil))
      (%apply-service! entry :readiness-check-failure)
      (setf (service-runtime-reason entry) "not_ready")
      (%fail! application tag (service-runtime-name entry) "not_ready"))))

(defun %refuse-start! (application tag reason component report &rest fields)
  "End the startup with REASON, \"mounts_invalid\", \"routes_invalid\",
\"openapi_invalid\", \"problems_invalid\", \"authenticators_invalid\",
\"authenticator_failed\" or \"deletion_reconciliation_failed\", recorded against COMPONENT, \"application\" or a service's name. The log gets the event
\"startup_refused\" with the component, the reason and REPORT, a string that
names a capability or an operation and never a mount's text. FIELDS, a property
list, are added to it: \"key\", the name of the configuration key the refusal is
about (ADR 0009: a validation error names the key), never the key's value, or
\"condition\", the type of a condition, never its report; or \"participant\", a
deletion participant's identifier, and \"detail\", a fixed word."
  (apply #'%emit! application :error "startup_refused"
         "component" component "reason" reason "report" report
         fields)
  (%fail! application tag component reason))

(defun %find-authenticating-service! (application tag)
  "Startup step 2: keep the name of the enabled service that authenticates, or
NIL. Two of them end the startup with \"authenticators_invalid\" against
\"application\"; the report names both."
  (let ((spec (handler-case (plan-authenticating-service (application-runtime-plan application))
                (multiple-authenticators (condition)
                  (%refuse-start! application tag "authenticators_invalid" "application"
                                  (princ-to-string condition))))))
    (sb-thread:with-mutex ((application-runtime-record-mutex application))
      (setf (application-runtime-authenticating-service application)
            (and spec (service-spec-name spec)))))
  (values))

(defun %read-manifests! (application tag entries function-of &optional (label "capability"))
  "The manifests of ENTRIES, the (CAPABILITY-SPEC . SERVICE-SPEC) of the enabled
services, as conses (CAPABILITY-ID . ROUTE-MANIFEST): what the function that
FUNCTION-OF answers for the CAPABILITY-SPEC gives. A manifest function that
signals an ERROR, or data the library refuses, ends the startup with
\"routes_invalid\" against the capability's service; the report is the
library's with LABEL and the capability's name in front, or says that the function
signalled and nothing of the condition."
  (mapcar (lambda (entry)
            (%checkpoint! application tag)
            (let* ((capability (car entry))
                   (name (service-spec-name (cdr entry)))
                   (prefix (format nil "~A ~A" label (capability-spec-name capability))))
              (cons (capability-spec-id capability)
                    (handler-case (read-route-manifest
                                   (funcall (funcall function-of capability)))
                      (http-surface-error (condition)
                        (%refuse-start! application tag "routes_invalid" name
                                        (format nil "~A: ~A" prefix condition)))
                      (error ()
                        (%refuse-start! application tag "routes_invalid" name
                                        (format nil "~A: the manifest function signalled an error"
                                                prefix)))))))
          entries))

(defun %read-catalog! (application tag)
  "Startup step 2: read the problem catalog, before anything listens. One the
library refuses, or that lacks a code the application answers with, ends the
start with \"problems_invalid\" against \"application\"."
  (multiple-value-bind (catalog report)
      (read-application-catalog (application-runtime-problems application))
    (unless catalog
      (%refuse-start! application tag "problems_invalid" "application" report))
    (setf (application-runtime-catalog application) catalog))
  (values))

(defun %compose-routes! (application tag)
  "Startup step 2, after the locks and before any construction: validate the
configured mount of each capability of the enabled services, and of the
administration capability when one of them contributes a group (all nine rules of
ADR 0003, \"Mount validation\", VALIDATE-CAPABILITY-MOUNTS), read each manifest,
the administrative ones after the others, and compose the route table. The
COMPOSITION is kept on APPLICATION. A refusal (HTTP-SURFACE-ERROR) ends the startup: a mount's as \"mounts_invalid\" (its event
names the configuration key), a manifest's or the composition's as
\"routes_invalid\" (%REFUSE-START!). A configuration with no key for a capability
of the profile, one not assembled for this profile, ends it as
\"invalid_activation\" against \"application\", as at step 1. Nothing has been
constructed."
  (let* ((specs (activation-plan-enabled (application-runtime-plan application)))
         (configuration (application-runtime-configuration application))
         (entries (mounted-capabilities specs))
         (mounts (handler-case (validate-capability-mounts
                                specs (lambda (key)
                                        (handler-case
                                            (konbini.lib.config:config-value configuration key)
                                          (error ()
                                            (%fail! application tag "application"
                                                    "invalid_activation")))))
                   (http-surface-error (condition)
                     (let ((key (refusal-mount-key condition)))
                       (apply #'%refuse-start! application tag "mounts_invalid"
                              (refusal-owner condition specs) (princ-to-string condition)
                              (and key (list "key" key)))))))
         (manifests (%read-manifests! application tag entries #'capability-spec-manifest))
         (groups (%read-manifests! application tag (contributing-capabilities entries)
                                   #'%group-manifest-function
                                   "the administration group of capability"))
         (table (handler-case (compose-route-table
                               mounts manifests
                               :groups groups :administration +administration-capability+)
                  (http-surface-error (condition)
                    (%refuse-start! application tag "routes_invalid"
                                     (refusal-owner condition specs (append manifests groups))
                                     (princ-to-string condition))))))
    (setf (application-runtime-composition application)
          (%make-composition :table table :mounts mounts :capabilities entries))
    (values)))

(defun %masked-pointer (pointer mounts)
  "POINTER, of a composed document, with the mount of MOUNTS, a MOUNT-MAP, that
begins its path written {mount}: a report holds no mount's text. A mount is
matched only as whole segments directly after \"/paths/\", the longest one
where several are."
  (let ((start (length "/paths/")))
    (flet ((escaped (entry)
             (format nil "~{~A~^~~1~}" (uiop:split-string (cdr entry) :separator "/")))
           (begins? (mount)
             (let ((end (+ start (length mount))))
               (and (<= end (length pointer))
                    (string= mount pointer :start2 start :end2 end)
                    (or (= end (length pointer))
                        (char= #\/ (char pointer end))
                        (eql end (search "~1" pointer :start2 end)))))))
      (let ((found (and (uiop:string-prefix-p "/paths/" pointer)
                        (reduce (lambda (best mount)
                                  (if (and (begins? mount) (> (length mount) (length best)))
                                      mount
                                      best))
                                (mapcar #'escaped (mount-map-entries mounts))
                                :initial-value ""))))
        (if (plusp (length found))
            (concatenate 'string "/paths/{mount}" (subseq pointer (+ start (length found))))
            pointer)))))

(defun %capability-owner (capability entries)
  "The name of the service of the capability named CAPABILITY, a string or
NIL, among ENTRIES, the (CAPABILITY-SPEC . SERVICE-SPEC) of the enabled
services; else \"application\"."
  (let ((entry (and capability
                    (find capability entries
                          :key (lambda (entry) (capability-spec-name (car entry)))
                          :test #'string=))))
    (if entry (service-spec-name (cdr entry)) "application")))

(defun %refuse-comparison-start! (application tag condition entries)
  "Refuse the start for CONDITION, a COMPARISON-FAILED, naming the operation
and no path."
  (let* ((triple (comparison-failed-triple condition))
         (id (and triple (triple-operation-id triple))))
    (%refuse-start! application tag "openapi_invalid"
                    (%capability-owner (and id (subseq id 0 (position #\. id))) entries)
                    (format nil "~(~A~)~@[ for ~A ~A~]" (comparison-failed-reason condition)
                            (and triple (triple-method triple)) id))))

(defun %compose-document! (application tag)
  "Startup step 2, right after %COMPOSE-ROUTES! and before anything is
constructed or listens (ADR 0008, \"Composition and boot contract\"): check the
base and the fragment of each capability of the enabled services, compose them
with the mounts and the route table, compare the route table and the
application's own routes with the composed document, and keep its canonical
octets and digest on APPLICATION, and in place of the shared problem catalog the
one with the services' own problems. Nothing is read or composed again. A refusal
ends the startup as \"openapi_invalid\", against the service of the capability at
fault, else \"application\"; the report names the fault and a pointer or an
operation, and no mount's text."
  (let* ((composition (application-runtime-composition application))
         (entries (composition-capabilities composition))
         (table (composition-table composition))
         (mounts (composition-mounts composition)))
    (handler-case
        (multiple-value-bind (document catalog)
            (%composed-document
             (application-runtime-base application) entries mounts table
             (application-runtime-build-version application)
             (application-runtime-catalog application)
             :checkpoint (lambda () (%checkpoint! application tag)))
          (let ((publication (%make-publication
                              (sb-ext:string-to-octets (canonical-json document)
                                                       :external-format :utf-8)
                              (format nil "\"~A\"" (canonical-digest document)))))
            (sb-thread:with-mutex ((application-runtime-record-mutex application))
              (setf (application-runtime-publication application) publication
                    (application-runtime-catalog application) catalog))))
      (profile-documents-invalid (condition)
        (%refuse-start! application tag "openapi_invalid"
                        (or (profile-documents-invalid-service condition) "application")
                        (princ-to-string condition)))
      (composition-failed (condition)
        (%refuse-start! application tag "openapi_invalid"
                        (%capability-owner (composition-failed-capability condition) entries)
                        (format nil "~(~A~) at ~S~@[: ~A~]" (composition-failed-reason condition)
                                (%masked-pointer (composition-failed-pointer condition)
                                                 mounts)
                                ;; a code and two names of services: no mount
                                (and (eq :duplicate-problem-code
                                         (composition-failed-reason condition))
                                     (composition-failed-detail condition)))))
      (comparison-failed (condition)
        (%refuse-comparison-start! application tag condition entries))
      (canonical-unwritable ()
        (%refuse-start! application tag "openapi_invalid" "application"
                        "the document cannot be written")))
    (values)))

(defun %make-stages! (application tag entry route)
  "The OPERATION-STAGES of ROUTE, an operation of the service ENTRY:
its handler factory is called with the service's value and a fresh context, the
property list that MAKE-SERVICE-SPEC documents. A factory that signals an ERROR,
answers no OPERATION-STAGES, answers some whose budget or idempotency gate is not what
the manifest declares (OPERATION-STAGES-FAULT), or some that ask for the private value in a service
that does not authenticate (%CHECK-PRIVATE-VALUE), ends the startup with \"routes_invalid\"
against the service; the report names the operation and nothing of the
condition."
  (let* ((name (service-runtime-name entry))
         (operation (route-operation route))
         (context (list :url-builder (make-capability-url-builder (route-mount route))
                        :cursor-key (application-runtime-cursor-key application)
                        :wall-clock (application-runtime-wall-clock application)))
         (stages (handler-case (funcall (operation-handler-factory operation)
                                        (service-runtime-service entry) context)
                   (error ()
                     (%refuse-start! application tag "routes_invalid" name
                                     (format nil
                                             "operation ~A: the handler factory signalled an error"
                                             (operation-id operation)))))))
    (unless (operation-stages? stages)
      (%refuse-start! application tag "routes_invalid" name
                      (format nil
                              "operation ~A: the handler factory answered no operation stages"
                              (operation-id operation))))
    (let ((fault (operation-stages-fault operation stages)))
      (when fault
        (%refuse-start! application tag "routes_invalid" name
                        (format nil "operation ~A: ~A" (operation-id operation)
                                (ecase fault
                                  (:budget-mismatch
                                   "its stages and its manifest differ about a budget")
                                  (:key-without-gate
                                   "it takes an idempotency key and its stages have no gate")
                                  (:gate-without-key
                                   "its stages have an idempotency gate and it takes no key"))))))
    (handler-case (%check-private-value name (operation-id operation) stages
                                        (application-runtime-authenticating-service application))
      (private-value-misplaced (condition)
        (%refuse-start! application tag "routes_invalid" name (princ-to-string condition))))
    stages))

(defun %bind-route-handlers! (application tag)
  "Startup step 6, after the readiness report: call the handler factory of every
operation of the composed route table once, service by service in construction
order, capability by capability and operation by operation in the order of
the table, those of its administration group among them, since a group's routes
are of the capability that contributes it, and keep the table with, for each of
its routes, the stages the factory answered and the name of the service that owns it. A factory that
signals an ERROR, or answers no OPERATION-STAGES that fit the operation, ends the
startup with \"routes_invalid\" against its service."
  (let* ((composition (application-runtime-composition application))
         (table (composition-table composition))
         (routes (route-table-routes table))
         (stages (make-hash-table :test 'eq)))
    (dolist (entry (reverse (application-runtime-registry application)))
      (%checkpoint! application tag)
      (dolist (capability (service-spec-capabilities (service-runtime-spec entry)))
        (dolist (route routes)
          (when (eq (route-capability route) (capability-spec-id capability))
            (setf (gethash route stages)
                  (cons (%make-stages! application tag entry route)
                        (service-runtime-name entry)))))))
    (sb-thread:with-mutex ((application-runtime-record-mutex application))
      (setf (application-runtime-route-table application) table
            (application-runtime-route-stages application) stages))
    (values)))

(defun %make-gate! (application)
  "Startup step 6: make the admission gate, closed, with the limit of
application.request.max-in-flight."
  (let ((gate (make-admission-gate
               (konbini.lib.config:config-value (application-runtime-configuration application)
                                                "application.request.max-in-flight"))))
    (sb-thread:with-mutex ((application-runtime-record-mutex application))
      (setf (application-runtime-gate application) gate))
    (values)))

(defun %make-request-rules! (application)
  "Startup step 6: read once and keep on APPLICATION what the request stages
need: the trusted proxies of ADR 0014, parsed, whether plain HTTP is allowed,
and the rate limiter of ADR 0003."
  (let* ((configuration (application-runtime-configuration application))
         (trusted (parse-trusted-addresses
                   (konbini.lib.config:config-value configuration
                                                    "application.proxy.trusted-addresses")))
         (allow? (konbini.lib.config:config-true? configuration
                                                  "application.transport.allow-insecure"))
         (limiter (make-rate-limiter
                   (konbini.lib.config:config-value
                    configuration "application.rate-limit.requests-per-minute"))))
    (sb-thread:with-mutex ((application-runtime-record-mutex application))
      (setf (application-runtime-trusted-addresses application) trusted
            (application-runtime-allow-insecure? application) allow?
            (application-runtime-rate-limiter application) limiter))
    (values)))

(defun %listener-settings (application)
  "A fresh property list of the four application.listener keys, for the listen
function."
  (let ((configuration (application-runtime-configuration application)))
    (list :address (konbini.lib.config:config-value configuration "application.listener.address")
          :port (konbini.lib.config:config-value configuration "application.listener.port")
          :max-threads (konbini.lib.config:config-value
                        configuration "application.listener.max-threads")
          :io-timeout-seconds (konbini.lib.config:config-value
                               configuration "application.listener.io-timeout-seconds"))))

(defun %bind-listener! (application tag)
  "Startup step 6, after a checkpoint: call the listen function with the handler,
the settings and the startup context, and keep the stop function it returns.
OPERATION-ABORTED ends the start as an abort and OPERATION-DEADLINE-EXCEEDED as
the deadline; any other ERROR, and an answer that is not a function, are
\"listener_bind_failed\" against \"application\"."
  (%checkpoint! application tag)
  (multiple-value-bind (stop outcome)
      (handler-case
          (values (funcall (application-runtime-listen-function application)
                           (lambda (arrival) (handle-arrival! application arrival))
                           (%listener-settings application)
                           (%startup-context application))
                  nil)
        (konbini.lib.lifecycle:operation-aborted () (values nil :abort))
        (konbini.lib.lifecycle:operation-deadline-exceeded () (values nil :deadline))
        (error () (values nil :fail)))
    (case outcome
      (:abort (throw tag :abort))
      (:deadline (throw tag :deadline)))
    (unless (and (eq outcome nil) (functionp stop))
      (%fail! application tag "application" "listener_bind_failed"))
    (sb-thread:with-mutex ((application-runtime-record-mutex application))
      (setf (application-runtime-listener-stop application) stop))
    (values)))

(defun %publish-running! (application tag)
  "APP-04, unless a terminal condition, the shutdown request or the startup
deadline came first, and the opening of the gate. The look, the row and the
opening are one step: a request cannot fall between them, so no request is
admitted before :RUNNING and none is refused after it."
  (let ((interruption
          (sb-thread:with-mutex ((application-runtime-record-mutex application))
            (or (%interruption application)
                (progn (%apply-application-events! application '(:startup-completes))
                       (open-admission-gate! (application-runtime-gate application))
                       nil)))))
    (when interruption
      (throw tag interruption))))

(defun %startup-cursor-key (application tag configuration)
  "The CURSOR-KEY of a start of APPLICATION: of the secret that CONFIGURATION
holds for application.cursor-key-ref, which assembly has judged, or of 32
random octets."
  (let ((handle (konbini.lib.config:config-value configuration "application.cursor-key-ref")))
    (if handle
        (make-cursor-key (secret-key-octets (konbini.lib.config:reveal-secret handle)))
        (handler-case (make-cursor-key
                       (funcall (application-runtime-random-octets application) 32))
          (error () (%fail! application tag "application" "random_source_unavailable"))))))

(defun %startup-steps! (application tag began-ms)
  "Steps 1 to 6 of the startup. A failure, an abort or a deadline leaves
through a throw to TAG. The startup deadline is BEGAN-MS, or the clock now,
plus application.startup.deadline-ms."
  (let ((configuration (application-runtime-configuration application))
        (profile (application-runtime-profile application)))
    ;; Step 1
    (setf (application-runtime-startup-deadline-ms application)
          (+ (or began-ms (%now application))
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
    ;; The key that signs this start's cursors (ADR 0003, "Cursor properties").
    ;; From application.cursor-key-ref, so that a cursor outlives its process;
    ;; unset, a fresh key each start. It is never reported.
    (setf (application-runtime-cursor-key application)
          (%startup-cursor-key application tag configuration))
    ;; Step 2
    (%checkpoint! application tag)
    (%find-authenticating-service! application tag)
    (%read-catalog! application tag)
    (%take-locks! application tag)
    (%compose-routes! application tag)
    (%compose-document! application tag)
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
    (%bind-route-handlers! application tag)
    (%make-gate! application)
    (%make-request-rules! application)
    (%bind-listener! application tag)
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

(defun %wait-for-openings! (application entry)
  "Wait until no deletion opening is in progress on the database of the service ENTRY, or
until the shutdown deadline: \"that participant's shutdown waits for it like any service
operation in flight\" (ADR 0007, \"Drain and leased work\"). None begins once the service
is not :RUNNING. One that outlasts the deadline is a handle of the service that nothing
releases, :DELETION-OPENING, so the stop is not complete (SVC-16)."
  (unless (wait-for-admitted-requests! (service-runtime-openings entry)
                                       (application-runtime-clock application)
                                       (application-runtime-shutdown-deadline-ms application))
    (konbini.lib.lifecycle:record-handle!
     (service-runtime-ledger entry) :deletion-opening
     (lambda () (error 'konbini.lib.lifecycle:handle-still-held)))))

(defun %teardown-service! (application entry)
  "One service's turn of the teardown: drain, wait for the deletion openings on
its database, stop, then release its ledger under the shutdown deadline. A
drain error of a service that SVC-09 moved to :DRAINING is recorded at once
(SVC-14); for any other state the table has no row for it, and it is recorded
once the service is stopping."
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
    (%wait-for-openings! application entry)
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

(defun %gate-of (application)
  "The admission gate of APPLICATION, or NIL before startup made it, read
under the record mutex."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (application-runtime-gate application)))

(defun %stop-listener! (application)
  "Stop the bound listener, if there is one and its stop function was not
called yet: it is called exactly once in the application's life, with an
operation context of the shutdown deadline. An answer of NIL, or an ERROR,
records (\"application\" . \"listener_stop_failed\"), applies APP-12, keeps the
failure for %FINISH! and reports the event. It stops nothing else: no request,
no thread, no connection is forced."
  (let ((stop (sb-thread:with-mutex ((application-runtime-record-mutex application))
                (unless (application-runtime-listener-stop-called? application)
                  (setf (application-runtime-listener-stop-called? application) t)
                  (application-runtime-listener-stop application)))))
    (when stop
      (unless (handler-case
                  (and (funcall stop (%operation-context
                                      application
                                      (application-runtime-shutdown-deadline-ms application)
                                      (constantly nil)))
                       t)
                (error () nil))
        (sb-thread:with-mutex ((application-runtime-record-mutex application))
          (setf (application-runtime-listener-stop-failed? application) t)
          (push (cons "application" "listener_stop_failed")
                (application-runtime-failures application))
          (%apply-application-events! application '(:failure)))
        (%emit! application :error "listener_stop_failed"))))
  (values))

(defun %finish! (application every-turn?)
  "APP-14 when EVERY-TURN?, every ledger is empty, no request is in flight and
the listener stopped; else APP-15, with the reason \"shutdown_deadline_exceeded\"
when the deadline has passed and \"resources_still_held\" when something was
still held before it. The application's own entry of the final report, the
kinds :REQUESTS and :LISTENER, is set here."
  (let* ((kinds (append (and (plusp (application-in-flight application)) (list :requests))
                        (and (application-runtime-listener-stop-failed? application)
                             (list :listener))))
         (complete? (and every-turn?
                         (null kinds)
                         (every (lambda (entry)
                                  (null (konbini.lib.lifecycle:ledger-held-kinds
                                         (service-runtime-ledger entry))))
                                (application-runtime-registry application)))))
    (sb-thread:with-mutex ((application-runtime-record-mutex application))
      (setf (application-runtime-unreleased-kinds application) kinds))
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
  "The cleanup of APP-07 or APP-08: set the shutdown deadline, stop the
listener if one was bound (the gate was never opened), tear the registry down
and apply APP-14 or APP-15."
  (%set-shutdown-deadline! application)
  (%stop-listener! application)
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
    (sb-thread:condition-broadcast (application-runtime-stop-queue application))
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
- :RUNNING: nothing more happens until STOP-APPLICATION! is called: the
  gate stays open and requests are still admitted, and the listener is not
  stopped. A thread blocked in WAIT-FOR-STOP-REQUEST! is woken;
- :FAILED, :DRAINING or :STOPPING: APP-13 is recorded (also in :DRAINING
  after APP-10: the request is recorded, and STOP-APPLICATION! still
  continues that shutdown);
- :STOPPED: APP-16 is recorded.

A request on an application that START-APPLICATION! has not been called on
makes a later START-APPLICATION! apply APP-08 from :NEW. Whatever the state,
it wakes every thread in WAIT-FOR-STOP-REQUEST! and it never calls the
listener's stop function: STOP-APPLICATION!, or the cleanup of a start,
does."
  (check-type application application-runtime)
  (%record-stop-request! application nil))

(defun %apply-worker-terminal! (application entry)
  "Apply the critical terminal condition of a worker of the service ENTRY, by
the state of APPLICATION. The caller holds the record mutex."
  (%apply-terminal! application
                    (cons (service-runtime-name entry) "worker_restart_budget_exhausted")
                    nil))

(defun %apply-terminal! (application failure rowless?)
  "Apply a terminal condition with the failure FAILURE, (COMPONENT . REASON),
by the state of APPLICATION. The caller holds the record mutex. APP-10 closes
the gate and wakes the waiters for the shutdown request in the same step. In
a state the table has no row for, INVALID-LIFECYCLE-TRANSITION is signalled,
unless ROWLESS?: then FAILURE is recorded and the shutdown request is set."
  (let ((state (application-runtime-state application)))
    (case state
      (:running
       ;; APP-10: the failure, and the shutdown request, as REQUEST-STOP! sets
       ;; it. The teardown is the next STOP-APPLICATION!'s.
       (%apply-application-events! application '(:worker-terminal-condition))
       (push failure (application-runtime-failures application))
       ;; The first transition that enters :DRAINING sets the deadline.
       (%set-shutdown-deadline! application)
       (setf (application-runtime-stop-requested? application) t
             (application-runtime-worker-shutdown-pending? application) t)
       ;; No request is admitted from APP-10 on: the gate closes in this step.
       ;; Lock order: the record mutex, which the caller holds, then the gate's.
       (let ((gate (application-runtime-gate application)))
         (when gate
           (close-admission-gate! gate)))
       (sb-thread:condition-broadcast (application-runtime-stop-queue application)))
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
       (cond (rowless?
              (push failure (application-runtime-failures application))
              (setf (application-runtime-stop-requested? application) t)
              (sb-thread:condition-broadcast (application-runtime-stop-queue application)))
             (t
              (konbini.lib.lifecycle:application-transition
               state :worker-terminal-condition)))))
    (values)))

(defun %worker-reason-text (reason)
  "The text a log line holds for REASON, a supervisor's reason keyword."
  (ecase reason
    (:error "error")
    (:exited "exited")
    (:stalled "stalled")
    (:restart-budget-exhausted "restart_budget_exhausted")
    (:stall-outlasted-cancel-wait "stall_outlasted_cancel_wait")))

(defun report-worker-event! (application service-name event worker-name critical?
                             &optional reason)
  "Report an event of a worker of the service SERVICE-NAME to APPLICATION and
return no value. It is safe from any thread, takes the record mutex and no
other, runs no protocol method and no teardown, and never waits for a start or
a teardown in progress. A service's supervisor calls it through the report
function that MAKE-SERVICE-SPEC says its constructor receives.

EVENT is :WORKER-FAILURE (a worker crashed, stalled, or exhausted its restart
budget: only the service's health observation changes) or :WORKER-TERMINAL (a
worker exhausted its restart budget, or stayed stalled for the cancel wait).
WORKER-NAME is a string; CRITICAL? is true for a readiness-critical worker.
REASON is why, one of the keywords of *WORKER-EVENT-REASON* of
konbini.lib.lifecycle, or NIL when the caller knows none.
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
  INVALID-LIFECYCLE-TRANSITION propagates.

APP-10 also closes the admission gate in that same step, so no request is
admitted from then on, and wakes every WAIT-FOR-STOP-REQUEST!.

An accepted report, in any state, is then reported through the application's
event function, after the mutex was released: :WARN \"worker_failure\" for
:WORKER-FAILURE and :ERROR \"worker_terminal\" for :WORKER-TERMINAL, with the
fields \"service\", \"worker\", \"critical\" (:TRUE or :FALSE) and, when REASON
is given, \"reason\", its name with underscores. A refused report
(an error above) reports nothing."
  (check-type application application-runtime)
  (check-type service-name string)
  (check-type event keyword)
  (check-type worker-name string)
  (check-type critical? boolean)
  (check-type reason (member nil :error :exited :stalled :restart-budget-exhausted
                             :stall-outlasted-cancel-wait))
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
  ;; Reported once the mutex is released, and only for a report that was
  ;; accepted: an ERROR above leaves before this.
  (let ((fields (list* "service" service-name "worker" worker-name
                       "critical" (if critical? :true :false)
                       (and reason (list "reason" (%worker-reason-text reason))))))
    (if (eq event :worker-failure)
        (apply #'%emit! application :warn "worker_failure" fields)
        (apply #'%emit! application :error "worker_terminal" fields)))
  (values))

(defun report-thread-failure! (application)
  "Report to APPLICATION that a thread of the process failed with an ERROR
that nothing handled (a supervisor's ticking thread, the listener's accepting
thread, any other thread that is not a request's or a worker's own boundary),
and return no value. It is safe from any thread but the failed one's failure
hook: an ordinary thread calls it. It takes the record mutex and no other,
and runs no teardown.

The state tables have no event for it. It is applied as a critical worker's
terminal condition is (REPORT-WORKER-EVENT!), with the failure
(\"application\" . \"thread_failed\") in place of the service's:

- :RUNNING, APP-10: the application is :DRAINING, the gate is closed, the
  shutdown deadline is set and every WAIT-FOR-STOP-REQUEST! wakes; the next
  STOP-APPLICATION! carries the shutdown out and the exit status is nonzero.
- :STARTING: the starting thread applies APP-17 and APP-07 at its next look.
- :DRAINING, :STOPPING, APP-18: the failure is recorded and the teardown
  goes on.
- :STOPPED, APP-19: the row only.
- any other state (no START-APPLICATION! yet, or its first steps): the
  failure is recorded and the shutdown request is set as REQUEST-STOP! sets
  it. No row is applied, so the rows alone may give the exit status 0:
  `serve` exits nonzero whenever a thread failed.

The event \"shutdown_started\" of a shutdown that this call began (APP-10)
has the cause \"thread_failed\"."
  (check-type application application-runtime)
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    ;; The cause of a shutdown is what began it: APP-10 from :RUNNING.
    (when (eq :running (application-runtime-state application))
      (setf (application-runtime-thread-failed? application) t))
    (%apply-terminal! application (cons "application" "thread_failed") t))
  (values))

(defun wait-for-stop-request! (application)
  "Block the calling thread until the shutdown request of APPLICATION is set,
and return no value: at once when it is already set. The request is set by
REQUEST-STOP!, by STOP-APPLICATION!, and by a readiness-critical worker's
terminal condition in :RUNNING (APP-10). It waits on a wait queue of the
record mutex, which every one of those wakes; it reads no clock and has no
timeout. `serve` calls it between START-APPLICATION! and STOP-APPLICATION!.
Safe from any thread."
  (check-type application application-runtime)
  (let ((mutex (application-runtime-record-mutex application)))
    (sb-thread:with-mutex (mutex)
      (nlet wait ()
        (unless (application-runtime-stop-requested? application)
          (sb-thread:condition-wait (application-runtime-stop-queue application) mutex)
          (wait)))))
  (values))

(defun %lock-bound-ms (application)
  "When a call that waits for the lifecycle mutex of APPLICATION gives up, on
its clock, or NIL while there is no such time: the shutdown deadline once it is
set. Before that, and only while the application has not finished starting, the
startup deadline plus application.shutdown.grace-ms, the latest at which a start
that observes its context has ended and cleaned up.

The state and the deadlines are read together under the record mutex, not the
lifecycle mutex. APP-04 is applied under the record mutex, in one step with a
look at the startup deadline (%PUBLISH-RUNNING!), so a state read here as
still starting at or after that deadline cannot become :RUNNING."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (or (application-runtime-shutdown-deadline-ms application)
        (let ((startup-ms (application-runtime-startup-deadline-ms application)))
          (and startup-ms
               (member (application-runtime-state application)
                       '(:new :constructed :preflighting :starting))
               (+ startup-ms
                  (konbini.lib.config:config-value
                   (application-runtime-configuration application)
                   "application.shutdown.grace-ms")))))))

(defun %call-with-lifecycle-mutex (application function give-up)
  "Call FUNCTION holding the lifecycle mutex of APPLICATION and return its
value. When the mutex is still held by another thread once the clock has
reached %LOCK-BOUND-MS, call GIVE-UP instead, without the mutex, and return its
value. It sleeps in real time, at most 20 ms at a stretch, and reads the clock
and then the bound again after each."
  (nlet wait ()
    (let* ((held? nil)
           (value (sb-thread:with-mutex ((application-runtime-mutex application) :timeout 0.02)
                    (setf held? t)
                    (funcall function))))
      (if held?
          value
          ;; The clock is read in every round, bound or no bound.
          (let ((now (%now application))
                (bound-ms (%lock-bound-ms application)))
            (if (and bound-ms (>= now bound-ms))
                (funcall give-up)
                (wait)))))))

(defun start-application! (application &key began-ms)
  "Run startup steps 1 to 6 of ADR 0007 for APPLICATION on the calling
thread and return its state: :RUNNING, or :STOPPED when startup failed or
was aborted, in which case cleanup has already run, or :DRAINING when a
thread failure or a critical worker's terminal condition was reported just
after the application reached :RUNNING: APP-10 was applied, and the caller
still owes the shutdown (STOP-APPLICATION!). Calling it on an
application that is not :NEW signals INVALID-LIFECYCLE-TRANSITION and
changes nothing.

BEGAN-MS, an integer on the application's clock or NIL, is when the start
began: the startup deadline is BEGAN-MS, or the clock now when it is NIL, plus
application.startup.deadline-ms (a TYPE-ERROR for anything else).

When application.transport.allow-insecure is true, one :WARN event
\"insecure_transport_allowed\", with no field, is reported before the first
step (ADR 0014, \"Reverse proxy and transport\"): once for each start, one that
then fails included.

The steps, with the rows they apply:

1. The startup deadline is set (see BEGAN-MS). The activation plan is made from the
   configuration (MAKE-ACTIVATION-PLAN of CONFIGURATION-SETTINGS). The
   process generation is chosen.
2. The database lock of each of PLAN-LOCK-NAMES is taken with the lock
   function, in that order, on the path of the service's
   <name>.database.path. A disabled deletion participant is among them, and its
   database is neither opened nor created; one whose directory does not exist or
   cannot be written has no lock taken. Nothing has been constructed or opened before
   this. The locks are kept on the runtime and never released. Then the
   mounts and the routes (ADR 0003): for the capabilities of the enabled
   services, rule 9 (CHECK-CAPABILITY-PROVIDERS) and VALIDATE-MOUNTS of the
   configured mounts (application.capability.<name>.mount), READ-ROUTE-MANIFEST
   of each capability's manifest and of each administration group's, and
   COMPOSE-ROUTE-TABLE. Then the OpenAPI
   document (ADR 0008): the base and the fragment of each of those
   capabilities and groups are checked, composed and compared with the routes, and its
   canonical octets and digest are kept. A refusal ends the
   startup with a reason and a log line (see the table below), before any
   service is constructed. No handler factory is called here.
3. APP-01, then each enabled service is constructed in start order (SVC-01)
   with the keyword arguments MAKE-SERVICE-SPEC lists: its name, its
   CONFIG-SLICE, the generation, the application's clock, a fresh property
   list of the three application.worker keys, the jitter function, its own
   report function (REPORT-WORKER-EVENT!), the wall clock, the random source,
   its own log function and the work-claim gate. It is entered in the registry when
   its constructor returned.
4. APP-02, then each service is preflighted in the same order (SVC-02; a
   pass records SVC-03). No preflight begins before every service is
   constructed.
5. APP-03, then each service is started in the same order (SVC-04, SVC-05).
   Right after the SVC-05 of the service that authenticates (:AUTHENTICATOR of
   MAKE-SERVICE-SPEC) its authenticator is taken from it.
6. In this order:
   a. The initial readiness report: SERVICE-HEALTH of each service, in order,
      each with the startup context (an OPERATION-CONTEXT of the startup
      deadline).
   b. The handlers: each service of the registry, in construction order, and
      each operation of its capabilities in the order of the route table,
      has its handler factory called once as (funcall FACTORY SERVICE
      CONTEXT) with the service's value and a context (:URL-BUILDER
      FUNCTION); the OPERATION-STAGES it answers are kept by route. The
      route table of step 2 and these stages are what HANDLE-REQUEST!
      reads. Nothing of the service is touched but what its factories do.
   c. The admission gate is made, closed, with the limit
      application.request.max-in-flight.
   d. A check for a terminal condition, the request and the deadline, then
      the listen function (see MAKE-APPLICATION) is called with the handler,
      the four application.listener settings and the startup context. The
      stop function it returns is kept. From the bind until APP-04 the
      listener answers GET /health 200, GET /health/ready 503 and every
      /api request 503 with Retry-After \"1\": the gate is closed.
   e. APP-04 and the opening of the gate, in one step under the record
      mutex, unless the checks find a terminal condition, the request or the
      deadline first: no request is admitted before :RUNNING and none is
      refused after it. Then the event \"application_running\" is reported,
      with the field \"generation\", the process generation.

Between any two steps, and between any two services inside a step, and again
in the one step with APP-04, the coordinator looks first for a terminal
condition that a critical worker reported, then for the shutdown request, then
for the startup deadline: when more than one is due at one check, the first
wins (APP-17, APP-08, APP-06). Every
PREFLIGHT-SERVICE! and START-SERVICE! receives an OPERATION-CONTEXT with the
startup deadline, the application's clock and its shutdown request.

Failure (APP-05, then APP-07 at once). An ERROR from any step is handled
here; nothing but ERROR is. A refusal of a mount, a route or an authenticator is also reported
as the event \"startup_refused\" at level :ERROR with the fields \"component\",
\"reason\" and \"report\"; the report names a capability or an operation and
never a mount's text. The safe reasons, each recorded against
\"application\" unless a service is named:

| Where | Reason | Recorded against |
| the plan cannot be made (ACTIVATION-INVALID, or the configuration was not assembled for this profile) | \"invalid_activation\" | application |
| the random source fails | \"random_source_unavailable\" | application |
| the problem catalog is refused, or lacks a code the application answers with, at step 2 | \"problems_invalid\" | application |
| two enabled services authenticate (MULTIPLE-AUTHENTICATORS), at step 2 | \"authenticators_invalid\" | application; the event names both |
| the authenticating service, once started, signals or answers no function for its authenticator | \"authenticator_failed\" | the service (it stays :RUNNING until cleanup); the event has the \"condition\" it signalled |
| a lock is held (DATABASE-LOCK-HELD) | \"database_lock_held\" | the service |
| the lock function signals another error | \"database_lock_unavailable\" | the service |
| a constructor signals, or returns NIL | \"construction_failed\" | the service; it stays out of the registry |
| a preflight signals | \"preflight_failed\" | the service (SVC-06) |
| a start signals | \"start_failed\" | the service (SVC-06) |
| a preflight or start signals OPERATION-DEADLINE-EXCEEDED | \"deadline_exceeded\" | the service (SVC-07) |
| a service is not ready at step 6, or its SERVICE-HEALTH signals | \"not_ready\" | the service (SVC-08: it stays :RUNNING until cleanup) |
| a mount is refused (MOUNT-INVALID, or rule 9) at step 2 | \"mounts_invalid\" | the service of the capability, or application when it is about two capabilities; the event names the key. Rule 9 cannot be reached through configuration (a key exists only for a capability of an enabled service); its row is kept as a check of the profile and the code |
| the configuration has no key for a capability of the profile (one assembled for another profile) at step 2 | \"invalid_activation\" | application |
| a manifest function signals, a manifest is refused or the manifests do not compose, at step 2 | \"routes_invalid\" | the service of the capability, or application when it is about two |
| the base document or a fragment is refused, the composition fails, or the routes and the composed document differ, at step 2 | \"openapi_invalid\" | the service of the capability at fault, else application |
| a handler factory signals, or answers no OPERATION-STAGES, at step 6 | \"routes_invalid\" | the service whose factory it was |
| the stages of an operation ask for the private value and its service does not authenticate (PRIVATE-VALUE-MISPLACED), at step 6 | \"routes_invalid\" | the service of the operation |
| the listen function signals an ERROR, or returns what is not a function | \"listener_bind_failed\" | application |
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
service's step signalled OPERATION-ABORTED, or the listen function did
(then no service is listed in the report's aborts, and the listener, which
did not bind, is not stopped). The deadline is APP-06 likewise when the
listen function signals OPERATION-DEADLINE-EXCEEDED. That service ends in :FAILED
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
now plus application.shutdown.grace-ms; then a listener that was bound is
stopped (its stop function is called once, with an OPERATION-CONTEXT of the
shutdown deadline; the gate was never opened, so no request was admitted);
then, for every service in the
registry, in reverse order of construction, the one that failed included:
DRAIN-SERVICE! (SVC-09 for a service that had reached :RUNNING, SVC-10,
without effect on its state, for every other), then STOP-SERVICE! and the
release of its ledger (SVC-11 or SVC-12, then SVC-15 or SVC-16), as
STOP-APPLICATION! describes, including where a drain error is recorded for
each state. Then APP-14 or APP-15.

Every row applied is appended to APPLICATION-ROWS, and each service's to
its SERVICE-RUNTIME-ROWS, in the order applied."
  (check-type application application-runtime)
  (check-type began-ms (or null integer))
  (%call-with-lifecycle-mutex
   application
   (lambda ()
     ;; APP-01 is the only row for :serve-starts: any other state signals
     (konbini.lib.lifecycle:application-transition (application-runtime-state application)
                                                   :serve-starts)
     ;; ADR 0014: one warning for each start, before any step can fail
     (when (konbini.lib.config:config-true? (application-runtime-configuration application)
                                            "application.transport.allow-insecure")
       (%emit! application :warn "insecure_transport_allowed"))
     (let* ((tag (list :startup))
            (outcome (catch tag (%startup-steps! application tag began-ms) :running)))
       (if (eq outcome :running)
           (%emit! application :info "application_running"
                   "generation" (application-process-generation application))
           (progn (%fail-startup! application outcome)
                  (%cleanup! application))))
     (application-state application))
   (lambda ()
     ;; Another thread is still starting or stopping it: it cannot be started.
     (error 'konbini.lib.lifecycle:invalid-lifecycle-transition
            :machine :application :state (application-state application)
            :event :serve-starts))))

(defun %begin-shutdown! (application)
  "The first step of a shutdown from :RUNNING, or from :DRAINING after APP-10,
under the record mutex: from :RUNNING, APP-09, the shutdown deadline and the
closing of the gate; from :DRAINING, nothing (APP-10 did all three). The look
at the state and the rows are one step: a terminal condition reported at this
moment is APP-10 before it or APP-18 after it, and APP-09 is never applied
over APP-10. Return :STOP-REQUEST or :WORKER-TERMINAL, the cause."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (ecase (application-runtime-state application)
      (:running
       (%apply-application-events! application '(:signal-or-stop))
       (%set-shutdown-deadline! application)
       (let ((gate (application-runtime-gate application)))
         (when gate
           (close-admission-gate! gate)))
       :stop-request)
      (:draining :worker-terminal))))

(defun %drain-requests! (application)
  "The wait for the requests of a shutdown, then APP-11, the stop of the
listener and the cancellation of what is left. First wait until no request is
in flight or until the lesser of now plus application.shutdown.request-drain-ms
and the shutdown deadline; then APP-11; then stop the listener; then set the
cancellation flag every request reads and wait until no request is in flight or
the shutdown deadline. Nothing is forced."
  (let* ((gate (%gate-of application))
         (clock (application-runtime-clock application))
         (deadline-ms (application-runtime-shutdown-deadline-ms application))
         (budget-ms (konbini.lib.config:config-value
                     (application-runtime-configuration application)
                     "application.shutdown.request-drain-ms")))
    (wait-for-admitted-requests! gate clock (min deadline-ms (+ (%now application) budget-ms)))
    (%apply-application! application :requests-drained)
    (%stop-listener! application)
    (setf (application-runtime-requests-cancelled? application) t)
    (wait-for-admitted-requests! gate clock deadline-ms)
    (values)))

(defun stop-application! (application)
  "Record the shutdown request as REQUEST-STOP! does, then, if APPLICATION is
:RUNNING, or :DRAINING after APP-10, shut it down on the calling thread;
return its state.

Shutdown from :RUNNING:

1. In one step under the record mutex: APP-09, the shutdown deadline (the
   clock now plus application.shutdown.grace-ms) and the closing of the
   admission gate. From then on no /api request is admitted, GET /health/ready
   answers 503 and GET /health still answers. After APP-10 (a critical
   worker's terminal condition) the application is already :DRAINING and the
   reporting thread closed the gate in the step that applied APP-10: the call
   applies no APP-09 and records no APP-13 for itself, keeps the deadline that
   APP-10 set when it was reported, and goes on with 2. The exit status is
   then 1. The look at the state and the row are one step, so a terminal
   condition reported at that moment is APP-10 before it or APP-18 after it,
   never both APP-09 and APP-10. The event \"shutdown_started\" is then reported,
   with the cause \"stop_request\" or \"worker_terminal\", or \"thread_failed\"
   when REPORT-THREAD-FAILURE! applied the APP-10.
2. Wait for the requests in flight (WAIT-FOR-ADMITTED-REQUESTS!, on the
   application's clock) until none is left or until the lesser of the clock
   now plus application.shutdown.request-drain-ms and the shutdown deadline.
3. APP-11, whether or not they finished.
4. The listener is stopped: its stop function is called, with an
   OPERATION-CONTEXT of the shutdown deadline, once in the application's
   life. An answer of NIL or an ERROR is the failure
   (\"application\" . \"listener_stop_failed\"), APP-12 and the event
   \"listener_stop_failed\"; the shutdown goes on, and the report is not
   complete. No request is interrupted and no connection is closed.
5. The cancellation flag is set (the :CANCELLED? function of every request
   returns true from now on), and the wait for the requests goes on until
   none is left or the shutdown deadline.
6. For each service in the registry, in reverse order of construction:
   DRAIN-SERVICE! (SVC-09), then the wait for the deletion openings in progress
   on its database (CALL-WITH-DELETION-OPENING), no longer than the shutdown
   deadline, then STOP-SERVICE! with an OPERATION-CONTEXT
   whose deadline is the shutdown deadline (SVC-11), then the release of its
   ledger with the same clock and deadline. A ledger emptied in time is
   SVC-15. Handles left because the deadline passed, or because their
   release function refused with HANDLE-STILL-HELD, are SVC-16, and the
   service is listed in the report's unreleased. A refusal is
   \"release_refused\" against the service; it is not an error of the
   release, and adds no SVC-14. An opening that outlasted the deadline is a
   handle left, :DELETION-OPENING.
7. APP-14 when every ledger is empty, every service had its turn, no request
   is in flight and the listener stopped; APP-15 otherwise. A service whose
   turn finds the shutdown deadline passed, and every later one, is still
   drained (SVC-09 or SVC-10), because a drain does not wait and tells a
   service's workers of the shutdown; it is not stopped and nothing of its is
   released: nothing is forced. The report's unreleased then begins with
   (\"application\" . KINDS), KINDS holding :REQUESTS when requests were still
   in flight at that moment, and :LISTENER when the listener did not stop.
   A request still in flight keeps its thread: it can finish afterwards, and
   APPLICATION-IN-FLIGHT then counts it out.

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
\"resources_still_held\" when something was held before it.

A terminal condition of a critical worker reported during the teardown is
APP-18: the failure is recorded, the state does not change and the teardown
goes on. After :STOPPED it is APP-19 and changes nothing.

Teardown runs once. A second call, a call while another thread is tearing
down or starting, or a call on a stopped application waits for that thread
to finish (no longer than the bound below) and then finds nothing to do: the request is recorded as APP-13
or APP-16 and no drain, stop or release is repeated, and the listener's stop
function is not called again. In :NEW, with START-APPLICATION! never called,
it applies APP-08 and then APP-14: there is nothing to release. That also
leaves the application :STOPPED, so a later START-APPLICATION! on it signals
INVALID-LIFECYCLE-TRANSITION.

What it does not do:

- While another thread holds the lifecycle mutex, inside a start step that
  does not return or a teardown, the call waits for it only until the shutdown
  deadline, or, while that is not set and the application has not finished
  starting, until the startup deadline plus application.shutdown.grace-ms. A
  running application with no shutdown deadline is waited for. At the bound the
  call returns the state as it is, not :STOPPED: the request stays recorded,
  nothing is interrupted, and the thread that holds the mutex carries the
  request out if its step ever returns. APPLICATION-EXIT-STATUS, like the final
  report, then signals APPLICATION-NOT-STOPPED. START-APPLICATION! waits no
  longer for the same mutex, and then signals INVALID-LIFECYCLE-TRANSITION.
- It waits for requests in real time, in slices of at most 20 ms, reading the
  application's clock after each, so it ends when that clock reaches a
  deadline; with a clock that does not move it can wait for ever.
- After a serious condition that is not an ERROR, or a non-local exit
  (THROW), left START-APPLICATION! or a teardown, the application stays in
  the state it was in. A later STOP-APPLICATION! cleans nothing up and may
  record no row. The record says such a condition ends the process, so the
  state is not repaired here."
  (check-type application application-runtime)
  (%record-stop-request! application t)
  (%call-with-lifecycle-mutex
   application
   (lambda ()
     (case (application-runtime-state application)
       ((:running :draining)
        ;; :DRAINING under the lifecycle mutex is APP-10: every other
        ;; teardown holds the mutex until :STOPPED. APP-10 set the deadline.
        (let ((cause (%begin-shutdown! application)))
          (%emit! application :info "shutdown_started" "cause"
                  (ecase cause
                    (:stop-request "stop_request")
                    (:worker-terminal
                     (if (application-runtime-thread-failed? application)
                         "thread_failed"
                         "worker_terminal")))))
        (%drain-requests! application)
        (%finish! application (%teardown-services! application)))
       (:new
        (%apply-application! application :signal-or-stop)
        (%cleanup! application))))
   ;; The request is recorded; the thread that holds the mutex carries it out.
   (constantly nil))
  (application-state application))
