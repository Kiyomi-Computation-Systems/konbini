(in-package #:konbini.service.koseki)

;;;; The maintenance worker (ADR 0007, "Workers and supervision"; ADR 0014, "Maintenance work"). Shell.
;;;; The supervisor of both workers of Koseki is in deletion-worker.lisp.

(alexandria:define-constant +maintenance-worker-name+ "maintenance" :test #'string=
  :documentation "The name of the worker.")

(defconstant +maintenance-slice-ms+ 100
  "The longest sleep of the worker. A drain sets a flag and wakes nobody, so every wait is cut into
slices of at most this, each with a look at WORKER-CANCELLED?: one sleep of 30 s would hold every
shutdown until its deadline.")

(alexandria:define-constant +maintenance-count-fields+
    '((:audit-events . "audit_events_removed")
      (:expired-sessions . "sessions_revoked")
      (:expired-api-tokens . "api_tokens_revoked")
      (:setup-tokens . "setup_tokens_removed")
      (:sessions . "sessions_removed")
      (:api-tokens . "api_tokens_removed")
      (:idempotency-records . "idempotency_records_removed"))
  :test #'equal
  :documentation "The field of the event maintenance_completed that counts the rows of each step.")

(defconstant +maintenance-pause-ms+ 1000
  "The wait while the claim gate is closed, and after a batch that found the database busy.")

(alexandria:define-constant +recovery-outcome-texts+
    '((:free . "free") (:charged-retry . "charged_retry") (:charged-terminal . "charged_terminal"))
  :test #'equal
  :documentation "Each outcome of RECOVER-DELETIONS! and its text in the event deletion_recovered.")

(defun %log-recovery! (service operation outcome participant)
  "Tell that the expired lease of OPERATION was recovered with OUTCOME. One that is blocked by it is told as
every blocked one is, with PARTICIPANT, or the finalization when that is NIL."
  (log-service-event! service :warn "deletion_recovered"
                      "operation_id" operation
                      "outcome" (cdr (assoc outcome +recovery-outcome-texts+)))
  (when (eq :charged-terminal outcome)
    (log-service-event! service :error "deletion_blocked"
                        "operation_id" operation
                        "participant" (or participant "finalization")
                        "reason" "lease_expired")))

(defun %recover-leases! (service connection)
  "RECOVER-DELETIONS! of SERVICE's database on CONNECTION, a worker's own, and the events of what it did.
Both workers call it at every look. Each is told once it is committed, so that one whose database is busy,
which is left for the next look, loses no event of those before it. No value."
  (handler-case
      (recover-deletions! connection (service-deletion-policy service)
                          :build (service-deletion-participants service)
                          :generation (%process-generation service)
                          :now (service-now service)
                          :on-recovery (lambda (operation outcome participant)
                                         (%log-recovery! service operation outcome participant)))
    (database-busy () nil))
  (values))

(defun %empty-log! (connection)
  "TRUNCATE-LOG! on CONNECTION, a worker's own and in no transaction, so that what has been deleted does not
stay in the log (FL-APP-26). A log that is busy, and a database that fails, are left for the next time: the
maintenance worker calls it at the end of each run. No value."
  (handler-case (truncate-log! connection)
    (database-error () nil))
  (values))

(defun %maintenance-look! (service connection)
  "What the worker does at every look besides its own steps, with the claim gate open or closed:
RECOVER-DELETIONS! of SERVICE's database on the worker's own CONNECTION (DEL-07; ADR 0014, \"Maintenance
work\"), so that an expired lease is recovered also while the deletion worker is stalled or out of restarts.
Each recovery is logged as that worker logs it. DATABASE-BUSY is left for the next look, at most 30 s away."
  (%recover-leases! service connection)
  (values))

(defun %maintenance-nap! (milliseconds)
  "One sleep of the worker, of one slice at most."
  (sleep (/ milliseconds 1000))
  (values))

(defun %maintenance-wait! (context milliseconds)
  "Wait MILLISECONDS in slices, or until the generation of CONTEXT is cancelled."
  (nlet wait ((left milliseconds))
    (when (and (plusp left) (not (worker-cancelled? context)))
      (let ((slice (min left +maintenance-slice-ms+)))
        (%maintenance-nap! slice)
        (wait (- left slice))))))

(defun %maintenance-batch! (service connection step now)
  "One transaction of STEP at NOW: how many rows it changed, or NIL when the database was busy and
nothing happened."
  (multiple-value-bind (absolute-ms idle-ms) (session-lifetimes service)
    (handler-case
        (with-write-transaction (connection)
          (run-maintenance-batch! connection step
                                  :now now
                                  :retention-days (%setting service "audit.retention-days")
                                  :absolute-ms absolute-ms :idle-ms idle-ms
                                  :limit +maintenance-batch-rows+))
      (database-busy () nil))))

(defun %maintenance-pause! (service context connection)
  "A wait inside a run, which goes on where it was: a heartbeat, what every look does, and the wait."
  (worker-heartbeat! context)
  (%maintenance-look! service connection)
  (%maintenance-wait! context +maintenance-pause-ms+))

(defun %log-maintenance! (service counts)
  "The end of a run that changed COUNTS, ((STEP . ROWS) ...)."
  (apply #'log-service-event! service :info "maintenance_completed"
         (alexandria:mappend (lambda (entry)
                               (list (cdr (assoc (car entry) +maintenance-count-fields+))
                                     (cdr entry)))
                             counts)))

(defun %run-maintenance! (service context connection)
  "One run, to its end or to the cancellation of CONTEXT: 2 to 4 of %MAINTAIN!. No value."
  (let ((now (service-now service)))
    (nlet next ((step (first +maintenance-steps+))
                (counts (mapcar (lambda (step) (cons step 0)) +maintenance-steps+)))
      (cond ((null step)
             (%empty-log! connection)
             (%log-maintenance! service counts))
            ((worker-cancelled? context) (values))
            ((not (funcall (%claims-open? service)))
             (%maintenance-pause! service context connection)
             (next step counts))
            (t
             (let ((count (%maintenance-batch! service connection step now)))
               (cond (count
                      (worker-progress! context)
                      (next (next-maintenance-step step count)
                            (mapcar (lambda (entry)
                                      (if (eq step (car entry))
                                          (cons step (+ count (cdr entry)))
                                          entry))
                                    counts)))
                     (t
                      (%maintenance-pause! service context connection)
                      (next step counts)))))))))

(defun %maintain! (service context connection)
  "The loop of one generation, from its report to its cancellation (CONTEXT, a WORKER-CONTEXT), on its
own CONNECTION. The first run is due at once, and a new generation begins a run.

1. Look: heartbeat, then cancelled? return. %MAINTENANCE-LOOK!. The claim gate of SERVICE closed?
   Wait 1 s at most and look again. Not due (MAINTENANCE-WAIT-MS of the monotonic clock and
   maintenance.interval-hours)? Wait that long and look again.
2. A run: read SERVICE-NOW once, for every step. Before EACH batch look at the cancellation and at the
   gate; then one write transaction with RUN-MAINTENANCE-BATCH!; then WORKER-PROGRESS!. With the gate
   closed the run pauses, and goes on or is cancelled. NEXT-MAINTENANCE-STEP says what follows.
3. DATABASE-BUSY: the batch did not happen, nothing is counted and no error leaves the worker (the
   owner's answer 14A). One wait of 1 s with a heartbeat, then the same batch again.
4. The end of a run: %EMPTY-LOG!, then one :INFO \"maintenance_completed\" with a count for each step: the fields
   audit_events_removed, sessions_revoked, api_tokens_revoked, setup_tokens_removed, sessions_removed,
   api_tokens_removed and idempotency_records_removed. Also with nothing to do.
5. Any other error leaves the body: the supervisor restarts it.

Every wait is in slices of +MAINTENANCE-SLICE-MS+."
  (let ((interval-ms (* 60 60 1000 (%setting service "maintenance.interval-hours"))))
    (nlet look ((last-start nil))
      (worker-heartbeat! context)
      (unless (worker-cancelled? context)
        (%maintenance-look! service connection)
        (if (funcall (%claims-open? service))
            (let* ((now (funcall (%clock service)))
                   (wait-ms (maintenance-wait-ms now last-start interval-ms)))
              (cond ((plusp wait-ms)
                     (%maintenance-wait! context wait-ms)
                     (look last-start))
                    (t
                     (%run-maintenance! service context connection)
                     (look now))))
            (progn
              (%maintenance-wait! context +maintenance-pause-ms+)
              (look last-start)))))))

(defun %maintenance-body (service)
  "The body of the worker for SERVICE: a function of the generation's context. It opens a connection
of role :WORKER of its own, closes it however it leaves, and reports :IDLE before it loops."
  (lambda (context)
    (let ((connection (open-connection! (%setting service "database.path") :worker)))
      (unwind-protect
           (progn
             (worker-report! context :idle)
             (%maintain! service context connection))
        (close-connection! connection)))))
