(in-package #:konbini.service.koseki)

;;;; The deletion worker (ADR 0012, "Leases, retries, and blocking"; ADR 0007, "Workers and
;;;; supervision"; the state model, "Deletion worker and policy"), and the supervisor of both workers of
;;;; Koseki. Shell.

(alexandria:define-constant +deletion-worker-name+ "deletion" :test #'string=
  :documentation "The name of the worker.")

(defconstant +deletion-slice-ms+ 100
  "The longest sleep of the worker, as +MAINTENANCE-SLICE-MS+ is the other's: a drain wakes nobody.")

(defconstant +deletion-wait-ms+ 1000
  "The wait between two looks that found nothing to do.")

(defconstant +deletion-token-octets+ 32
  "The random octets of the token of a lease.")

(defun %deletion-nap! (milliseconds)
  "One sleep of the worker, of one slice at most."
  (sleep (/ milliseconds 1000))
  (values))

(defun %deletion-wait! (context milliseconds)
  "Wait MILLISECONDS in slices, or until the generation of CONTEXT is cancelled."
  (nlet wait ((left milliseconds))
    (when (and (plusp left) (not (worker-cancelled? context)))
      (let ((slice (min left +deletion-slice-ms+)))
        (%deletion-nap! slice)
        (wait (- left slice))))))

(defun %log-deletion-failure! (service operation outcome participant reason)
  "Tell what the failure for REASON made of the operation OPERATION: OUTCOME, :RETRY or :BLOCKED.
PARTICIPANT was charged, or the finalization when that is NIL."
  (multiple-value-bind (level code)
      (ecase outcome
        (:retry (values :warn "deletion_retry_scheduled"))
        (:blocked (values :error "deletion_blocked")))
    (log-service-event! service level code "operation_id" operation
                                           "participant" (or participant "finalization")
                                           "reason" reason)))

(defun %fail-held! (service policy context connection held reason)
  "Charge the failure of what was tried under the lease HELD for REASON, in a transaction of its own. What
follows, as %DELETION-LOOK! says it: nothing is held afterwards."
  (destructuring-bind (operation . token) held
    (multiple-value-bind (outcome participant)
        (with-write-transaction (connection)
          (fail-deletion! connection policy :operation operation
                                            :build (service-deletion-participants service)
                                            :reason reason :token token
                                            :now (service-now service)))
      (unless (eq :stale-lease outcome)
        (%log-deletion-failure! service operation outcome participant reason)
        (worker-progress! context))
      (values :again nil))))

(defun %claim-next! (service policy context connection)
  "The step (:CLAIM). What follows, and the lease that was taken. A token is made, and a transaction
begun, only once an operation is due."
  (if (deletion-due? connection (service-now service))
      (let* ((token (konbini.lib.http.base64url:base64url-text
                     (funcall (%random-octets service) +deletion-token-octets+)))
             (operation (with-write-transaction (connection)
                          (claim-deletion! connection policy
                                           :build (service-deletion-participants service)
                                           :token token
                                           :generation (%process-generation service)
                                           :now (service-now service)
                                           :claims-open? (%claims-open? service)))))
        (cond (operation
               (worker-progress! context)
               (values :again (cons operation token)))
              (t (values :wait nil))))
      (values :wait nil)))

(defun %call-participant! (service policy context connection held subject participant)
  "The step (:CALL PARTICIPANT) for SUBJECT under the lease HELD. The port is called in no transaction, and
what it answered is written in a new one, whose time is read once the write lock is had: a lease that ended
meanwhile writes nothing. What follows, and what is then held."
  (destructuring-bind (operation . token) held
    (let* ((answer (multiple-value-list
                    (funcall (%purge-participant service) participant
                             :subject subject :operation operation)))
           (verdict (judge-purge-answer answer subject)))
      (worker-heartbeat! context)
      (flet ((record! (writer)
               (ecase (with-write-transaction (connection)
                        (funcall writer connection policy :operation operation
                                                          :participant participant
                                                          :token token
                                                          :now (service-now service)))
                 (:checkpointed
                  (worker-progress! context)
                  (values :again held))
                 (:stale-lease (values :again nil)))))
        (ecase (first verdict)
          (:acknowledged (record! #'acknowledge-participant!))
          (:not-in-build (record! #'record-not-in-build!))
          (:failed (%fail-held! service policy context connection held (second verdict)))
          (:not-called (values :wait held)))))))

(defun %finalize-held! (service policy context connection held)
  "The step (:FINALIZE) under the lease HELD. What follows, and what is then held: the lease, when not even
the failure could be written, so that the next look tries again."
  (destructuring-bind (operation . token) held
    (let ((outcome (handler-case
                       (with-write-transaction (connection)
                         (let ((now (service-now service)))
                           (finalize-deletion! connection policy
                                               :operation operation
                                               :build (service-deletion-participants service)
                                               :token token
                                               :event-id (service-identifier service now)
                                               :now now)))
                     (database-error () :not-written))))
      (ecase outcome
        (:completed
         (log-service-event! service :info "deletion_completed" "operation_id" operation)
         (worker-progress! context)
         (values :again nil))
        (:stale-lease (values :again nil))
        ((:not-permitted :not-written)
         (handler-case (%fail-held! service policy context connection held "finalization_failed")
           (database-error () (values :wait held))))))))

(defun %release-held! (service policy connection held)
  "The step (:RELEASE) of the lease HELD, once: a lease that has ended meanwhile is left to its recovery."
  (with-write-transaction (connection)
    (release-deletion! connection policy :operation (car held) :token (cdr held)
                                         :now (service-now service))))

(defun %deletion-look! (service policy context connection held)
  "One look of the worker after its recovery. HELD is the lease it holds, (OPERATION . TOKEN), or NIL. Two
values: what follows, :AGAIN for a look at once, :WAIT for one after +DELETION-WAIT-MS+ or :LEAVE for the
end of the generation; and what it then holds.

A busy database leaves everything as it was. Once the cancellation has been seen there is no other try: a
lease that could not be given back is recovered when it expires, and the drain is not held up."
  (let ((cancellation (worker-cancellation context))
        (gate (%claims-open? service)))
    (handler-case
        (let* ((operation (and held (find-deletion-operation connection (car held))))
               (step (next-deletion-step :cancellation cancellation
                                         :gate-open? (funcall gate)
                                         :operation operation :token (cdr held)
                                         :build (service-deletion-participants service))))
          (ecase (first step)
            (:leave (values :leave nil))
            (:release
             (%release-held! service policy connection held)
             (values :leave nil))
            (:forget (values :again nil))
            (:wait (values :wait held))
            (:claim (%claim-next! service policy context connection))
            (:call (if (funcall gate)
                       (%call-participant! service policy context connection held
                                           (deletion-operation-subject operation) (second step))
                       (values :wait held)))
            (:finalize (if (funcall gate)
                           (%finalize-held! service policy context connection held)
                           (values :wait held)))))
      (database-busy () (values (if cancellation :leave :wait) held)))))

(defun %work-on-deletions! (service context connection)
  "The loop of one generation, from its report to its cancellation (CONTEXT, a WORKER-CONTEXT), on its own
CONNECTION. It holds one lease at most, in a variable of the loop: the operation's identifier and its
token. At each look:

1. WORKER-HEARTBEAT!, then RECOVER-DELETIONS!, with the claim gate open or closed.
2. Read the operation that it holds, then NEXT-DELETION-STEP with WORKER-CANCELLATION and the gate.
3. Carry the step out:
   - :CLAIM: when DELETION-DUE?, a token of 32 random octets as text, and CLAIM-DELETION!. None: wait
     1 s;
   - :CALL: ask the gate once more; the port (%PURGE-PARTICIPANT of SERVICE) in NO transaction;
     WORKER-HEARTBEAT!; JUDGE-PURGE-ANSWER; then, in a new transaction at a new reading of SERVICE-NOW,
     ACKNOWLEDGE-PARTICIPANT!, RECORD-NOT-IN-BUILD! or FAIL-DELETION!. (:NOT-CALLED) writes and counts
     nothing: wait 1 s;
   - :FINALIZE: ask the gate once more; FINALIZE-DELETION!. A DATABASE-ERROR, and :NOT-PERMITTED, are
     FAIL-DELETION! with the reason \"finalization_failed\" in a new transaction (the owner's answer 14A,
     its exception);
   - :RELEASE: RELEASE-DELETION!, once. :WAIT: 1 s. :FORGET: it holds nothing. :LEAVE: return.
   A step that answers :STALE-LEASE, and one that ends the lease: it holds nothing.
4. After a step that changed something WORKER-PROGRESS!, and the next look is at once.

DATABASE-BUSY in any step but a finalization: nothing happened and nothing is counted; wait 1 s and look
again (answer 14A). When even the failure of a finalization cannot be written, the next look tries the
finalization again. Any other ERROR leaves the body: the supervisor restarts it, and the lease runs out.
Every wait is %DELETION-WAIT!'s.

Events of the log, each after its commit, with operation_id and no subject: deletion_retry_scheduled at
:WARN and deletion_blocked at :ERROR, with participant and reason; deletion_completed at :INFO;
deletion_recovered at :WARN, with outcome. An operation that a recovery blocks is told as
deletion_blocked besides, with the reason \"lease_expired\". The participant is \"finalization\" when
that count was charged. No event holds a token."
  (let ((policy (service-deletion-policy service)))
    (nlet look ((held nil))
      (worker-heartbeat! context)
      (%recover-leases! service connection)
      (multiple-value-bind (next held) (%deletion-look! service policy context connection held)
        (ecase next
          (:leave (values))
          (:again (look held))
          (:wait
           (%deletion-wait! context +deletion-wait-ms+)
           (look held)))))))

(defun %deletion-body (service)
  "The body of the worker for SERVICE: a function of the generation's context. It opens a connection of
role :WORKER of its own, closes it however it leaves, and reports :IDLE before it loops."
  (lambda (context)
    (let ((connection (open-connection! (%setting service "database.path") :worker)))
      (unwind-protect
           (progn
             (worker-report! context :idle)
             (%work-on-deletions! service context connection))
        (close-connection! connection)))))

(defun koseki-stall-thresholds-seconds (name)
  "The stall thresholds of the workers of the service NAME, a fresh list, for its service specification:
the maintenance worker's 300 seconds, and for the deletion worker the key of its lease, whose value is its
threshold (the state model, \"Heartbeat and stall\")."
  (%require-unprinted name 'string)
  (list +maintenance-stall-seconds+ (concatenate 'string name ".deletion.lease-seconds")))

(defun make-koseki-supervisor (service)
  "A supervisor of the two workers of SERVICE, \"maintenance\" and \"deletion\", neither readiness-critical
\(ADR 0012 AC 48), with the settings that the application gave the constructor. It starts nothing."
  (%require-unprinted service 'koseki)
  (let ((settings (%worker-settings service)))
    (make-supervisor (list (make-worker-declaration
                            :name +maintenance-worker-name+ :critical? nil
                            :stall-threshold-ms (* 1000 +maintenance-stall-seconds+)
                            :function (%maintenance-body service))
                           (make-worker-declaration
                            :name +deletion-worker-name+ :critical? nil
                            :stall-threshold-ms (* 1000 (%setting service "deletion.lease-seconds"))
                            :function (%deletion-body service)))
                     :clock (%clock service)
                     :restart-max (getf settings :restart-max)
                     :restart-window-seconds (getf settings :restart-window-seconds)
                     :cancel-wait-ms (getf settings :cancel-wait-ms)
                     :jitter (%jitter service)
                     :on-event (%report-worker-event service))))
