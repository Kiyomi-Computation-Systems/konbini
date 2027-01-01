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

(defun %work-on-deletions! (service context connection)
  "The loop of one generation, from its report to its cancellation (CONTEXT, a WORKER-CONTEXT), on its own
CONNECTION. It holds one lease at most, in a variable of the loop: the operation's identifier and its
token. At each look:

1. WORKER-HEARTBEAT!, then RECOVER-DELETIONS!, with the claim gate open or closed.
2. Read the operation that it holds, then NEXT-DELETION-STEP with WORKER-CANCELLATION and the gate.
3. Carry the step out:
   - :CLAIM: a token of 32 random octets as text, and CLAIM-DELETION!. None: wait 1 s;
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
deletion_recovered at :WARN, with outcome. The participant is \"finalization\" when that count was
charged. No event holds a token.

UNTIL WP35 BUILDS IT this looks and waits, and claims nothing: it runs in every started service, so a
condition here would degrade each of them."
  (declare (ignore service connection))
  (nlet look ()
    (worker-heartbeat! context)
    (unless (worker-cancelled? context)
      (%deletion-wait! context +deletion-wait-ms+)
      (look))))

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
