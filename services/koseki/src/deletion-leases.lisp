(in-package #:konbini.service.koseki)

;;;; The steps of the lease of a deletion operation (DEL-02 to DEL-05, DEL-07, DEL-09, DEL-10; ADR
;;;; 0012, "Leases, retries, and blocking"; ADR 0007, "Leased work"). Shell.
;;;;
;;;; konbini.lib.leases decides and has no table: two functions of this file turn a DELETION-OPERATION
;;;; into its LEASE and a LEASE back into columns, and each step calls the library's function by name:
;;;; CLAIM, CHECKPOINT, FAIL, RELEASE and RECOVER.
;;;;
;;;; CONNECTION is in the write transaction that reads, decides and writes, once and conditionally: any
;;;; other is a TYPE-ERROR (RECOVER-DELETIONS! alone opens its own). POLICY is that of DELETION-POLICY,
;;;; BUILD the identifiers of the running build, NOW Unix milliseconds. The four steps of the holder
;;;; answer :STALE-LEASE, with nothing written, unless TOKEN is that of the operation's lease and NOW is
;;;; before its expiry (decision 31 of the Phase 3 plan). A token is never logged, answered or put in a
;;;; condition.
;;;;
;;;; A clock that is set back or forward. Every instant here is NOW of the caller. A claim and a recovery
;;;; judge a stored due time or expiry by DELETION-WAIT-OVER?; the steps of a holder compare its expiry with
;;;; NOW and with nothing else. Set back by a step that leaves an expiry at most an hour ahead, a lease
;;;; lives longer by the step: its holder works on, its next acknowledgement makes the expiry NOW and a
;;;; lease's life again, and the lease of a dead process is recovered late by the step. Set back further,
;;;; a due time counts as passed and a lease as expired: the recovery takes it, also from a holder that
;;;; is at work, whose next write then finds its token gone. Set forward, a lease in use is taken for
;;;; expired: its holder writes nothing more, one expiry is counted, and the next call of the participant
;;;; answers :ALREADY-PURGED.

;;; A DELETION-OPERATION as a LEASE, and back

(defun %instant-at (instant now)
  "INSTANT as a claim and a recovery at NOW see it: NOW itself when it is no longer waited for. NIL, and
INSTANT as it is without a NOW."
  (if (and instant now (deletion-wait-over? instant now))
      now
      instant))

(defun %deletion-lease (operation failure-count &optional now)
  "The LEASE of OPERATION, a DELETION-OPERATION. FAILURE-COUNT is the count that the event would be
charged to; an event that charges nothing gives it back as it was. NOW is given for a claim and a
recovery, whose due time and expiry are then those of %INSTANT-AT; a holder's step gives none."
  (make-lease :state (ecase (deletion-operation-state operation)
                       ((:pending :retry) :waiting)
                       (:leased :leased)
                       ((:blocked :completed) :ended))
              :attempt (deletion-operation-attempts operation)
              :token (deletion-operation-lease-token operation)
              :expires-at-ms (%instant-at (deletion-operation-lease-expires-at operation) now)
              :generation (deletion-operation-lease-generation operation)
              :process-recoveries (deletion-operation-process-recoveries operation)
              :failure-count failure-count
              :next-due-ms (%instant-at (deletion-operation-next-due operation) now)))

(defun %store-lease! (connection operation lease
                      &key reason
                        (finalization-failures (deletion-operation-finalization-failures operation)))
  "Write LEASE, what the library made of the lease of OPERATION, with REASON, unless the row is no longer
as OPERATION was read. True when it was written. No step of this file completes an operation, so a lease
that has ended is a blocked one."
  (let ((leased? (eq :leased (lease-state lease))))
    (= 1 (%changed! connection
                    "UPDATE deletion_operations SET state = ?, attempts = ?, finalization_failures = ?, process_recoveries = ?, next_due_ms = ?, reason = ?, lease_token = ?, lease_expires_at_ms = ?, lease_generation = ? WHERE id = ? AND state = ? AND lease_token IS ? AND lease_expires_at_ms IS ?"
                    (ecase (lease-state lease)
                      (:leased "leased")
                      (:waiting "retry")
                      (:ended "blocked"))
                    (lease-attempt lease)
                    finalization-failures
                    (lease-process-recoveries lease)
                    (lease-next-due-ms lease)
                    reason
                    (lease-token lease)
                    (lease-expires-at-ms lease)
                    ;; the library may keep the generation of a lease that is gone, and the row does not
                    (and leased? (lease-generation lease))
                    (deletion-operation-id operation)
                    (cdr (assoc (deletion-operation-state operation) +deletion-state-texts+))
                    (deletion-operation-lease-token operation)
                    (deletion-operation-lease-expires-at operation)))))

(defun %deletion-participant (operation id)
  "The participant ID of OPERATION, or NIL."
  (find id (deletion-operation-participants operation)
        :key #'deletion-participant-id :test #'string=))

(defun %failure-count (operation target)
  "The count that a failure charged to TARGET, as CHARGE-TARGET gives it, goes to."
  (if target
      (deletion-participant-failures (%deletion-participant operation target))
      (deletion-operation-finalization-failures operation)))

(defun %store-charge! (connection operation lease target reason)
  "%STORE-LEASE! after a charged event, and the count of LEASE to where it belongs: TARGET, or the
finalization when that is NIL."
  (if target
      (when (%store-lease! connection operation lease :reason reason)
        (execute! connection
                  "UPDATE deletion_participants SET failures = ? WHERE operation = ? AND participant = ?"
                  (lease-failure-count lease) (deletion-operation-id operation) target)
        t)
      (%store-lease! connection operation lease
                     :reason reason :finalization-failures (lease-failure-count lease))))

(defun %require-step (connection policy token now)
  "A TYPE-ERROR, which holds none of them, unless the arguments of a holder's step are of their types."
  (%require-write-transaction connection)
  (%require-unprinted policy 'lease-policy)
  (%require-unprinted token '(and string (not (string 0))))
  (%require-times now))

;;; DEL-02: the claim

(defun %next-due-deletion (connection now)
  "The DELETION-OPERATION that a claim at NOW takes, or NIL. The table gives a due time to the pending and
the retried ones and to no other. The statement does not name the states too: SQLite would then read by them
and pass over the index of the due times. Its two conditions on the due time are DELETION-WAIT-OVER?."
  (let ((id (query-value connection
                         "SELECT o.id FROM deletion_operations AS o JOIN accounts AS a ON a.subject = o.subject WHERE (o.next_due_ms <= ? OR o.next_due_ms > ?) AND a.state = 'deletion-pending' ORDER BY o.process_recoveries > 0 DESC, o.next_due_ms, o.id LIMIT 1"
                         now (+ now +longest-legitimate-wait-ms+))))
    (and id (find-deletion-operation connection id))))

(defun deletion-due? (connection now)
  "True when the deletion of an operation is due at NOW, as CLAIM-DELETION! finds it: one read, on CONNECTION
in no transaction or in one. What is due now may be another's a moment later: the claim asks again. So a
worker with nothing to do takes no write lock and makes no token."
  (%require-unprinted connection 'connection)
  (%require-times now)
  (and (%next-due-deletion connection now) t))

(defun %leases-that-stand (connection now)
  "The LEASE of every operation that is leased, by whomever, also one that has expired, as a claim at NOW
sees it."
  (mapcar (lambda (row)
            ;; no DESTRUCTURING-BIND: its condition would hold the token
            (multiple-value-bind (attempts token expires-at generation recoveries) (values-list row)
              (make-lease :state :leased :attempt attempts :token token :expires-at-ms (%instant-at expires-at now)
                          :generation generation :process-recoveries recoveries)))
          (query-rows connection
                      "SELECT attempts, lease_token, lease_expires_at_ms, lease_generation, process_recoveries FROM deletion_operations WHERE lease_expires_at_ms IS NOT NULL")))

(defun %store-snapshot! (connection operation build)
  "The participants of OPERATION, which has just been claimed, as SNAPSHOT-AT-CLAIM has them for BUILD."
  (dolist (participant (snapshot-at-claim (deletion-operation-participants operation) build))
    (let* ((id (deletion-participant-id participant))
           (before (%deletion-participant operation id)))
      (cond ((null before)
             (execute! connection
                       "INSERT INTO deletion_participants (operation, participant, status, failures, settled_at_ms) VALUES (?, ?, 'unacknowledged', 0, NULL)"
                       (deletion-operation-id operation) id))
            ((not (eq (deletion-participant-status before)
                      (deletion-participant-status participant)))
             (execute! connection
                       "UPDATE deletion_participants SET status = 'unacknowledged', settled_at_ms = NULL WHERE operation = ? AND participant = ?"
                       (deletion-operation-id operation) id))))))

;; DEL-02: "Guard: the worker's claim gate is open ...; operation due (pending, or retry with next-eligible
;; time at or before now); account deletion-pending; conditional claim succeeds. Effects: become leased,
;; increment the total attempt count once, and set an unguessable lease token, expiry now plus the lease
;; duration, and the current process generation. ... The claim does not change process-recoveries."
(defun claim-deletion! (connection policy &key build token generation now claims-open?)
  "DEL-02: claim the operation that is next. Its identifier, or NIL when there is none to claim.

Among those that are pending or in retry, whose due time DELETION-WAIT-OVER? takes for passed and whose account is
deletion-pending, the first by: process recoveries above 0, then due longest, then identifier. NIL too
while a lease of GENERATION that has not expired stands, and when CLAIMS-OPEN?, a function of no argument
that is asked last and inside this transaction, is false.

The operation is then leased with TOKEN, a new unguessable text, for GENERATION, the process generation,
until NOW and the lease's life; its attempts are one more, its reason is gone and its participants are
those of SNAPSHOT-AT-CLAIM. The process recoveries stay."
  (%require-step connection policy token now)
  (%require-unprinted build '(satisfies %build?))
  (%require-unprinted generation '(and string (not (string 0))))
  (%require-unprinted claims-open? 'function)
  (let ((operation (%next-due-deletion connection now))
        (others (%leases-that-stand connection now)))
    (when (and operation
               ;; "The worker holds at most one lease at a time"
               (notany (lambda (lease) (konbini.lib.leases:held? lease now generation)) others))
      ;; no suspect item can wait beside an ordinary OPERATION: it would have come first. So OTHERS, the
      ;; leased ones, is all that the isolation of recovered work has to see
      (multiple-value-bind (outcome lease)
          (konbini.lib.leases:claim
           (%deletion-lease operation (deletion-operation-finalization-failures operation) now)
           policy now others :token token :generation generation)
        (when (and (eq :claimed outcome)
                   (funcall claims-open?)
                   (%store-lease! connection operation lease))
          (%store-snapshot! connection operation build)
          (deletion-operation-id operation))))))

;;; DEL-03 and DEL-05: a participant is settled

(defun %settle-participant! (connection policy operation participant token now
                             &key status replaces renew?)
  "The checkpoint of a holder, with RENEW? a renewing one: PARTICIPANT is STATUS from NOW on, where what it
was is one of REPLACES. :CHECKPOINTED or :STALE-LEASE. Under a lease that holds, a PARTICIPANT that the
operation does not have is a TYPE-ERROR, and nothing is written."
  (%require-step connection policy token now)
  (%require-unprinted participant 'string)
  (let ((found (find-deletion-operation connection operation)))
    (multiple-value-bind (outcome lease)
        (if found
            (konbini.lib.leases:checkpoint
             (%deletion-lease found (deletion-operation-finalization-failures found))
             policy token now :renew? renew?)
            :stale-lease)
      (if (eq :checkpointed outcome)
          (let ((known (%deletion-participant found participant)))
            (%require-unprinted known 'deletion-participant)
            (cond ((%store-lease! connection found lease)
                   (when (member (deletion-participant-status known) replaces)
                     (execute! connection
                               "UPDATE deletion_participants SET status = ?, settled_at_ms = ? WHERE operation = ? AND participant = ?"
                               (cdr (assoc status +participant-status-texts+)) now operation
                               participant))
                   :checkpointed)
                  (t :stale-lease)))
          :stale-lease))))

;; DEL-03: "record that participant once with safe completion metadata, renew the lease expiry to now plus
;; the lease duration, and set process-recoveries to zero. Duplicate acknowledgement is a no-op; it never
;; advances another participant." That the success is one that confirms is JUDGE-PURGE-ANSWER's.
(defun acknowledge-participant! (connection policy &key operation participant token now)
  "DEL-03: the participant PARTICIPANT of OPERATION has confirmed. :CHECKPOINTED or :STALE-LEASE. The
participant is acknowledged, settled at NOW, the lease runs from NOW again and the process recoveries are
0. For one that is acknowledged already its row stays as it was. No other participant changes."
  (%settle-participant! connection policy operation participant token now
                        :status :acknowledged :replaces '(:unacknowledged :not-in-build)
                        :renew? t))

;; DEL-05: "record the participant as not-in-build once, with a safe time. Stay leased with the same token.
;; Count no failure and set process-recoveries to zero. ... A repeat for a participant that is already
;; recorded is a no-op."
(defun record-not-in-build! (connection policy &key operation participant token now)
  "DEL-05: the running build does not contain PARTICIPANT of OPERATION. :CHECKPOINTED or :STALE-LEASE. The
participant is not_in_build, settled at NOW, and the process recoveries are 0. The lease is not renewed
and no failure is counted. One that is acknowledged stays acknowledged, and one that is not_in_build
stays as it was."
  (%settle-participant! connection policy operation participant token now
                        :status :not-in-build :replaces '(:unacknowledged) :renew? nil))

;;; DEL-04 and DEL-10: a failure

;; DEL-04: "increment that participant's failure count, become retry with the backoff next-eligible time
;; and safe reason, set process-recoveries to zero, and invalidate the token; preserve every
;; acknowledgement and not-in-build record."
;; DEL-10: the same count "is, after this failure, at or above koseki.deletion.max-attempts": "increment
;; that count, become blocked with a safe reason, set process-recoveries to zero, and invalidate the token".
(defun fail-deletion! (connection policy &key operation build reason token now)
  "DEL-04 and DEL-10: what the holder tried has failed for REASON, a text that EVENT-CODE? takes. The
failure is charged to CHARGE-TARGET of the participants and BUILD, or to the finalization count. :RETRY
while that count is below the limit, due after the policy's pause; :BLOCKED at the limit or above it, also
when the limit was lowered; or :STALE-LEASE. REASON is stored, the lease is over, the process recoveries
are 0, and what has been acknowledged stays. The second value is the participant that was charged, or NIL
for the finalization."
  (%require-step connection policy token now)
  (%require-unprinted build '(satisfies %build?))
  (%require-unprinted reason '(satisfies event-code?))
  (let* ((found (find-deletion-operation connection operation))
         (target (and found (charge-target (deletion-operation-participants found) build))))
    (multiple-value-bind (outcome lease)
        (if found
            (konbini.lib.leases:fail (%deletion-lease found (%failure-count found target))
                                     policy token now)
            :stale-lease)
      (if (and (not (eq :stale-lease outcome))
               (%store-charge! connection found lease target reason))
          (values (ecase outcome
                    (:retry :retry)
                    (:terminal :blocked))
                  target)
          (values :stale-lease nil)))))

;;; DEL-09: the drain

;; DEL-09: "become retry, due immediately, and invalidate the token. No failure is counted and
;; process-recoveries is unchanged. The total attempt count is not given back." That a drain asks for it,
;; and no stall, is NEXT-DELETION-STEP's.
(defun release-deletion! (connection policy &key operation token now)
  "DEL-09: the holder gives OPERATION back at a drain. :RELEASED or :STALE-LEASE. It is in retry, due at
NOW, without a reason; no failure is counted, the process recoveries stay and the attempt is not given
back."
  (%require-step connection policy token now)
  (let ((found (find-deletion-operation connection operation)))
    (multiple-value-bind (outcome lease)
        (if found
            (konbini.lib.leases:release
             (%deletion-lease found (deletion-operation-finalization-failures found))
             policy token now)
            :stale-lease)
      (if (and (eq :released outcome)
               (%store-lease! connection found lease))
          :released
          :stale-lease))))

;;; DEL-07: the recovery

(defun %recover-deletion! (connection policy id token expires-at build generation now)
  "DEL-07 for the operation ID, in a write transaction of its own, if its lease is still the one of TOKEN
and EXPIRES-AT: (ID OUTCOME PARTICIPANT), or NIL when another runner was first."
  (with-write-transaction (connection)
    (let ((found (find-deletion-operation connection id)))
      (when (and found
                 (equal token (deletion-operation-lease-token found))
                 (eql expires-at (deletion-operation-lease-expires-at found)))
        (let ((target (charge-target (deletion-operation-participants found) build)))
          (multiple-value-bind (outcome lease)
              (konbini.lib.leases:recover (%deletion-lease found (%failure-count found target) now)
                                          policy now :generation generation)
            (ecase outcome
              ((:not-leased :not-expired) nil)
              (:free (and (%store-lease! connection found lease)
                          (list id outcome nil)))
              ((:charged-retry :charged-terminal)
               (and (%store-charge! connection found lease target "lease_expired")
                    (list id outcome target))))))))))

;; DEL-07: "Guard: the stored lease expiry is at or before now; the conditional write names the stored
;; (expired) token. The claim gate is not part of the guard". "Free recovery. The lease was taken by an
;; earlier process generation, and process-recoveries is below application.worker.max-free-recoveries.
;; Become retry, due at once. Count no failure, and add one to process-recoveries." "Charged recovery,
;; below the limit. Every other expiry ... Count one failure ... Become retry with the backoff
;; next-eligible time. process-recoveries is unchanged." "Charged recovery, at the limit. ... Become
;; blocked with the safe reason lease-expired."
(defun recover-deletions! (connection policy &key build generation now (on-recovery (constantly nil)))
  "DEL-07 for every lease that has expired at NOW, as DELETION-WAIT-OVER? says, on CONNECTION in no transaction: one read of the
expired ones first, so that a look at nothing takes no write lock; then one write transaction for each,
conditional on the token and the expiry that were read. A list of (ID OUTCOME PARTICIPANT), '() when
nothing had expired or another runner was first. ON-RECOVERY, a function of the same three, is called after
the commit of each and before the next: a condition that ends the call, as a busy database does, takes the
list away, and what was recovered before it is told all the same. OUTCOME is one of

  :FREE              the lease was of another generation than GENERATION and the process recoveries are
                     below the policy's limit: retry, due at NOW, one process recovery more, no failure
  :CHARGED-RETRY     any other expiry, with the count then below the limit: retry after the pause,
                     with the same reason
  :CHARGED-TERMINAL  the same at the limit or above it: blocked, with the reason \"lease_expired\"

PARTICIPANT is the one that CHARGE-TARGET names, or NIL for the finalization count and for :FREE. It never
asks the claim gate. Both workers call it."
  (%require-unprinted connection 'connection)
  (%require-unprinted connection
                      '(not (satisfies konbini.lib.sqlite:connection-in-transaction?)))
  (%require-unprinted policy 'lease-policy)
  (%require-unprinted build '(satisfies %build?))
  (%require-unprinted generation '(and string (not (string 0))))
  (%require-times now)
  (%require-unprinted on-recovery 'function)
  (let ((recovered '()))
    (dolist (row (query-rows connection
                             "SELECT id, lease_token, lease_expires_at_ms FROM deletion_operations WHERE lease_expires_at_ms <= ? OR lease_expires_at_ms > ? ORDER BY lease_expires_at_ms, rowid"
                             now (+ now +longest-legitimate-wait-ms+)))
      (multiple-value-bind (id token expires-at) (values-list row)
        (let ((entry (%recover-deletion! connection policy id token expires-at build generation now)))
          (when entry
            (apply on-recovery entry)
            (push entry recovered)))))
    (nreverse recovered)))
