;;;; Koseki's account-deletion operation as a caller of the lease functions.
;;;; Source: .plans/characterization/koseki-account-state-model.org,
;;;; "Account-deletion work machine". ADR 0018 gives it group 1 only (token,
;;;; expiry and drain). This file also calls the group 2 functions fail and
;;;; recover. The adapter puts the count the next failure goes to in the
;;;; lease's FAILURES slot and writes it back to the same place. Failures are counted per participant and
;;;; for finalization, in this file; the guard and the backoff are the
;;;; library's.
;;;;
;;;; Left out: accounts, receipts, the port, tombstones, audit, idempotency,
;;;; the "not inside a participant call" timing of DEL-09, and the snapshot
;;;; maintenance of DEL-02 (adding participants, resetting not-in-build).
;;;; Every snapshotted participant counts as in the running build until the
;;;; port answers not-in-build, so DEL-07's "that the running build contains"
;;;; is modelled only through the not-in-build record. A repeated
;;;; acknowledgement or not-in-build answer cannot be expressed (the results
;;;; name no participant), so the model's "Duplicate acknowledgement is a
;;;; no-op" is not modelled. DEL-10 takes its lease from the library's
;;;; fail (terminal); failures and charged expiries are counted here.

(in-package #:lease-decisions)

(defstruct (deletion-participant (:copier nil))
  "One snapshotted participant. STATUS is :unacknowledged, :acknowledged or
:not-in-build. FAILURES is its failure count since the last resumption."
  (id 0 :read-only t)
  (status :unacknowledged :read-only t
   :type (member :unacknowledged :acknowledged :not-in-build))
  (failures 0 :read-only t :type (integer 0)))

(defstruct (deletion (:copier nil))
  "An account's deletion operation. STATE is the operation's state in the
model. PROCESS-RECOVERIES is stored on the operation (ADR 0007). ATTEMPT is
the total attempt count: information only, no guard reads it."
  (id 0 :read-only t)
  (state :pending :read-only t
   :type (member :pending :retry :leased :blocked :completed))
  (participants '() :read-only t)
  (final-failures 0 :read-only t :type (integer 0))
  (attempt 0 :read-only t)
  (token nil :read-only t)
  (expires-at nil :read-only t)
  (generation nil :read-only t)
  (next-at nil :read-only t)
  (process-recoveries 0 :read-only t)
  (reason nil :read-only t))

(defun deletion-fresh-participants ()
  (mapcar (lambda (id) (make-deletion-participant :id id)) '(1 2 3)))

(defmethod new-thing ((kind (eql :koseki-deletion)) id now)
  ;; DEL-01: pending, due at once, three participants unacknowledged, counts 0.
  (make-deletion :id id :state :pending :next-at now
                 :participants (deletion-fresh-participants)))

(defmethod thing-kind ((thing deletion)) :koseki-deletion)
(defmethod thing-id ((thing deletion)) (deletion-id thing))
(defmethod checkpoints ((kind (eql :koseki-deletion))) 3)

(defmethod lease-rows ((kind (eql :koseki-deletion)))
  '("DEL-02" "DEL-03" "DEL-04" "DEL-05" "DEL-07" "DEL-08" "DEL-09" "DEL-10"))

(defmethod thing-charged ((thing deletion))
  (reduce #'+ (deletion-participants thing)
          :key #'deletion-participant-failures
          :initial-value (deletion-final-failures thing)))

(defmethod thing-outcome ((thing deletion))
  (ecase (deletion-state thing)
    ((:pending :retry :leased) nil)
    (:completed :succeeded)
    (:blocked :failed)))

(defun deletion-first-unsettled (thing)
  "The first participant in ID order that is unacknowledged, or NIL."
  (find :unacknowledged
        (sort (copy-list (deletion-participants thing)) #'< :key #'deletion-participant-id)
        :key #'deletion-participant-status))

(defun deletion-target (thing)
  "What the next failure is charged to: the first unsettled participant, or
:finalization when none is left. An event chooses it once, reads the count
from it and writes the count back to it."
  (or (deletion-first-unsettled thing) :finalization))

(defun deletion-lease (thing target)
  "THING's lease with the failure count of TARGET, the charge target chosen
once for the event (DELETION-TARGET)."
  (make-lease :charges :failures
              :state (ecase (deletion-state thing)
                       ((:pending :retry) :waiting)
                       (:leased :leased)
                       ((:blocked :completed) :ended))
              :attempt (deletion-attempt thing)
              :token (deletion-token thing)
              :expires-at (deletion-expires-at thing)
              :generation (deletion-generation thing)
              :process-recoveries (deletion-process-recoveries thing)
              :failures (if (eq target :finalization)
                            (deletion-final-failures thing)
                            (deletion-participant-failures target))
              :next-due (deletion-next-at thing)))

(defmethod thing-lease ((thing deletion))
  (deletion-lease thing (deletion-target thing)))

(defun deletion-with (thing lease state
                      &key (participants (deletion-participants thing))
                        (final-failures (deletion-final-failures thing))
                        (reason (deletion-reason thing)))
  "THING with LEASE written back and the operation in STATE."
  (make-deletion :id (deletion-id thing) :state state
                 :participants participants :final-failures final-failures
                 :attempt (lease-attempt lease) :token (lease-token lease)
                 :expires-at (lease-expires-at lease)
                 :generation (lease-generation lease)
                 :next-at (lease-next-due lease)
                 :process-recoveries (lease-process-recoveries lease)
                 :reason reason))

;;; Koseki's own failure counting.

(defun deletion-replace (thing target status failures)
  "THING's participants with TARGET given STATUS and FAILURES."
  (mapcar (lambda (participant)
            (if (eq participant target)
                (make-deletion-participant :id (deletion-participant-id target)
                                           :status status :failures failures)
                participant))
          (deletion-participants thing)))

(defun deletion-count-written (thing target lease)
  "LEASE's failures written back to TARGET. Returns the participants and the
finalization count."
  (if (eq target :finalization)
      (values (deletion-participants thing) (lease-failures lease))
      (values (deletion-replace thing target (deletion-participant-status target)
                                (lease-failures lease))
              (deletion-final-failures thing))))

;;; Events.

(defmethod claim-thing ((thing deletion) policy now &key token generation others)
  (multiple-value-bind (outcome lease)
      (claim (thing-lease thing) policy now
             :token token :generation generation
             :others (remove nil (mapcar #'thing-lease others)))
    (cond ((not (eq outcome :claimed)) (values thing outcome nil))
          ;; The worker holds at most one lease.
          ((some (lambda (other)
                   (and (typep other 'deletion)
                        (held? (thing-lease other) now generation)))
                 others)
           (values thing :busy nil))
          (t (values (deletion-with thing lease :leased) :claimed "DEL-02")))))

(defmethod step-thing ((thing deletion) policy token now result)
  (let* ((target (deletion-target thing))
         (lease (deletion-lease thing target)))
    ;; Every holder's step checks the token first.
    (if (not (token-valid? lease token now))
        (values thing :stale-lease nil)
        (ecase result
          (:ok
           (if (deletion-first-unsettled thing)
               ;; DEL-03: acknowledge the first unsettled participant.
               (let ((target (deletion-first-unsettled thing))
                     (new (nth-value 1 (checkpoint lease policy token now :renew? t))))
                 (values (deletion-with
                          thing new :leased
                          :participants (deletion-replace
                                         thing target :acknowledged
                                         (deletion-participant-failures target)))
                         :checkpointed "DEL-03"))
               ;; DEL-08: finalize.
               (values (deletion-with thing (nth-value 1 (complete lease token now))
                                      :completed)
                       :completed "DEL-08")))
          (:not-in-build
           ;; DEL-05: a holder's step that leaves the lease exactly as it is.
           (let ((target (deletion-first-unsettled thing)))
             (if target
                 (values (deletion-with thing lease :leased
                                        :participants (deletion-replace
                                                       thing target :not-in-build
                                                       (deletion-participant-failures target)))
                         :not-in-build "DEL-05")
                 (values thing :not-unsettled nil))))
          (:retryable
           (multiple-value-bind (outcome new) (fail lease policy token now)
             (multiple-value-bind (participants final) (deletion-count-written thing target new)
               (ecase outcome
                 ;; DEL-10: a holder's block.
                 (:terminal (values (deletion-with thing new :blocked
                                                   :participants participants
                                                   :final-failures final
                                                   :reason "retries-exhausted")
                                    :blocked "DEL-10"))
                 ;; DEL-04
                 (:retry (values (deletion-with thing new :retry
                                                :participants participants
                                                :final-failures final)
                                 :retry "DEL-04"))))))))))

(defmethod recover-thing ((thing deletion) policy now generation)
  ;; DEL-07: the library's one recovery function.
  (let ((target (deletion-target thing)))
    (multiple-value-bind (outcome new)
        (recover (deletion-lease thing target) policy now generation)
      (multiple-value-bind (participants final) (deletion-count-written thing target new)
        (ecase outcome
          ((:not-leased :not-expired) (values thing outcome nil))
          (:free (values (deletion-with thing new :retry) :free "DEL-07"))
          (:charged-terminal (values (deletion-with thing new :blocked
                                                    :participants participants
                                                    :final-failures final
                                                    :reason "lease-expired")
                                     :charged-blocked "DEL-07"))
          (:charged-retry (values (deletion-with thing new :retry
                                                 :participants participants
                                                 :final-failures final)
                                  :charged-retry "DEL-07")))))))

(defmethod release-thing ((thing deletion) policy token now)
  (declare (ignore policy))
  (multiple-value-bind (outcome new) (release (thing-lease thing) token now)
    (if (eq outcome :released)
        (values (deletion-with thing new :retry) :released "DEL-09")
        (values thing outcome nil))))

(defun deletion-resume (thing now)
  "DEL-06: an administrator resumes a blocked operation. Not a lease event.
Pending and due at once, every failure count zero; the total attempt count,
the acknowledgements and process-recoveries stay."
  (if (eq (deletion-state thing) :blocked)
      (values (make-deletion
               :id (deletion-id thing) :state :pending
               :participants (mapcar (lambda (participant)
                                       (make-deletion-participant
                                        :id (deletion-participant-id participant)
                                        :status (deletion-participant-status participant)))
                                     (deletion-participants thing))
               :final-failures 0
               :attempt (deletion-attempt thing)
               :generation (deletion-generation thing)
               :next-at now
               :process-recoveries (deletion-process-recoveries thing))
              :resumed "DEL-06")
      (values thing :operation-not-blocked nil)))

;;; Misfits.

(define-misfit :koseki-deletion "DEL-02" :adr-0018-text
  "ADR 0018 says 'Each function takes the lease, the policy and the current time'. The claim also needs the new token, the process generation and the leases of the other items, as in akaibu-refresh MR-02.")

(define-misfit :koseki-deletion "DEL-02" :library-part-unused
  "The one-lease guard is tested after the library's claim said :claimed, and the leased lease is thrown away. DEL-02's guard has no such clause; the model states it as a fact about the worker: 'The worker holds at most one lease at a time'.")

(define-misfit :koseki-deletion "DEL-03" :adr-0018-text
  "lib/leases.lisp has the checkpoint that the rule needs; ADR 0018's list has none, although it promises 'one decision function for each event in ADR 0007's lease rules' and ADR 0007 names the checkpoint among the holder's steps.")

(define-misfit :koseki-deletion "DEL-03" :model-text
  "The renewal ('renew the lease expiry to =now= plus the lease duration') is a lease rule that ADR 0007 does not have; it comes from ADR 0012 ('each acknowledgement renews the lease'). ADR 0007's argument that a lease 'expires after at most one lease duration' does not hold for a renewed lease: a live holder can keep one for up to (participants + 1) lease durations.")

(define-misfit :koseki-deletion "DEL-05" :model-text
  "ADR 0007 lines 353-356: 'Any durable step that a live lease holder makes on the work sets =process-recoveries= to 0'. The model: 'DEL-05, DEL-06, and the drain release (DEL-09) leave it unchanged'. DEL-05 is a durable step of a live holder. This caller follows the model.")

(define-misfit :koseki-deletion "DEL-05" :adr-0018-text
  "ADR 0018's list has no bare token check for a holder's step that leaves the lease as it is; lib/leases.lisp has token-valid?.")

(define-misfit :koseki-deletion "DEL-03, DEL-05" :library-part-unused
  "checkpoint and the DEL-05 step carry the lease's FAILURES through unchanged, but acknowledging or skipping a participant moves the charge target to the next one, with its own count. The caller ignores the returned FAILURES and reads the new target's count at the next event. DEL-02's reset of not-in-build participants and DEL-06's reset do the same. After these events the slot is the service's, not the library's; a suite that compares it there would fail a correct service.")

(define-misfit :koseki-deletion "DEL-04, DEL-07, DEL-10" :adr-0018-text
  "These rows are written with fail and recover, functions of the 'attempts and backoff' group. ADR 0018's table gives Koseki 'Token, expiry and drain' only and says 'Koseki's counting rules stay in Koseki'. The adapter puts the count the next failure goes to (the first unsettled participant's, or finalization's) in a FAILURES slot that ADR 0018's lease value does not have. Which count that is, and DEL-06's reset, stay in Koseki; the increment, the guard and the backoff are the library's.")

(define-misfit :koseki-deletion "DEL-07" :model-text
  "A free recovery gives the total attempt count back in the library (free-recovery decrements it). The model never says. DEL-02: 'The total attempt count is information only; no guard reads it.' DEL-07's free case: 'Count no failure, and add one to =process-recoveries=.' ADR 0007: 'A service that charges the attempt count decrements it once, undoing the claim's increment. A service that charges failures counts none.' Koseki charges failures, which reads as no give-back, but nothing says so for the information-only count. The example takes the library's give-back.")

(define-misfit :koseki-deletion "DEL-09" :model-text
  "The rule lists no change to the total attempt count; ADR 0018 line 111 says 'drain release: the released lease, with no attempt spent', so the library gives it back and the conformance suite will expect that. The example takes the library's give-back.")

(define-misfit :koseki-deletion "DEL-06" :decided-outside-library
  "Resumption writes a waiting lease over an ended one by hand; ADR 0007 has no event that reopens ended work.")

;;; Row examples. Policy: the model's defaults, except a limit of 3.

(defparameter *deletion-policy*
  (make-policy :lease-seconds 300 :attempt-limit 3 :backoff-base 60
               :backoff-cap 3600 :free-recovery-limit 2))

(defun deletion-with-participants (acked failures)
  "Three participants: the first ACKED acknowledged, FAILURES their counts."
  (mapcar (lambda (id failures)
            (make-deletion-participant
             :id id :failures failures
             :status (if (<= id acked) :acknowledged :unacknowledged)))
          '(1 2 3) failures))

(defun leased-deletion (&key (acked 0) (failures '(0 0 0)) (final-failures 0)
                          (recoveries 0) (generation 1) (now 1000))
  "A deletion claimed at NOW by GENERATION, on token t1, expiring at NOW + 300."
  (claim-thing (make-deletion :id 1 :state :pending :next-at now
                              :participants (deletion-with-participants acked failures)
                              :final-failures final-failures
                              :process-recoveries recoveries)
               *deletion-policy* now :token "t1" :generation generation))

(defun deletion-statuses (thing)
  (mapcar #'deletion-participant-status (deletion-participants thing)))

(defun deletion-failure-counts (thing)
  (mapcar #'deletion-participant-failures (deletion-participants thing)))

(define-example :koseki-deletion "DEL-02" "claim increments the attempt, stores the lease, leaves process-recoveries"
  (multiple-value-bind (new outcome id)
      (claim-thing (make-deletion :id 1 :state :retry :next-at 1000 :attempt 4
                                  :participants (deletion-fresh-participants)
                                  :process-recoveries 1)
                   *deletion-policy* 1000 :token "t1" :generation 7)
    (expect (eq outcome :claimed))
    (expect (equal id "DEL-02"))
    (expect (eq (deletion-state new) :leased))
    (expect (= (deletion-attempt new) 5))
    (expect (equal (deletion-token new) "t1"))
    (expect (= (deletion-expires-at new) 1300))
    (expect (eql (deletion-generation new) 7))
    (expect (null (deletion-next-at new)))
    (expect (= (deletion-process-recoveries new) 1))
    (expect (= (thing-charged new) 0))))

(define-example :koseki-deletion "DEL-02" "the worker holds at most one lease"
  (let ((held (leased-deletion :generation 7)))
    (multiple-value-bind (new outcome id)
        (claim-thing (new-thing :koseki-deletion 2 1000) *deletion-policy* 1000
                     :token "t2" :generation 7 :others (list held))
      (expect (eq outcome :busy))
      (expect (null id))
      (expect (eq (deletion-state new) :pending))
      (expect (null (deletion-token new))))))

(define-example :koseki-deletion "DEL-03" "acknowledgement settles one participant, renews the lease and zeroes process-recoveries"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-deletion :recoveries 1 :failures '(1 0 0))
                  *deletion-policy* "t1" 1100 :ok)
    (expect (eq outcome :checkpointed))
    (expect (equal id "DEL-03"))
    (expect (eq (deletion-state new) :leased))
    (expect (equal (deletion-statuses new)
                   '(:acknowledged :unacknowledged :unacknowledged)))
    (expect (equal (deletion-token new) "t1"))
    (expect (= (deletion-expires-at new) 1400))
    (expect (= (deletion-process-recoveries new) 0))
    (expect (equal (deletion-failure-counts new) '(1 0 0)))
    (expect (= (deletion-final-failures new) 0))
    (expect (= (deletion-attempt new) 1))))

(define-example :koseki-deletion "DEL-04" "a participant's failure below the limit backs off on its count"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-deletion :acked 1 :failures '(0 1 0) :recoveries 1)
                  *deletion-policy* "t1" 1100 :retryable)
    (expect (eq outcome :retry))
    (expect (equal id "DEL-04"))
    (expect (eq (deletion-state new) :retry))
    (expect (equal (deletion-failure-counts new) '(0 2 0)))
    (expect (= (deletion-final-failures new) 0))
    (expect (= (deletion-next-at new) (+ 1100 120)))
    (expect (null (deletion-token new)))
    (expect (null (deletion-expires-at new)))
    (expect (= (deletion-process-recoveries new) 0))
    (expect (equal (deletion-statuses new)
                   '(:acknowledged :unacknowledged :unacknowledged)))
    (expect (= (deletion-attempt new) 1))
    (expect (= (thing-charged new) 2))))

(define-example :koseki-deletion "DEL-04" "a failed finalization is charged to the finalization count"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-deletion :acked 3 :final-failures 0 :recoveries 1)
                  *deletion-policy* "t1" 1100 :retryable)
    (expect (eq outcome :retry))
    (expect (equal id "DEL-04"))
    (expect (eq (deletion-state new) :retry))
    (expect (= (deletion-final-failures new) 1))
    (expect (equal (deletion-failure-counts new) '(0 0 0)))
    (expect (= (deletion-next-at new) (+ 1100 60)))
    (expect (null (deletion-token new)))
    (expect (= (deletion-process-recoveries new) 0))
    (expect (= (thing-charged new) 1))))

(define-example :koseki-deletion "DEL-05" "not-in-build is recorded, the lease and process-recoveries stay"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-deletion :recoveries 1) *deletion-policy* "t1" 1100 :not-in-build)
    (expect (eq outcome :not-in-build))
    (expect (equal id "DEL-05"))
    (expect (eq (deletion-state new) :leased))
    (expect (equal (deletion-statuses new)
                   '(:not-in-build :unacknowledged :unacknowledged)))
    (expect (equal (deletion-token new) "t1"))
    (expect (= (deletion-expires-at new) 1300))
    (expect (= (deletion-process-recoveries new) 1))
    (expect (= (thing-charged new) 0))
    (expect (= (deletion-attempt new) 1))
    ;; The next unsettled participant is the second one.
    (expect (eq (nth-value 1 (step-thing new *deletion-policy* "t1" 1100 :ok))
                :checkpointed))))

(define-example :koseki-deletion "DEL-07" "free recovery: earlier generation, below the free limit"
  (multiple-value-bind (new outcome id)
      (recover-thing (leased-deletion :acked 1 :recoveries 1 :generation 1)
                     *deletion-policy* 1300 2)
    (expect (eq outcome :free))
    (expect (equal id "DEL-07"))
    (expect (eq (deletion-state new) :retry))
    (expect (= (deletion-next-at new) 1300))
    (expect (= (deletion-process-recoveries new) 2))
    (expect (null (deletion-token new)))
    (expect (= (thing-charged new) 0))
    (expect (= (deletion-attempt new) 0))
    (expect (equal (deletion-statuses new)
                   '(:acknowledged :unacknowledged :unacknowledged)))))

(define-example :koseki-deletion "DEL-07" "charged recovery below the limit: the first unsettled participant is charged"
  (multiple-value-bind (new outcome id)
      ;; An earlier generation, but process-recoveries is at the free limit.
      (recover-thing (leased-deletion :acked 1 :failures '(0 1 0) :recoveries 2 :generation 1)
                     *deletion-policy* 1300 2)
    (expect (eq outcome :charged-retry))
    (expect (equal id "DEL-07"))
    (expect (eq (deletion-state new) :retry))
    (expect (equal (deletion-failure-counts new) '(0 2 0)))
    (expect (= (deletion-next-at new) (+ 1300 120)))
    (expect (= (deletion-process-recoveries new) 2))
    (expect (null (deletion-token new)))
    (expect (= (deletion-attempt new) 1))
    (expect (equal (deletion-statuses new)
                   '(:acknowledged :unacknowledged :unacknowledged)))))

(define-example :koseki-deletion "DEL-07" "charged recovery at the limit blocks with lease-expired"
  (multiple-value-bind (new outcome id)
      (recover-thing (leased-deletion :failures '(2 0 0) :recoveries 1 :generation 1)
                     *deletion-policy* 1300 1)
    (expect (eq outcome :charged-blocked))
    (expect (equal id "DEL-07"))
    (expect (eq (deletion-state new) :blocked))
    (expect (equal (deletion-failure-counts new) '(3 0 0)))
    (expect (equal (deletion-reason new) "lease-expired"))
    (expect (null (deletion-token new)))
    (expect (= (deletion-process-recoveries new) 1))
    (expect (eq (thing-outcome new) :failed))))

(define-example :koseki-deletion "DEL-07" "expiry with only finalization left is charged to the finalization count"
  (multiple-value-bind (new outcome id)
      (recover-thing (leased-deletion :acked 3 :final-failures 1 :recoveries 1 :generation 1)
                     *deletion-policy* 1300 1)
    (expect (eq outcome :charged-retry))
    (expect (equal id "DEL-07"))
    (expect (eq (deletion-state new) :retry))
    (expect (= (deletion-final-failures new) 2))
    (expect (equal (deletion-failure-counts new) '(0 0 0)))
    (expect (= (deletion-next-at new) (+ 1300 120)))
    (expect (= (deletion-process-recoveries new) 1))
    (expect (null (deletion-token new)))))

(define-example :koseki-deletion "DEL-08" "finalization completes and zeroes process-recoveries"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-deletion :acked 3 :recoveries 1) *deletion-policy* "t1" 1100 :ok)
    (expect (eq outcome :completed))
    (expect (equal id "DEL-08"))
    (expect (eq (deletion-state new) :completed))
    (expect (= (deletion-process-recoveries new) 0))
    (expect (null (deletion-token new)))
    (expect (null (deletion-expires-at new)))
    (expect (eq (thing-outcome new) :succeeded))))

(define-example :koseki-deletion "DEL-09" "drain release: retry at once, no failure, process-recoveries unchanged"
  (multiple-value-bind (new outcome id)
      (release-thing (leased-deletion :acked 1 :failures '(0 1 0) :recoveries 1)
                     *deletion-policy* "t1" 1100)
    (expect (eq outcome :released))
    (expect (equal id "DEL-09"))
    (expect (eq (deletion-state new) :retry))
    (expect (= (deletion-next-at new) 1100))
    (expect (null (deletion-token new)))
    (expect (= (deletion-process-recoveries new) 1))
    (expect (equal (deletion-failure-counts new) '(0 1 0)))
    (expect (= (thing-charged new) 1))
    (expect (= (deletion-attempt new) 0))
    (expect (equal (deletion-statuses new)
                   '(:acknowledged :unacknowledged :unacknowledged)))))

(define-example :koseki-deletion "DEL-10" "a participant's failure at the limit blocks"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-deletion :failures '(2 0 0) :recoveries 1)
                  *deletion-policy* "t1" 1100 :retryable)
    (expect (eq outcome :blocked))
    (expect (equal id "DEL-10"))
    (expect (eq (deletion-state new) :blocked))
    (expect (equal (deletion-failure-counts new) '(3 0 0)))
    (expect (equal (deletion-reason new) "retries-exhausted"))
    (expect (null (deletion-token new)))
    (expect (= (deletion-process-recoveries new) 0))
    (expect (eq (thing-outcome new) :failed))))

(define-example :koseki-deletion "DEL-10" "a failed finalization at the limit blocks"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-deletion :acked 3 :final-failures 2 :recoveries 1)
                  *deletion-policy* "t1" 1100 :retryable)
    (expect (eq outcome :blocked))
    (expect (equal id "DEL-10"))
    (expect (eq (deletion-state new) :blocked))
    (expect (= (deletion-final-failures new) 3))
    (expect (equal (deletion-failure-counts new) '(0 0 0)))
    (expect (null (deletion-token new)))
    (expect (= (deletion-process-recoveries new) 0))))

(define-example :koseki-deletion "DEL-06" "resume zeroes the failure counts and keeps the rest"
  ;; Blocked by DEL-07, which leaves process-recoveries at 1, so that
  ;; "unchanged" is not 0.
  (let ((blocked (recover-thing (leased-deletion :acked 1 :failures '(0 2 0) :final-failures 1
                                                 :recoveries 1 :generation 1)
                                *deletion-policy* 1300 1)))
    (expect (eq (deletion-state blocked) :blocked))
    (multiple-value-bind (new outcome id) (deletion-resume blocked 2000)
      (expect (eq outcome :resumed))
      (expect (equal id "DEL-06"))
      (expect (eq (deletion-state new) :pending))
      (expect (= (deletion-next-at new) 2000))
      (expect (equal (deletion-failure-counts new) '(0 0 0)))
      (expect (= (deletion-final-failures new) 0))
      (expect (= (deletion-attempt new) (deletion-attempt blocked)))
      (expect (equal (deletion-statuses new)
                     '(:acknowledged :unacknowledged :unacknowledged)))
      (expect (= (deletion-process-recoveries new) 1))
      (expect (eq (nth-value 1 (deletion-resume new 2000)) :operation-not-blocked)))))

;;; Added examples.

(defun expect-stale (thing step)
  "STEP, a function of a token and a time, gives :stale-lease and THING itself
for a token that is not current and for a current token that has expired."
  (dolist (case (list (list "other" 1100) (list "t1" 1300) (list "t1" 1500)))
    (multiple-value-bind (new outcome id) (funcall step (first case) (second case))
      (expect (eq new thing))
      (expect (eq outcome :stale-lease))
      (expect (null id))))
  t)

(define-example :koseki-deletion "DEL-03" "a stale or expired token cannot acknowledge"
  (let ((thing (leased-deletion :acked 1)))
    (expect-stale thing (lambda (token now)
                          (step-thing thing *deletion-policy* token now :ok)))))

(define-example :koseki-deletion "DEL-04" "a stale or expired token cannot report a failure"
  (let ((thing (leased-deletion :failures '(2 0 0))))
    (expect-stale thing (lambda (token now)
                          (step-thing thing *deletion-policy* token now :retryable)))))

(define-example :koseki-deletion "DEL-05" "a stale or expired token cannot record not-in-build, and a settled operation answers after the token check"
  (let ((thing (leased-deletion)))
    (expect-stale thing (lambda (token now)
                          (step-thing thing *deletion-policy* token now :not-in-build))))
  (let ((settled (leased-deletion :acked 3)))
    (expect (eq (nth-value 1 (step-thing settled *deletion-policy* "t1" 1100 :not-in-build))
                :not-unsettled))
    (expect (eq (nth-value 1 (step-thing settled *deletion-policy* "other" 1100 :not-in-build))
                :stale-lease))))

(define-example :koseki-deletion "DEL-09" "a stale or expired token cannot release"
  (let ((thing (leased-deletion)))
    (expect-stale thing (lambda (token now)
                          (release-thing thing *deletion-policy* token now)))))

(define-example :koseki-deletion "DEL-04" "the charged participant's count decides, not the sum or the maximum"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-deletion :acked 1 :failures '(2 1 0))
                  *deletion-policy* "t1" 1100 :retryable)
    (expect (eq outcome :retry))
    (expect (equal id "DEL-04"))
    (expect (equal (deletion-failure-counts new) '(2 2 0)))
    (expect (= (deletion-next-at new) (+ 1100 120)))
    (expect (null (deletion-token new)))
    (expect (= (deletion-process-recoveries new) 0))))

(define-example :koseki-deletion "DEL-10" "counts (2 2 0): the next failure of the charged participant blocks"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-deletion :acked 1 :failures '(2 2 0) :recoveries 1)
                  *deletion-policy* "t1" 1100 :retryable)
    (expect (eq outcome :blocked))
    (expect (equal id "DEL-10"))
    (expect (equal (deletion-failure-counts new) '(2 3 0)))
    (expect (null (deletion-token new)))
    (expect (= (deletion-process-recoveries new) 0))))

(define-example :koseki-deletion "DEL-05" "not-in-build moves the next acknowledgement and the charge to the later participants"
  (let* ((recorded (step-thing (leased-deletion :recoveries 1) *deletion-policy* "t1" 1100
                               :not-in-build))
         (acked (step-thing recorded *deletion-policy* "t1" 1100 :ok)))
    (expect (equal (deletion-statuses acked)
                   '(:not-in-build :acknowledged :unacknowledged)))
    ;; Charged expiry: the first unacknowledged participant not recorded
    ;; not-in-build is participant 3.
    (multiple-value-bind (charged outcome id)
        (recover-thing acked *deletion-policy* 1400 1)
      (expect (eq outcome :charged-retry))
      (expect (equal id "DEL-07"))
      (expect (equal (deletion-failure-counts charged) '(0 0 1)))
      (expect (equal (deletion-statuses charged)
                     '(:not-in-build :acknowledged :unacknowledged))))
    ;; DEL-04 and DEL-06 keep the record too.
    (let ((failed (step-thing acked *deletion-policy* "t1" 1200 :retryable)))
      (expect (equal (deletion-statuses failed)
                     '(:not-in-build :acknowledged :unacknowledged)))
      (expect (equal (deletion-failure-counts failed) '(0 0 1))))
    (let* ((blocked (recover-thing (leased-deletion :acked 2 :failures '(0 0 2) :generation 1)
                                   *deletion-policy* 1300 1))
           (resumed (deletion-resume blocked 2000)))
      (expect (eq (deletion-state blocked) :blocked))
      (expect (equal (deletion-statuses resumed)
                     '(:acknowledged :acknowledged :unacknowledged))))
    ;; DEL-08 once the rest are acknowledged.
    (let ((done (step-thing acked *deletion-policy* "t1" 1200 :ok)))
      (expect (equal (deletion-statuses done)
                     '(:not-in-build :acknowledged :acknowledged)))
      (multiple-value-bind (final outcome id) (step-thing done *deletion-policy* "t1" 1200 :ok)
        (expect (eq outcome :completed))
        (expect (equal id "DEL-08"))
        (expect (eq (deletion-state final) :completed))))))

(define-example :koseki-deletion "DEL-02" "an expired lease or one of an earlier generation does not block the claim"
  (let ((expired (leased-deletion :generation 7))
        (earlier (leased-deletion :generation 6 :now 1200)))
    (dolist (others (list (list expired) (list earlier)))
      (multiple-value-bind (new outcome id)
          (claim-thing (new-thing :koseki-deletion 2 1300) *deletion-policy* 1300
                       :token "t2" :generation 7 :others others)
        (expect (eq outcome :claimed))
        (expect (equal id "DEL-02"))
        (expect (eq (deletion-state new) :leased))))
    t))
