;;;; Shimbun's retention work as a caller of the lease functions.
;;;; Source: .plans/characterization/shimbun-feed-state-model.org,
;;;; "Retention-work machine" and "Retention transition table". Both groups
;;;; (ADR 0018). The thing is the article; PROCESS-RECOVERIES is the article's.
;;;;
;;;; Left out: retention runs (RR rows), RT-01 selection, RT-12 through RT-15
;;;; and RT-17, archive payloads and candidates, article states, pinned
;;;; revision and digest, and the claim gate (the simulator has it). Recovery
;;;; (RT-08, RT-10, RT-16) applies whatever the article's eligibility, as the
;;;; model's rows state no eligibility guard for them.

(in-package #:lease-decisions)

(defstruct (retention (:copier nil) (:predicate nil))
  "An article with its current retention work item. STATE is the work item's
state in the model. CHECKPOINT is the item's own field. ELIGIBLE? stands for
'the article still matches the pinned revision and digest and
retention-eligible still holds'. PROCESS-RECOVERIES is the article's fact."
  (id 0 :read-only t)
  (state :pending :read-only t
   :type (member :pending :retry :leased :archive-written :archive-verified
                 :completed :discarded :failed))
  (checkpoint :none :read-only t :type (member :none :written :verified))
  (attempt 0 :read-only t)
  (token nil :read-only t)
  (expires-at nil :read-only t)
  (generation nil :read-only t)
  (next-at nil :read-only t)
  (process-recoveries 0 :read-only t)
  (eligible? t :read-only t)
  (reason nil :read-only t))

(defmethod new-thing ((kind (eql :shimbun-retention)) id now)
  ;; RT-01 made the work: pending, checkpoint none, attempt 0, due now.
  (make-retention :id id :state :pending :next-at now))

(defmethod thing-kind ((thing retention)) :shimbun-retention)
(defmethod thing-id ((thing retention)) (retention-id thing))
(defmethod thing-charged ((thing retention)) (retention-attempt thing))
(defmethod checkpoints ((kind (eql :shimbun-retention))) 2)

(defmethod lease-rows ((kind (eql :shimbun-retention)))
  '("RT-02" "RT-03" "RT-04" "RT-05" "RT-06" "RT-07" "RT-08" "RT-09" "RT-10"
    "RT-11" "RT-16"))

(defun retention-lease-held? (state)
  (and (member state '(:leased :archive-written :archive-verified)) t))

(defun retention-held-state (checkpoint)
  "The lease-held state that always matches CHECKPOINT."
  (ecase checkpoint
    (:none :leased)
    (:written :archive-written)
    (:verified :archive-verified)))

(defmethod thing-lease ((thing retention))
  (make-lease :charges :attempt
              :state (ecase (retention-state thing)
                       ((:pending :retry) :waiting)
                       ((:leased :archive-written :archive-verified) :leased)
                       ((:completed :discarded :failed) :ended))
              :attempt (retention-attempt thing)
              :token (retention-token thing)
              :expires-at (retention-expires-at thing)
              :generation (retention-generation thing)
              :process-recoveries (retention-process-recoveries thing)
              :next-due (retention-next-at thing)))

(defmethod thing-outcome ((thing retention))
  (ecase (retention-state thing)
    ((:pending :retry :leased :archive-written :archive-verified) nil)
    (:completed :succeeded)
    (:failed :failed)
    (:discarded :dropped)))

(defun retention-with (thing lease state &key (checkpoint (retention-checkpoint thing)) reason)
  "THING with LEASE written back, the work item in STATE and its CHECKPOINT."
  (make-retention :id (retention-id thing) :state state :checkpoint checkpoint
                  :attempt (lease-attempt lease) :token (lease-token lease)
                  :expires-at (lease-expires-at lease)
                  :generation (lease-generation lease)
                  :next-at (lease-next-due lease)
                  :process-recoveries (lease-process-recoveries lease)
                  :eligible? (retention-eligible? thing)
                  :reason (or reason (retention-reason thing))))

(defun retention-after-abandon (checkpoint)
  "The checkpoint once an unverified candidate is deleted: a written candidate
goes, a verified archive stays."
  (if (eq checkpoint :written) :none checkpoint))

(defmethod claim-thing ((thing retention) policy now &key token generation others)
  (multiple-value-bind (outcome lease)
      (claim (thing-lease thing) policy now
             :token token :generation generation
             :others (remove nil (mapcar #'thing-lease others)))
    (cond
      ((not (eq outcome :claimed)) (values thing outcome nil))
      ;; RT-02's own guard: no retention work item is in a lease-held state.
      ((some (lambda (other)
               (and (typep other 'retention) (retention-lease-held? (retention-state other))))
             others)
       (values thing :retention-busy nil))
      ;; RT-07: the claim discards ineligible work instead of leasing. The
      ;; lease the library made is dropped; attempt and process-recoveries are
      ;; those of THING.
      ((not (retention-eligible? thing))
       (values (retention-with thing
                               (revise-lease (thing-lease thing) :state :ended :next-due nil)
                               :discarded
                               :checkpoint (retention-after-abandon (retention-checkpoint thing)))
               :discarded "RT-07"))
      (t (values (retention-with thing lease (retention-held-state (retention-checkpoint thing)))
                 :claimed "RT-02")))))

(defun retention-step-ok (thing policy token now)
  "RT-03, RT-04 or RT-05: the next step of a holder of a valid token."
  (let ((lease (thing-lease thing)))
    (ecase (retention-state thing)
      (:leased
       (multiple-value-bind (outcome new) (checkpoint lease policy token now)
         (if (eq outcome :checkpointed)
             (values (retention-with thing new :archive-written :checkpoint :written)
                     :checkpointed "RT-03")
             (values thing outcome nil))))
      (:archive-written
       (multiple-value-bind (outcome new) (checkpoint lease policy token now)
         (if (eq outcome :checkpointed)
             (values (retention-with thing new :archive-verified :checkpoint :verified)
                     :checkpointed "RT-04")
             (values thing outcome nil))))
      (:archive-verified
       (multiple-value-bind (outcome new) (complete lease token now)
         (if (eq outcome :completed)
             (values (retention-with thing new :completed) :completed "RT-05")
             (values thing outcome nil)))))))

(defun retention-step-failed (thing policy token now)
  "RT-06, RT-09 or RT-10 after either: a retryable failure."
  (multiple-value-bind (outcome new) (fail (thing-lease thing) policy token now)
    (let ((verified? (eq (retention-state thing) :archive-verified)))
      (ecase outcome
        (:retry (if verified?
                    (values (retention-with thing new :retry :checkpoint :verified)
                            :retry "RT-09")
                    (values (retention-with thing new :retry :checkpoint :none)
                            :retry "RT-06")))
        (:terminal (values (retention-with thing new :failed
                                           :checkpoint (retention-after-abandon
                                                        (retention-checkpoint thing))
                                           :reason "retries-exhausted")
                           :terminal "RT-10"))
        (:stale-lease (values thing :stale-lease nil))))))

(defun retention-step-discard (thing token now)
  "RT-07 by a lease holder. The token check and the ended lease with
process-recoveries 0 come from COMPLETE."
  (multiple-value-bind (outcome new) (complete (thing-lease thing) token now)
    (if (eq outcome :completed)
        (values (retention-with thing new :discarded
                                :checkpoint (retention-after-abandon (retention-checkpoint thing)))
                :discarded "RT-07")
        (values thing outcome nil))))

(defmethod step-thing ((thing retention) policy token now result)
  (if (not (retention-lease-held? (retention-state thing)))
      (values thing :stale-lease nil)
      ;; RT-07 in a lease-held state: the holder finds the article stale or
      ;; ineligible at its next step, whatever step it was about to make.
      (ecase (if (and (member result '(:ok :retryable)) (not (retention-eligible? thing)))
                 :stale
                 result)
        (:ok (retention-step-ok thing policy token now))
        (:retryable (retention-step-failed thing policy token now))
        (:stale (retention-step-discard thing token now)))))

(defmethod recover-thing ((thing retention) policy now generation)
  (multiple-value-bind (outcome new)
      (recover (thing-lease thing) policy now generation)
    (ecase outcome
      ((:not-leased :not-expired) (values thing outcome nil))
      (:free (values (retention-with thing new :retry) :free "RT-16"))
      (:charged-retry (values (retention-with thing new :retry) :charged-retry "RT-08"))
      (:charged-terminal
       (values (retention-with thing new :failed
                               :checkpoint (retention-after-abandon (retention-checkpoint thing))
                               :reason "lease_expired")
               :charged-terminal "RT-10")))))

(defmethod release-thing ((thing retention) policy token now)
  (declare (ignore policy))
  (multiple-value-bind (outcome new) (release (thing-lease thing) token now)
    (if (eq outcome :released)
        (values (retention-with thing new :retry) :released "RT-11")
        (values thing outcome nil))))

;;; Misfits.

(define-misfit :shimbun-retention "RT-02" :adr-0018-text
  "ADR 0018 says 'Each function takes the lease, the policy and the current time'. RT-02 also needs the new token, the current process generation and the leases of every other item on the worker's tables, as in Akaibu's MR-02.")

(define-misfit :shimbun-retention "RT-02" :library-part-unused
  "RT-02's own guard \"no retention work item is in a lease-held state\" is tested after the library's claim said :claimed, and the leased lease it made is then thrown away. The claim function cannot be asked whether it would lease without producing the lease.")

(define-misfit :shimbun-retention "RT-03" :adr-0018-text
  "lib/leases.lisp has the CHECKPOINT function the row needs (with no renewal: the expiry is not extended), so the code fits. What must change is ADR 0018's list, which promises \"one decision function for each event in ADR 0007's lease rules\" and has none for the checkpoint that ADR 0007 names among the holder's steps.")

(define-misfit :shimbun-retention "RT-04" :adr-0018-text
  "Same as RT-03: ADR 0018's list has no checkpoint function, and RT-04 is the second checkpoint of one lease.")

(define-misfit :shimbun-retention "RT-07" :library-part-unused
  "\"in pending or retry the claim (RT-02) makes it instead of leasing\". CLAIM returns a leased lease with the attempt incremented and a new token. The caller discards it and writes a discarded item with the attempt of the stored item. The claim function cannot be asked 'would you lease this', so it is called and its result is undone.")

(define-misfit :shimbun-retention "RT-07" :decided-outside-library
  "The discarded item at claim time has no token holder, so the caller builds its ended lease itself (state :ended, token and expiry cleared) with REVISE-LEASE, and tests the article's eligibility itself. A holder's discard uses COMPLETE for the token check and the ended lease, although nothing was completed.")

(define-misfit :shimbun-retention "RT-07" :model-text
  "In a lease-held state RT-07's guard (\"the article no longer matches the pinned revision/digest, or retention-eligible no longer holds\") overlaps RT-03, RT-04 and RT-06, whose guards have no eligibility clause (\"lease token valid; canonical payload obtained for pinned revision\"), and in pending or retry it overlaps RT-02. Only RT-07's prose (\"the holder of the valid token makes the transition at its next step\"; \"the claim (RT-02) makes it instead of leasing\") gives it precedence, and the lease outcomes differ. This caller tests RT-07 first.")

(define-misfit :shimbun-retention "RT-07" :model-text
  "The row does not say whether a claim-time RT-07 waits for RT-02's guards (due, isolation, no other retention lease). This caller makes it wait, so an ineligible suspect item is discarded only when it could have been leased. It leaves process-recoveries unchanged at a claim-time RT-07 (no live holder) and sets it to 0 at a holder's RT-07, the only reading that fits both the rule text (\"the terminal RT-05, RT-07, and RT-10 after RT-06 or RT-09\" set it to 0 for a live holder's durable step) and ADR 0007 (\"Any durable step that a live lease holder makes on the work sets process-recoveries to 0\").")

(define-misfit :shimbun-retention "RT-06" :model-text
  "\"attempt count below shimbun.retention.max-attempts\" (RT-06, RT-08, RT-09) does not say that the count is read after the claim's increment; the Akaibu model does (\"Attempt is the count after MR-02 incremented it\"). Two texts fix it: ADR 0017's \"shimbun.retention.max-attempts | Claims of one retention work item before it becomes failed | 5\", and the backoff rule \"60 seconds after the first attempt\", which is BACKOFF of attempt 1, the count after the first claim. A holder's step reads the stored count, so this equals the library's AT-LIMIT? (attempt >= limit).")

;;; Row examples. Policy: the model's defaults.

(defparameter *retention-policy*
  (make-policy :lease-seconds 120 :attempt-limit 5 :backoff-base 60
               :backoff-cap 3600 :free-recovery-limit 2))

(defun retention-with-eligibility (thing eligible?)
  (make-retention :id (retention-id thing) :state (retention-state thing)
                  :checkpoint (retention-checkpoint thing)
                  :attempt (retention-attempt thing) :token (retention-token thing)
                  :expires-at (retention-expires-at thing)
                  :generation (retention-generation thing)
                  :next-at (retention-next-at thing)
                  :process-recoveries (retention-process-recoveries thing)
                  :eligible? eligible? :reason (retention-reason thing)))

(defun retention-held (&key (checkpoint :none) (attempt 1) (recoveries 0) (generation 1)
                         (now 1000) (eligible? t))
  "A work item at CHECKPOINT claimed at NOW by GENERATION with token t1;
ATTEMPT is the count after the claim."
  (let ((claimed (claim-thing (make-retention :id 1 :state :retry :checkpoint checkpoint
                                              :attempt (1- attempt) :next-at now
                                              :process-recoveries recoveries)
                              *retention-policy* now :token "t1" :generation generation)))
    ;; The article goes stale while the item is held.
    (if eligible?
        claimed
        (retention-with-eligibility claimed nil))))

(defun retention-held-one (&rest arguments)
  (values (apply #'retention-held arguments)))

(define-example :shimbun-retention "RT-02" "claim leases at the checkpoint and counts the attempt"
  (multiple-value-bind (new outcome id)
      (claim-thing (new-thing :shimbun-retention 1 1000) *retention-policy* 1000
                   :token "t1" :generation 7)
    (expect (eq outcome :claimed))
    (expect (equal id "RT-02"))
    (expect (eq (retention-state new) :leased))
    (expect (eq (retention-checkpoint new) :none))
    (expect (= (retention-attempt new) 1))
    (expect (equal (retention-token new) "t1"))
    (expect (= (retention-expires-at new) 1120))
    (expect (eql (retention-generation new) 7))
    (expect (= (retention-process-recoveries new) 0)))
  ;; A retry resumes from its checkpoint, so a purge is never repeated.
  (let ((new (retention-held-one :checkpoint :verified :attempt 3 :recoveries 1)))
    (expect (eq (retention-state new) :archive-verified))
    (expect (= (retention-attempt new) 3))
    (expect (= (retention-process-recoveries new) 1)))
  (expect (eq (retention-state (retention-held-one :checkpoint :written)) :archive-written))
  ;; Not due: no write.
  (multiple-value-bind (same outcome id)
      (claim-thing (make-retention :id 1 :state :retry :attempt 1 :next-at 1100)
                   *retention-policy* 1000 :token "t1" :generation 1)
    (expect (eq outcome :not-due))
    (expect (null id))
    (expect (eq (retention-state same) :retry)))
  ;; The service's guard: another retention item is in a lease-held state.
  (let ((busy (retention-held-one :checkpoint :written))
        (waiting (new-thing :shimbun-retention 2 1000)))
    (multiple-value-bind (same outcome id)
        (claim-thing waiting *retention-policy* 1000 :token "t2" :generation 1
                                                     :others (list busy))
      (expect (eq outcome :retention-busy))
      (expect (null id))
      (expect (eq same waiting))))
  ;; An ordinary item is not claimed while another thing's suspect item is due.
  (let ((suspect (make-retention :id 2 :state :retry :attempt 1 :next-at 1000
                                 :process-recoveries 1))
        (ordinary (new-thing :shimbun-retention 3 1000)))
    (multiple-value-bind (same outcome id)
        (claim-thing ordinary *retention-policy* 1000 :token "t3" :generation 1
                                                      :others (list suspect))
      (expect (eq outcome :isolated))
      (expect (null id))
      (expect (eq same ordinary))))
  ;; A suspect item is not claimed while another lease is held by the current
  ;; generation.
  (let ((busy (retention-held-one :generation 1))
        (suspect (make-retention :id 2 :state :retry :attempt 1 :next-at 1000
                                 :process-recoveries 1)))
    (multiple-value-bind (same outcome id)
        (claim-thing suspect *retention-policy* 1000 :token "t2" :generation 1
                                                     :others (list busy))
      (expect (eq outcome :isolated))
      (expect (null id))
      (expect (eq same suspect)))))

(define-example :shimbun-retention "RT-03" "the first checkpoint keeps the lease and resets process-recoveries"
  (let ((held (retention-held-one :attempt 2 :recoveries 1)))
    (multiple-value-bind (new outcome id)
        (step-thing held *retention-policy* "t1" 1050 :ok)
      (expect (eq outcome :checkpointed))
      (expect (equal id "RT-03"))
      (expect (eq (retention-state new) :archive-written))
      (expect (eq (retention-checkpoint new) :written))
      (expect (equal (retention-token new) "t1"))
      (expect (= (retention-expires-at new) (retention-expires-at held)))
      (expect (= (retention-attempt new) 2))
      (expect (= (retention-process-recoveries new) 0))
      (expect (null (thing-outcome new))))
    ;; A stale token writes nothing.
    (multiple-value-bind (same outcome id)
        (step-thing held *retention-policy* "other" 1050 :ok)
      (expect (eq outcome :stale-lease))
      (expect (null id))
      (expect (eq same held)))))

(define-example :shimbun-retention "RT-04" "the second checkpoint keeps the lease and resets process-recoveries"
  (let ((held (retention-held-one :checkpoint :written :attempt 2 :recoveries 1)))
    (multiple-value-bind (new outcome id)
        (step-thing held *retention-policy* "t1" 1050 :ok)
      (expect (eq outcome :checkpointed))
      (expect (equal id "RT-04"))
      (expect (eq (retention-state new) :archive-verified))
      (expect (eq (retention-checkpoint new) :verified))
      (expect (equal (retention-token new) "t1"))
      (expect (= (retention-expires-at new) 1120))
      (expect (= (retention-attempt new) 2))
      (expect (= (retention-process-recoveries new) 0)))
    ;; An expired token is stale.
    (expect (eq (nth-value 1 (step-thing held *retention-policy* "t1" 1120 :ok))
                :stale-lease))))

(define-example :shimbun-retention "RT-05" "the purge completes, clears the token and resets process-recoveries"
  (multiple-value-bind (new outcome id)
      (step-thing (retention-held-one :checkpoint :verified :attempt 2 :recoveries 1)
                  *retention-policy* "t1" 1050 :ok)
    (expect (eq outcome :completed))
    (expect (equal id "RT-05"))
    (expect (eq (retention-state new) :completed))
    (expect (eq (thing-outcome new) :succeeded))
    (expect (null (retention-token new)))
    (expect (null (retention-expires-at new)))
    (expect (= (retention-attempt new) 2))
    (expect (= (retention-process-recoveries new) 0))))

(define-example :shimbun-retention "RT-06" "a write or verification failure below the limit backs off with checkpoint none"
  (dolist (checkpoint '(:none :written))
    (multiple-value-bind (new outcome id)
        (step-thing (retention-held-one :checkpoint checkpoint :attempt 3 :recoveries 1)
                    *retention-policy* "t1" 1050 :retryable)
      (expect (eq outcome :retry))
      (expect (equal id "RT-06"))
      (expect (eq (retention-state new) :retry))
      (expect (eq (retention-checkpoint new) :none))
      (expect (= (retention-next-at new) (+ 1050 240)))
      (expect (null (retention-token new)))
      (expect (= (retention-attempt new) 3))
      (expect (= (retention-process-recoveries new) 0))))
  t)

(define-example :shimbun-retention "RT-07" "a stale or ineligible article is discarded by the holder's next step"
  (dolist (checkpoint '(:none :written :verified))
    (dolist (result '(:ok :retryable :stale))
      (multiple-value-bind (new outcome id)
          (step-thing (retention-held-one :checkpoint checkpoint :attempt 2 :recoveries 1
                                          :eligible? nil)
                      *retention-policy* "t1" 1050 result)
        (expect (eq outcome :discarded))
        (expect (equal id "RT-07"))
        (expect (eq (retention-state new) :discarded))
        (expect (eq (thing-outcome new) :dropped))
        (expect (null (retention-token new)))
        (expect (= (retention-attempt new) 2))
        (expect (= (retention-process-recoveries new) 0))
        ;; A written candidate is deleted; a verified archive stays.
        (expect (eq (retention-checkpoint new) (if (eq checkpoint :written) :none checkpoint))))))
  ;; Without a valid token the holder's step is stale, not a discard.
  (expect (eq (nth-value 1 (step-thing (retention-held-one :eligible? nil)
                                       *retention-policy* "other" 1050 :stale))
              :stale-lease))
  ;; The claim makes it instead of leasing, for pending and retry alike.
  (dolist (state '(:pending :retry))
    (multiple-value-bind (new outcome id)
        (claim-thing (make-retention :id 1 :state state :attempt 2 :next-at 1000
                                     :process-recoveries 1 :eligible? nil)
                     *retention-policy* 1000 :token "t1" :generation 1)
      (expect (eq outcome :discarded))
      (expect (equal id "RT-07"))
      (expect (eq (retention-state new) :discarded))
      (expect (null (retention-token new)))
      (expect (null (retention-expires-at new)))
      (expect (= (retention-attempt new) 2))
      (expect (= (retention-process-recoveries new) 1))))
  ;; A retry at checkpoint written: the unverified candidate is deleted.
  (multiple-value-bind (new outcome id)
      (claim-thing (make-retention :id 1 :state :retry :checkpoint :written :attempt 2
                                   :next-at 1000 :eligible? nil)
                   *retention-policy* 1000 :token "t1" :generation 1)
    (expect (eq outcome :discarded))
    (expect (equal id "RT-07"))
    (expect (eq (retention-checkpoint new) :none)))
  ;; The claim-time RT-07 waits for RT-02's guards: no discard while another
  ;; retention item is lease-held, nothing written.
  (let ((stale (make-retention :id 2 :state :retry :checkpoint :written :attempt 2
                               :next-at 1000 :eligible? nil)))
    (multiple-value-bind (same outcome id)
        (claim-thing stale *retention-policy* 1000 :token "t2" :generation 1
                     :others (list (retention-held-one :checkpoint :written)))
      (expect (eq outcome :retention-busy))
      (expect (null id))
      (expect (eq same stale)))
    ;; Nor while isolation forbids the claim (another thing's suspect item is due).
    (multiple-value-bind (same outcome id)
        (claim-thing stale *retention-policy* 1000 :token "t2" :generation 1
                     :others (list (make-retention :id 3 :state :retry :attempt 1
                                                   :next-at 1000 :process-recoveries 1)))
      (expect (eq outcome :isolated))
      (expect (null id))
      (expect (eq same stale))))
  ;; A retry that is not due is not claimed, so it is not discarded yet.
  (multiple-value-bind (same outcome id)
      (claim-thing (make-retention :id 1 :state :retry :attempt 2 :next-at 1100 :eligible? nil)
                   *retention-policy* 1000 :token "t1" :generation 1)
    (expect (eq outcome :not-due))
    (expect (null id))
    (expect (eq (retention-state same) :retry))))

(define-example :shimbun-retention "RT-08" "a counted expiry below the limit backs off and keeps checkpoint and count"
  (let ((held (retention-held-one :checkpoint :written :attempt 2 :recoveries 2 :generation 1)))
    (multiple-value-bind (new outcome id)
        (recover-thing held *retention-policy* 1120 1)
      (expect (eq outcome :charged-retry))
      (expect (equal id "RT-08"))
      (expect (eq (retention-state new) :retry))
      (expect (eq (retention-checkpoint new) :written))
      (expect (= (retention-attempt new) 2))
      (expect (= (retention-next-at new) (+ 1120 120)))
      (expect (= (retention-process-recoveries new) 2))
      (expect (null (retention-token new)))
      ;; The old token can no longer act.
      (expect (eq (nth-value 1 (step-thing new *retention-policy* "t1" 1130 :ok))
                  :stale-lease))))
  ;; An earlier process whose free recoveries are used up is counted too.
  (multiple-value-bind (new outcome id)
      (recover-thing (retention-held-one :checkpoint :verified :attempt 2 :recoveries 2 :generation 1)
                     *retention-policy* 1120 2)
    (expect (eq outcome :charged-retry))
    (expect (equal id "RT-08"))
    (expect (eq (retention-checkpoint new) :verified))
    (expect (= (retention-attempt new) 2))
    (expect (= (retention-process-recoveries new) 2))))

(define-example :shimbun-retention "RT-09" "a purge failure below the limit backs off and keeps checkpoint verified"
  (multiple-value-bind (new outcome id)
      (step-thing (retention-held-one :checkpoint :verified :attempt 2 :recoveries 1)
                  *retention-policy* "t1" 1050 :retryable)
    (expect (eq outcome :retry))
    (expect (equal id "RT-09"))
    (expect (eq (retention-state new) :retry))
    (expect (eq (retention-checkpoint new) :verified))
    (expect (= (retention-next-at new) (+ 1050 120)))
    (expect (null (retention-token new)))
    (expect (= (retention-attempt new) 2))
    (expect (= (retention-process-recoveries new) 0))))

(define-example :shimbun-retention "RT-10" "after RT-06 at the limit: failed, process-recoveries reset"
  (dolist (attempt '(5 7))
    (multiple-value-bind (new outcome id)
        (step-thing (retention-held-one :checkpoint :written :attempt attempt :recoveries 1)
                    *retention-policy* "t1" 1050 :retryable)
      (expect (eq outcome :terminal))
      (expect (equal id "RT-10"))
      (expect (eq (retention-state new) :failed))
      (expect (eq (thing-outcome new) :failed))
      (expect (eq (retention-checkpoint new) :none))
      (expect (null (retention-token new)))
      (expect (= (retention-attempt new) attempt))
      (expect (= (retention-process-recoveries new) 0))))
  t)

(define-example :shimbun-retention "RT-10" "after RT-09 at the limit: failed, verified archive kept, process-recoveries reset"
  (multiple-value-bind (new outcome id)
      (step-thing (retention-held-one :checkpoint :verified :attempt 5 :recoveries 1)
                  *retention-policy* "t1" 1050 :retryable)
    (expect (eq outcome :terminal))
    (expect (equal id "RT-10"))
    (expect (eq (retention-state new) :failed))
    (expect (eq (retention-checkpoint new) :verified))
    (expect (null (retention-token new)))
    (expect (= (retention-process-recoveries new) 0))))

(define-example :shimbun-retention "RT-10" "after a counted expired lease at the limit: failed, process-recoveries unchanged"
  (multiple-value-bind (new outcome id)
      (recover-thing (retention-held-one :checkpoint :written :attempt 5 :recoveries 1 :generation 1)
                     *retention-policy* 1120 1)
    (expect (eq outcome :charged-terminal))
    (expect (equal id "RT-10"))
    (expect (eq (retention-state new) :failed))
    (expect (eq (thing-outcome new) :failed))
    (expect (eq (retention-checkpoint new) :none))
    (expect (null (retention-token new)))
    (expect (= (retention-attempt new) 5))
    (expect (= (retention-process-recoveries new) 1))
    (expect (equal (retention-reason new) "lease_expired"))))

(define-example :shimbun-retention "RT-11" "drain release gives the attempt back, keeps checkpoint and count, due at once"
  (multiple-value-bind (new outcome id)
      (release-thing (retention-held-one :checkpoint :written :attempt 3 :recoveries 1)
                     *retention-policy* "t1" 1050)
    (expect (eq outcome :released))
    (expect (equal id "RT-11"))
    (expect (eq (retention-state new) :retry))
    (expect (eq (retention-checkpoint new) :written))
    (expect (= (retention-attempt new) 2))
    (expect (= (retention-next-at new) 1050))
    (expect (= (retention-process-recoveries new) 1))
    (expect (null (retention-token new))))
  ;; A stale token and an expired token write nothing.
  (let ((held (retention-held-one :checkpoint :written :attempt 3)))
    (dolist (case '(("other" . 1050) ("t1" . 1120)))
      (multiple-value-bind (same outcome id)
          (release-thing held *retention-policy* (car case) (cdr case))
        (expect (eq outcome :stale-lease))
        (expect (null id))
        (expect (eq same held)))))
  t)

(define-example :shimbun-retention "RT-16" "a free expiry of an earlier process is due at once at any attempt count"
  (dolist (attempt '(2 5 7))
    (multiple-value-bind (new outcome id)
        (recover-thing (retention-held-one :checkpoint :verified :attempt attempt
                                           :recoveries 1 :generation 1)
                       *retention-policy* 1120 2)
      (expect (eq outcome :free))
      (expect (equal id "RT-16"))
      (expect (eq (retention-state new) :retry))
      (expect (null (thing-outcome new)))
      (expect (eq (retention-checkpoint new) :verified))
      (expect (= (retention-attempt new) (1- attempt)))
      (expect (= (retention-next-at new) 1120))
      (expect (= (retention-process-recoveries new) 2))
      (expect (null (retention-token new)))))
  t)
