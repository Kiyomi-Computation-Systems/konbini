;;;; Shimbun's durable source-fetch work as a caller of the lease functions.
;;;; Source: .plans/characterization/shimbun-feed-state-model.org, "Source
;;;; identity, health, and scheduling machine" and "Fetch-work transition
;;;; table". ADR 0018 gives fetch work the first group only ("Token, expiry
;;;; and drain") and says "A failure charges the source". The failure count
;;;; is stored on the source. The adapter puts it in the lease's FAILURES slot
;;;; and writes it back; the increment, the limit guard and the backoff are the
;;;; library's FAIL and RECOVER.
;;;;
;;;; The thing is the SOURCE with its current fetch work item inside it. The
;;;; policy's ATTEMPT-LIMIT stands for the source's failure threshold, and its
;;;; BACKOFF-BASE for TWICE the refresh interval, BACKOFF-CAP for the backoff cap
;;;; of SH-04. SH-04's delay min(backoff-cap, refresh-interval * 2^n), n >= 1
;;;; after the increment, is then the library's base * 2^(n - 1), capped. The 429/503 Retry-After floor is left out.
;;;;
;;;; Left out: FW-08 (manual admission), FW-10 (housekeeping), FW-11 (a leased
;;;; row deleted while its fetch still runs), manual operations (MO rows),
;;;; source versions and snapshots (one flag, SNAPSHOT-CURRENT?, for FW-06),
;;;; subscriptions, articles, validators, upstream_gone, probes of a
;;;; deactivated source, the next scheduled fetch after a success,
;;;; max-concurrent, the claim gate, and the Retry-After floor. The one-item
;;;; struct cannot hold a leased-invalidated item and new pending work
;;;; together, so FW-02's guard "the source has no =leased-invalidated= work"
;;;; is not represented.

(in-package #:lease-decisions)

(defparameter *fetch-probe-seconds* 21600
  "shimbun.fetch.deactivated-probe-hours, in seconds (6 hours here).")

(defstruct (fetch (:copier nil) (:predicate fetch?))
  "A source with its current fetch work item. WORK is the item's state in the
model, or :NONE. The remaining slots are the source's, except ATTEMPT,
TOKEN, EXPIRES-AT, GENERATION and ELIGIBLE-AT, which are the item's."
  (id 0 :read-only t)
  (work :pending :read-only t
   :type (member :none :pending :leased :leased-invalidated
                 :completed :discarded :cancelled))
  (attempt 0 :read-only t)
  (token nil :read-only t)
  (expires-at nil :read-only t)
  (generation nil :read-only t)
  (eligible-at nil :read-only t)
  (process-recoveries 0 :read-only t)
  (failures 0 :read-only t)
  (next-eligible-at nil :read-only t)
  (health :active :read-only t :type (member :active :deactivated))
  (next-probe-at nil :read-only t)
  (enabled? t :read-only t)
  (snapshot-current? t :read-only t)
  (succeeded? nil :read-only t))

(defun fetch-revise (thing &rest changes)
  "A copy of THING with CHANGES, a property list of slot keywords."
  (apply #'make-fetch
         (append changes
                 (list :id (fetch-id thing) :work (fetch-work thing)
                       :attempt (fetch-attempt thing) :token (fetch-token thing)
                       :expires-at (fetch-expires-at thing)
                       :generation (fetch-generation thing)
                       :eligible-at (fetch-eligible-at thing)
                       :process-recoveries (fetch-process-recoveries thing)
                       :failures (fetch-failures thing)
                       :next-eligible-at (fetch-next-eligible-at thing)
                       :health (fetch-health thing)
                       :next-probe-at (fetch-next-probe-at thing)
                       :enabled? (fetch-enabled? thing)
                       :snapshot-current? (fetch-snapshot-current? thing)
                       :succeeded? (fetch-succeeded? thing)))))

(defun fetch-write-lease (thing lease work &rest changes)
  "THING with the item in WORK and LEASE's attempt, token, expiry, generation,
process-recoveries and failures written back. CHANGES are slot keywords that
win."
  (apply #'fetch-revise thing
         (append changes
                 (list :work work :attempt (lease-attempt lease)
                       :token (lease-token lease)
                       :expires-at (lease-expires-at lease)
                       :generation (lease-generation lease)
                       :process-recoveries (lease-process-recoveries lease)
                       :failures (lease-failures lease)))))

(defun fetch-active-work? (thing)
  (member (fetch-work thing) '(:pending :leased :leased-invalidated)))

(defun fetch-holding? (thing)
  (member (fetch-work thing) '(:leased :leased-invalidated)))

(defun fetch-due? (thing now)
  "fetch-due: the scan's test (health active only: probes are left out)."
  (and (fetch-enabled? thing)
       (eq (fetch-health thing) :active)
       (not (fetch-succeeded? thing))
       (not (fetch-active-work? thing))
       (or (null (fetch-next-eligible-at thing))
           (<= (fetch-next-eligible-at thing) now))))

;;; The small facts.

(defmethod new-thing ((kind (eql :shimbun-fetch)) id now)
  ;; SRC-01 then FW-01: an active source with pending work due at once.
  (make-fetch :id id :work :pending :eligible-at now))

(defmethod thing-kind ((thing fetch)) :shimbun-fetch)
(defmethod thing-id ((thing fetch)) (fetch-id thing))
(defmethod thing-charged ((thing fetch)) (fetch-failures thing))

(defmethod lease-rows ((kind (eql :shimbun-fetch)))
  '("FW-02" "FW-03" "FW-04" "FW-05" "FW-06" "FW-07" "FW-09" "FW-12" "FW-13"))

(defmethod thing-outcome ((thing fetch))
  (cond ((fetch-succeeded? thing) :succeeded)
        ((eq (fetch-health thing) :deactivated) :failed)
        ((and (member (fetch-work thing) '(:cancelled :discarded))
              (not (fetch-enabled? thing)))
         :dropped)
        (t nil)))

;;; The adapter.

(defun fetch-due-time (thing)
  "The time a pending item can be claimed: its eligible-at, or the source's
next-eligible-at when that is later (fetch-permitted)."
  (max (fetch-eligible-at thing)
       (or (fetch-next-eligible-at thing) (fetch-eligible-at thing))))

(defmethod thing-lease ((thing fetch))
  "NIL when the source has no work item (none, completed, discarded or
cancelled)."
  (case (fetch-work thing)
    (:pending
     (make-lease :charges :failures :state :waiting
                 :attempt (fetch-attempt thing)
                 :process-recoveries (fetch-process-recoveries thing)
                 :failures (fetch-failures thing)
                 ;; The later of eligible-at and the source's next-eligible-at.
                 :next-due (fetch-due-time thing)))
    ((:leased :leased-invalidated)
     (make-lease :charges :failures :state :leased
                 :attempt (fetch-attempt thing)
                 :token (fetch-token thing)
                 :expires-at (fetch-expires-at thing)
                 :generation (fetch-generation thing)
                 :process-recoveries (fetch-process-recoveries thing)
                 :failures (fetch-failures thing)))
    (t nil)))

(defmethod thing-next-due ((thing fetch))
  "For an active, enabled source with no work item: the source's
next-eligible-at, when the scan will find it due."
  (and (not (fetch-active-work? thing))
       (fetch-enabled? thing)
       (eq (fetch-health thing) :active)
       (not (fetch-succeeded? thing))
       (fetch-next-eligible-at thing)))

;;; The events.

(defmethod claim-thing ((thing fetch) policy now &key token generation others)
  (if (not (and (eq (fetch-work thing) :pending)
                (fetch-enabled? thing)
                (eq (fetch-health thing) :active)))
      (values thing :not-waiting nil)
      (multiple-value-bind (outcome lease)
          (claim (thing-lease thing) policy now
                 :token token :generation generation
                 :others (remove nil (mapcar #'thing-lease others)))
        (if (eq outcome :claimed)
            (values (fetch-write-lease thing lease :leased) :claimed "FW-02")
            (values thing outcome nil)))))

(defun fetch-unrecoverable? (thing)
  "FW-09's source: leased-invalidated, or leased with no enabled subscription."
  (or (eq (fetch-work thing) :leased-invalidated)
      (not (fetch-enabled? thing))))

(defun fetch-ineligible? (thing)
  "FW-06's guard: the work is unrecoverable, or the FW-03 source-version guard
fails."
  (or (fetch-unrecoverable? thing)
      (not (fetch-snapshot-current? thing))))

(defun fetch-acknowledge (thing token now)
  "FW-06: the holder reports; the item is discarded and the source's schedule
is untouched (SRC-05)."
  (multiple-value-bind (outcome lease) (complete (thing-lease thing) token now)
    (if (eq outcome :completed)
        (values (fetch-write-lease thing lease :discarded) :discarded "FW-06")
        (values thing outcome nil))))

(defmethod step-thing ((thing fetch) policy token now result)
  (cond
    ((not (fetch-holding? thing)) (values thing :stale-lease nil))
    ((fetch-ineligible? thing) (fetch-acknowledge thing token now))
    (t
     (ecase result
       (:ok
        ;; FW-03 with SRC-02: the library's completion. The next scheduled
        ;; fetch is not modelled.
        (multiple-value-bind (outcome lease) (complete (thing-lease thing) token now)
          (if (eq outcome :completed)
              (values (fetch-write-lease thing lease :completed
                                         :failures 0 :succeeded? t
                                         :next-eligible-at nil)
                      :completed "FW-03")
              (values thing outcome nil))))
       (:retryable
        ;; FW-03 with SRC-03 or SRC-04: the library's failure. It counts the
        ;; failure, decides the guard and gives the backoff. The item ends
        ;; either way; the lease's next-due is the source's (SRC-03).
        (multiple-value-bind (outcome lease) (fail (thing-lease thing) policy token now)
          (ecase outcome
            (:stale-lease (values thing :stale-lease nil))
            (:retry
             (values (fetch-write-lease thing lease :completed
                                        :next-eligible-at (lease-next-due lease))
                     :failure-counted "FW-03"))
            (:terminal
             (values (fetch-write-lease thing lease :completed
                                        :health :deactivated
                                        :next-eligible-at nil
                                        :next-probe-at (+ now *fetch-probe-seconds*))
                     :deactivated "FW-03")))))))))

(defun fetch-discard-expired (thing)
  "FW-09: the expired lease is not recovered; the item is discarded and its
token cleared. Nothing of the source changes (SRC-05)."
  (fetch-revise thing :work :discarded :token nil :expires-at nil))

(defmethod recover-thing ((thing fetch) policy now generation)
  (let ((lease (thing-lease thing)))
    (cond
      ((not (fetch-holding? thing)) (values thing :not-leased nil))
      ;; FW-09 is tested first. A stale snapshot is not FW-09's: it is only in
      ;; FW-06's guard, so such an item is recovered below.
      ((fetch-unrecoverable? thing)
       (if (expired? lease now)
           (values (fetch-discard-expired thing) :discarded "FW-09")
           (values thing :not-expired nil)))
      (t
       ;; FW-13, FW-04, FW-12: the library's one recovery function. A charged
       ;; recovery counts one failure in the lease, written back to the source.
       (progn
         (multiple-value-bind (outcome new-lease)
             (recover lease policy now generation)
           (ecase outcome
             ((:not-leased :not-expired) (values thing outcome nil))
             (:free
              ;; FW-13: pending, eligible-at unchanged, attempt given back.
              (values (fetch-write-lease thing new-lease :pending) :free "FW-13"))
             (:charged-retry
              ;; FW-04: the lease's next-due is the source's backoff (SRC-03).
              (values (fetch-write-lease thing new-lease :pending
                                         :next-eligible-at (lease-next-due new-lease))
                      :charged-retry "FW-04"))
             (:charged-terminal
              (values (fetch-write-lease thing new-lease :completed
                                         :health :deactivated
                                         :next-eligible-at nil
                                         :next-probe-at (+ now *fetch-probe-seconds*))
                      :charged-terminal "FW-12")))))))))

(defmethod release-thing ((thing fetch) policy token now)
  (declare (ignore policy))
  (case (fetch-work thing)
    (:leased
     (multiple-value-bind (outcome lease) (release (thing-lease thing) token now)
       (if (eq outcome :released)
           ;; FW-07: pending, eligible-at and the source's schedule unchanged.
           (values (fetch-write-lease thing lease :pending) :released "FW-07")
           (values thing outcome nil))))
    ;; Work invalidated while leased: ADR 0007 puts it under "discarded".
    (:leased-invalidated (fetch-acknowledge thing token now))
    (t (values thing :not-leased nil))))

(defmethod tend-thing ((thing fetch) policy now)
  "FW-01: the scan makes pending work when the source is due."
  (declare (ignore policy))
  (if (fetch-due? thing now)
      (fetch-revise thing :work :pending :attempt 0 :token nil :expires-at nil
                          :generation nil :eligible-at now :snapshot-current? t)
      thing))

(defun fetch-lose-subscription (thing)
  "FW-05: the final enabled subscription is lost. Not a lease event."
  (case (fetch-work thing)
    (:pending (values (fetch-revise thing :work :cancelled :enabled? nil)
                      :cancelled "FW-05"))
    (:leased (values (fetch-revise thing :work :leased-invalidated :enabled? nil)
                     :invalidated "FW-05"))
    (t (values thing :not-active nil))))

;;; Misfits.

(define-misfit :shimbun-fetch "FW-02" :adr-0018-text
  "The same as akaibu-refresh MR-02: the claim needs inputs beyond the lease, the policy and the time (token, generation, the other leases).")

(define-misfit :shimbun-fetch "FW-02" :decided-outside-library
  "FW-02 requires 'eligible-at <= now' and fetch-permitted, whose source part is 'next-eligible-at is absent or <= now'. The library's claim knows one due time, so the adapter computes the item's due time as the later of eligible-at and the source's next-eligible-at. The claim's own guards (enabled subscription, health active, work pending) are the service's.")

(define-misfit :shimbun-fetch "FW-03, FW-04, FW-12" :adr-0018-text
  "These rows are written with fail and recover, functions of the 'attempts and backoff' group, which ADR 0018's table does not give fetch work ('Shimbun fetch work | Token, expiry and drain'). They work on the source's failure count, which the adapter puts in a FAILURES slot that ADR 0018's lease value does not have ('state, attempt, token, expiry, generation, process recoveries and next-due time').")

(define-misfit :shimbun-fetch "FW-03" :decided-outside-library
  "FW-03 with SRC-02: 'reset failures'. complete carries the lease's FAILURES through unchanged, because it cannot tell a success (reset) from FW-06 (SRC-05, unchanged). The caller writes 0 itself. After a completion the slot is the service's, not the library's.")

(define-misfit :shimbun-fetch "FW-12" :model-text
  "Probes of a deactivated source are left out of this caller, and they would not fit fail or recover: SRC-09 says 'leave the failure count unchanged' where the library counts one, and FW-12 applies to a probe whatever the count where the library compares it with the threshold. Fetch is written on the functions for active sources only.")

(define-misfit :shimbun-fetch "FW-03" :library-part-unused
  "fail answers 'retry' with the lease waiting until the next-due time. FW-03 with SRC-03 ends the item ('completed') and retries the source: ADR 0007, 'What differs is only the retry'. The caller takes the counted failure, the guard and the next-due from the returned lease and discards its waiting state. A suite that compares the stored item with the returned lease would see 'completed' against 'waiting'.")

(define-misfit :shimbun-fetch "FW-03, FW-04" :decided-outside-library
  "SH-04's delay, 'the local delay is =min(backoff-cap, refresh-interval * 2^n)=', is the library's backoff only when the policy's base is set to twice the refresh interval. That mapping is the adapter's. The Retry-After floor of SH-04 is left out of this caller; with it the service would raise the library's due time, which no function here allows for.")

(define-misfit :shimbun-fetch "FW-05" :decided-outside-library
  "FW-05 'leased becomes leased-invalidated, keeping its token and expiry so the holder can acknowledge.' The library knows no such state: the adapter maps it to :leased so that token-valid?, expired? and isolation (a held lease) keep working, and the library would complete or recover it like any leased item. The file tests its own state first (like MR-07) and routes to FW-06 or FW-09.")

(define-misfit :shimbun-fetch "FW-06" :decided-outside-library
  "FW-06's guard 'either the state is leased-invalidated, or the FW-03 source-version or enabled-subscription guard fails' is the service's. The token check is the library's complete; its :completed result is turned into 'discarded', and the caller routes before asking, since complete cannot tell a discard from a completion.")

(define-misfit :shimbun-fetch "FW-07" :library-part-unused
  "FW-07: 'The work attempt is given back'. release decrements the attempt and sets next-due to now. The item keeps its attempt only as history (FW-04 says 'attempt history kept') and nothing in the model reads it; it is stored and checked only so the example can see it. The returned next-due is discarded: the item stays due by its unchanged eligible-at and the source's unchanged schedule.")

(define-misfit :shimbun-fetch "FW-07" :model-text
  "The model has FW-07 on 'leased' only and never says what the holder does at drain with leased-invalidated work. ADR 0007 says drain releases work 'back to its waiting state', which a one-way leased-invalidated state cannot do. This file applies FW-06 (discarded, outcome :discarded) with a valid token, because ADR 0007 puts 'work that was invalidated while it was leased' under discarded.")

(define-misfit :shimbun-fetch "FW-09" :model-text
  "FW-09 discards an expired lease of an earlier generation without the free recovery ADR 0007 lines 347-348 prescribe ('Recovery from an earlier generation with process-recoveries below the key: the free recovery above, and process-recoveries rises by one'), and leaves process-recoveries unchanged. expiry-class says :free for it, so the caller must test FW-09 before it asks.")

(define-misfit :shimbun-fetch "FW-09" :decided-outside-library
  "FW-09: '=discarded=; invalidate the token'. The library has a function for ending a lease with a valid token (complete) and for recovery (free-recovery), but none for ending an expired lease without recovering it. The file clears the token and expiry itself and leaves process-recoveries unchanged (a live holder did not report).")

(define-misfit :shimbun-fetch "FW-13" :library-part-unused
  "FW-13: 'pending, due at once, with eligible-at unchanged'. free-recovery returns next-due = now, which the item cannot store: its due time is eligible-at against the source's schedule. So the claim order's 'due longest' reads the item's old eligible-at, and a freely recovered fetch item sorts before a retention item recovered at the same instant.")

;;; Row examples. Policy: lease 300 s, threshold 5, refresh interval 60 s (so
;;; the base is 120 s), cap 3600 s.

(defparameter *fetch-policy*
  (make-policy :lease-seconds 300 :attempt-limit 5 :backoff-base 120
               :backoff-cap 3600 :free-recovery-limit 2))

(defun leased-fetch (&key (attempt 1) (recoveries 0) (generation 1) (now 1000) (failures 0))
  "A source whose work was claimed at NOW by GENERATION; ATTEMPT is the count
after the claim."
  (claim-thing (make-fetch :id 1 :work :pending :attempt (1- attempt)
                           :eligible-at now :failures failures
                           :process-recoveries recoveries)
               *fetch-policy* now :token "t1" :generation generation))

(define-example :shimbun-fetch "FW-02" "claim increments the attempt, stores the lease, waits for the source's backoff"
  (multiple-value-bind (new outcome id)
      (claim-thing (make-fetch :id 1 :work :pending :eligible-at 1000
                               :failures 2 :process-recoveries 1)
                   *fetch-policy* 1000 :token "t1" :generation 7)
    (expect (eq outcome :claimed))
    (expect (equal id "FW-02"))
    (expect (eq (fetch-work new) :leased))
    (expect (= (fetch-attempt new) 1))
    (expect (equal (fetch-token new) "t1"))
    (expect (= (fetch-expires-at new) 1300))
    (expect (eql (fetch-generation new) 7))
    (expect (= (fetch-failures new) 2))
    (expect (= (fetch-process-recoveries new) 1))
    (expect (= (fetch-eligible-at new) 1000)))
  (multiple-value-bind (same outcome id)
      (claim-thing (make-fetch :id 1 :work :pending :eligible-at 1000 :next-eligible-at 1200)
                   *fetch-policy* 1100 :token "t1" :generation 7)
    (expect (eq outcome :not-due))
    (expect (null id))
    (expect (eq (fetch-work same) :pending))))

(define-example :shimbun-fetch "FW-03" "applied failure completes the item, charges the source, backs off"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-fetch :failures 2 :recoveries 1) *fetch-policy* "t1" 1050 :retryable)
    (expect (eq outcome :failure-counted))
    (expect (equal id "FW-03"))
    (expect (eq (fetch-work new) :completed))
    (expect (null (fetch-token new)))
    (expect (= (fetch-failures new) 3))
    ;; SH-04: failure number 3 waits refresh-interval * 2^3.
    (expect (= (fetch-next-eligible-at new) (+ 1050 480)))
    (expect (eq (fetch-health new) :active))
    (expect (= (fetch-process-recoveries new) 0))
    (expect (= (fetch-attempt new) 1))
    (expect (null (thing-outcome new)))
    ;; No work item: no lease; the source tells the simulator when it is next due.
    (expect (null (thing-lease new)))
    (expect (= (thing-next-due new) 1530))
    ;; The scan makes new pending work only once the backoff has passed.
    (expect (eq (fetch-work (tend-thing new *fetch-policy* 1529)) :completed))
    (let ((again (tend-thing new *fetch-policy* 1530)))
      (expect (eq (fetch-work again) :pending))
      (expect (= (fetch-attempt again) 0))
      (expect (= (fetch-eligible-at again) 1530))))
  ;; The first failed attempt waits twice the regular interval.
  (let ((first (step-thing (leased-fetch) *fetch-policy* "t1" 1050 :retryable)))
    (expect (= (fetch-failures first) 1))
    (expect (= (fetch-next-eligible-at first) (+ 1050 120))))
  ;; The cap.
  (expect (= (backoff *fetch-policy* 10) 3600))
  ;; A stale token and an expired token: stale-lease, the thing itself.
  (let ((leased (leased-fetch)))
    (dolist (result '(:ok :retryable))
      (expect (eq (step-thing leased *fetch-policy* "other" 1050 result) leased))
      (expect (eq (nth-value 1 (step-thing leased *fetch-policy* "other" 1050 result))
                  :stale-lease))
      (expect (eq (step-thing leased *fetch-policy* "t1" 1300 result) leased))
      (expect (eq (nth-value 1 (step-thing leased *fetch-policy* "t1" 1300 result))
                  :stale-lease))))
  t)

(define-example :shimbun-fetch "FW-03" "applied failure at the threshold deactivates the source"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-fetch :failures 4 :recoveries 1) *fetch-policy* "t1" 1050 :retryable)
    (expect (eq outcome :deactivated))
    (expect (equal id "FW-03"))
    (expect (eq (fetch-work new) :completed))
    (expect (null (fetch-token new)))
    (expect (= (fetch-failures new) 5))
    (expect (eq (fetch-health new) :deactivated))
    (expect (null (fetch-next-eligible-at new)))
    (expect (= (fetch-next-probe-at new) (+ 1050 *fetch-probe-seconds*)))
    (expect (= (fetch-process-recoveries new) 0))
    (expect (eq (thing-outcome new) :failed))))

(define-example :shimbun-fetch "FW-03" "applied success completes the item, resets failures and process-recoveries"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-fetch :failures 2 :recoveries 1) *fetch-policy* "t1" 1050 :ok)
    (expect (eq outcome :completed))
    (expect (equal id "FW-03"))
    (expect (eq (fetch-work new) :completed))
    (expect (null (fetch-token new)))
    (expect (= (fetch-failures new) 0))
    (expect (= (fetch-process-recoveries new) 0))
    (expect (eq (thing-outcome new) :succeeded)))
  (multiple-value-bind (same outcome id)
      (step-thing (leased-fetch) *fetch-policy* "other" 1050 :ok)
    (expect (eq outcome :stale-lease))
    (expect (null id))
    (expect (eq (fetch-work same) :leased))))

(define-example :shimbun-fetch "FW-04" "counted expiry below the threshold: pending again, one failure, backoff on the source"
  (multiple-value-bind (new outcome id)
      (recover-thing (leased-fetch :attempt 3 :failures 1 :recoveries 2 :generation 1)
                     *fetch-policy* 1300 1)
    (expect (eq outcome :charged-retry))
    (expect (equal id "FW-04"))
    (expect (eq (fetch-work new) :pending))
    (expect (= (fetch-eligible-at new) 1000))
    ;; Attempt history kept; token and expiry cleared.
    (expect (= (fetch-attempt new) 3))
    (expect (null (fetch-token new)))
    (expect (null (fetch-expires-at new)))
    (expect (= (fetch-failures new) 2))
    ;; SH-04: failure number 2 waits refresh-interval * 2^2.
    (expect (= (fetch-next-eligible-at new) (+ 1300 240)))
    (expect (eq (fetch-health new) :active))
    (expect (= (fetch-process-recoveries new) 2))
    ;; FW-02 does not claim the work again before the backoff has passed.
    (expect (eq (nth-value 1 (claim-thing new *fetch-policy* 1539 :token "t2" :generation 1))
                :not-due))
    (expect (eq (nth-value 1 (claim-thing new *fetch-policy* 1540 :token "t2" :generation 1))
                :claimed))
    ;; The late holder's completion is stale.
    (expect (eq (nth-value 1 (step-thing new *fetch-policy* "t1" 1301 :ok)) :stale-lease))))

(define-example :shimbun-fetch "FW-05" "losing the final subscription cancels pending work and invalidates leased work"
  (multiple-value-bind (new outcome id)
      (fetch-lose-subscription (new-thing :shimbun-fetch 1 1000))
    (expect (eq outcome :cancelled))
    (expect (equal id "FW-05"))
    (expect (eq (fetch-work new) :cancelled))
    (expect (not (fetch-enabled? new)))
    (expect (eq (thing-outcome new) :dropped)))
  (let ((leased (leased-fetch :recoveries 1 :failures 2)))
    (multiple-value-bind (new outcome id) (fetch-lose-subscription leased)
      (expect (eq outcome :invalidated))
      (expect (equal id "FW-05"))
      (expect (eq (fetch-work new) :leased-invalidated))
      (expect (equal (fetch-token new) "t1"))
      (expect (= (fetch-expires-at new) 1300))
      (expect (= (fetch-attempt new) 1))
      (expect (= (fetch-process-recoveries new) 1))
      (expect (= (fetch-failures new) 2))
      (expect (null (thing-outcome new)))
      (expect (token-valid? (thing-lease new) "t1" 1050))
      ;; The invalidated work is not claimed again.
      (expect (eq (nth-value 1 (claim-thing new *fetch-policy* 1050 :token "t2" :generation 1))
                  :not-waiting)))))

(define-example :shimbun-fetch "FW-06" "the holder's acknowledgement discards invalidated work and resets process-recoveries"
  (let ((invalidated (fetch-lose-subscription (leased-fetch :recoveries 2 :failures 2))))
    (multiple-value-bind (new outcome id)
        (step-thing invalidated *fetch-policy* "t1" 1050 :ok)
      (expect (eq outcome :discarded))
      (expect (equal id "FW-06"))
      (expect (eq (fetch-work new) :discarded))
      (expect (null (fetch-token new)))
      (expect (= (fetch-process-recoveries new) 0))
      (expect (= (fetch-failures new) 2))
      (expect (null (fetch-next-eligible-at new)))
      (expect (eq (fetch-health new) :active))
      (expect (eq (thing-outcome new) :dropped)))
    (expect (eq (nth-value 1 (step-thing invalidated *fetch-policy* "other" 1050 :ok))
                :stale-lease))
    (expect (eq (step-thing invalidated *fetch-policy* "other" 1050 :ok) invalidated))
    (expect (eq (step-thing invalidated *fetch-policy* "t1" 1300 :ok) invalidated))
    (expect (eq (nth-value 1 (step-thing invalidated *fetch-policy* "t1" 1300 :ok))
                :stale-lease)))
  ;; A stale source version on an enabled source: discarded, and the scan
  ;; makes new work.
  (let ((stale (fetch-revise (leased-fetch :recoveries 1) :snapshot-current? nil)))
    (multiple-value-bind (new outcome id)
        (step-thing stale *fetch-policy* "t1" 1050 :retryable)
      (expect (eq outcome :discarded))
      (expect (equal id "FW-06"))
      (expect (eq (fetch-work new) :discarded))
      (expect (= (fetch-process-recoveries new) 0))
      (expect (= (fetch-failures new) 0))
      (expect (null (thing-outcome new)))
      (expect (eq (fetch-work (tend-thing new *fetch-policy* 1050)) :pending))
      ;; A stale token or an expired token on a stale snapshot: stale-lease.
      (expect (eq (step-thing stale *fetch-policy* "other" 1050 :ok) stale))
      (expect (eq (nth-value 1 (step-thing stale *fetch-policy* "t1" 1300 :ok))
                  :stale-lease)))))

(define-example :shimbun-fetch "FW-07" "drain release gives the attempt back, keeps eligible-at, schedule and process-recoveries"
  (multiple-value-bind (new outcome id)
      (release-thing (leased-fetch :attempt 3 :recoveries 1 :failures 2)
                     *fetch-policy* "t1" 1050)
    (expect (eq outcome :released))
    (expect (equal id "FW-07"))
    (expect (eq (fetch-work new) :pending))
    (expect (= (fetch-attempt new) 2))
    (expect (= (fetch-eligible-at new) 1000))
    (expect (null (fetch-token new)))
    (expect (= (fetch-process-recoveries new) 1))
    (expect (= (fetch-failures new) 2))
    (expect (null (fetch-next-eligible-at new)))
    ;; Due at once: the next claim may take it.
    (expect (eq (nth-value 1 (claim-thing new *fetch-policy* 1050 :token "t2" :generation 2))
                :claimed)))
  (expect (eq (nth-value 1 (release-thing (leased-fetch) *fetch-policy* "other" 1050))
              :stale-lease))
  ;; Drain on leased-invalidated work: FW-06 with a valid token.
  (let ((invalidated (fetch-lose-subscription (leased-fetch :recoveries 2 :failures 2))))
    (multiple-value-bind (new outcome id)
        (release-thing invalidated *fetch-policy* "t1" 1050)
      (expect (eq outcome :discarded))
      (expect (equal id "FW-06"))
      (expect (eq (fetch-work new) :discarded))
      (expect (null (fetch-token new)))
      (expect (= (fetch-process-recoveries new) 0))
      (expect (= (fetch-failures new) 2)))
    (expect (eq (release-thing invalidated *fetch-policy* "other" 1050) invalidated))
    (expect (eq (nth-value 1 (release-thing invalidated *fetch-policy* "other" 1050))
                :stale-lease))
    (expect (eq (nth-value 1 (release-thing invalidated *fetch-policy* "t1" 1300))
                :stale-lease))))

(define-example :shimbun-fetch "FW-09" "an expired lease that cannot be recovered is discarded, before free or charged"
  (let* ((invalidated (fetch-lose-subscription (leased-fetch :recoveries 1 :failures 2)))
         (lease (thing-lease invalidated)))
    ;; The library alone would call this expiry free.
    (expect (eq (expiry-class lease *fetch-policy* 1300 2) :free))
    (multiple-value-bind (new outcome id)
        (recover-thing invalidated *fetch-policy* 1300 2)
      (expect (eq outcome :discarded))
      (expect (equal id "FW-09"))
      (expect (eq (fetch-work new) :discarded))
      (expect (null (fetch-token new)))
      (expect (= (fetch-process-recoveries new) 1))
      (expect (= (fetch-failures new) 2))
      (expect (null (fetch-next-eligible-at new)))
      (expect (eq (thing-outcome new) :dropped)))
    (expect (eq (nth-value 1 (recover-thing invalidated *fetch-policy* 1299 2)) :not-expired)))
  ;; A leased item whose source has no enabled subscription.
  (multiple-value-bind (new outcome id)
      (recover-thing (fetch-revise (leased-fetch :recoveries 2) :enabled? nil)
                     *fetch-policy* 1300 1)
    (expect (eq outcome :discarded))
    (expect (equal id "FW-09"))
    (expect (eq (fetch-work new) :discarded))
    (expect (= (fetch-process-recoveries new) 2))
    (expect (= (fetch-failures new) 0))))

(define-example :shimbun-fetch "FW-12" "counted expiry at the threshold completes the item and deactivates the source"
  (multiple-value-bind (new outcome id)
      (recover-thing (leased-fetch :failures 4 :recoveries 2 :generation 1)
                     *fetch-policy* 1300 1)
    (expect (eq outcome :charged-terminal))
    (expect (equal id "FW-12"))
    (expect (eq (fetch-work new) :completed))
    (expect (null (fetch-token new)))
    (expect (= (fetch-failures new) 5))
    (expect (eq (fetch-health new) :deactivated))
    (expect (null (fetch-next-eligible-at new)))
    (expect (= (fetch-next-probe-at new) (+ 1300 *fetch-probe-seconds*)))
    (expect (= (fetch-process-recoveries new) 2))
    (expect (eq (thing-outcome new) :failed))))

(define-example :shimbun-fetch "FW-13" "free recovery: pending, attempt given back, process-recoveries up, no failure"
  (multiple-value-bind (new outcome id)
      (recover-thing (leased-fetch :attempt 3 :recoveries 1 :failures 2 :generation 1)
                     *fetch-policy* 1300 2)
    (expect (eq outcome :free))
    (expect (equal id "FW-13"))
    (expect (eq (fetch-work new) :pending))
    (expect (= (fetch-eligible-at new) 1000))
    (expect (= (fetch-attempt new) 2))
    (expect (null (fetch-token new)))
    (expect (= (fetch-process-recoveries new) 2))
    (expect (= (fetch-failures new) 2))
    (expect (null (fetch-next-eligible-at new)))
    (expect (eq (fetch-health new) :active))
    ;; Claimable at once.
    (expect (eq (nth-value 1 (claim-thing new *fetch-policy* 1300 :token "t2" :generation 2))
                :claimed)))
  ;; The bound: at the free-recovery limit the same expiry is counted (FW-04).
  (multiple-value-bind (new outcome id)
      (recover-thing (leased-fetch :recoveries 2 :generation 1) *fetch-policy* 1300 2)
    (expect (eq outcome :charged-retry))
    (expect (equal id "FW-04"))
    (expect (= (fetch-failures new) 1))
    (expect (= (fetch-process-recoveries new) 2)))
  ;; A stale source version is not FW-09's: the item is recovered, free here
  ;; and counted (FW-04) for the same generation.
  (let ((stale (fetch-revise (leased-fetch :recoveries 1) :snapshot-current? nil)))
    (multiple-value-bind (new outcome id) (recover-thing stale *fetch-policy* 1300 2)
      (expect (eq outcome :free))
      (expect (equal id "FW-13"))
      (expect (eq (fetch-work new) :pending))
      (expect (= (fetch-process-recoveries new) 2)))
    (multiple-value-bind (new outcome id) (recover-thing stale *fetch-policy* 1300 1)
      (expect (eq outcome :charged-retry))
      (expect (equal id "FW-04"))
      (expect (eq (fetch-work new) :pending))
      (expect (= (fetch-failures new) 1))
      (expect (= (fetch-process-recoveries new) 1)))))

(define-example :shimbun-fetch "FW-01" "the scan makes pending work for a due source with none"
  (let* ((done (fetch-revise (new-thing :shimbun-fetch 1 1000)
                             :work :completed :failures 1 :next-eligible-at 1100))
         (made (tend-thing done *fetch-policy* 1100)))
    (expect (eq (fetch-work made) :pending))
    (expect (= (fetch-eligible-at made) 1100))
    (expect (= (fetch-failures made) 1))
    (expect (eq (fetch-work (tend-thing done *fetch-policy* 1099)) :completed))
    (expect (eq (fetch-work (tend-thing (leased-fetch) *fetch-policy* 2000)) :leased))))

(define-example :shimbun-fetch "FW-04" "a lease that charges failures and has no count is an error, never the attempt"
  (let ((lease (make-lease :charges :failures :state :leased :attempt 1 :token "t1"
                           :expires-at 1300 :generation 1)))
    (expect (handler-case (progn (recover lease *fetch-policy* 1300 1) nil)
              (lease-mode-error () t)))
    (expect (handler-case (progn (fail lease *fetch-policy* "t1" 1050) nil)
              (lease-mode-error () t)))
    (expect (handler-case
                (progn (fail (make-lease :charges :attempt :failures 2 :state :leased
                                         :attempt 1 :token "t1" :expires-at 1300
                                         :generation 1)
                             *fetch-policy* "t1" 1050)
                       nil)
              (lease-mode-error () t)))))
