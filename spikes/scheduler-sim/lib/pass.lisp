;;;; Spike 5, the pass work of one timer tick (ADR 0017, "Scheduler tick",
;;;; "Retention lease and attempts", "Orphan retention"; the feed state model,
;;;; "Retention-work machine", RT-01 to RT-10, RT-14, RT-15, SRC-12 to 14).
;;;;
;;;; Pure: no clock, no random source, no global state. Every function takes
;;;; the time as NOW (double-float seconds) and returns new values. Articles
;;;; have no identity here: a backlog is a number of rows waiting. At most
;;;; one retention work item exists. After its claim it needs three steps,
;;;; each one local transaction: RT-03 archive write, RT-04 verification,
;;;; RT-05 purge.
;;;;
;;;; Left out (INTERFACES.org): process death, generations (RT-16), drain
;;;; (RT-11), subject purge (RT-12), article identity, stars, RT-07.

(in-package #:scheduler-sim)

;;; The load, the budget, the state.

(defstruct pass-load
  "Arrivals per hour, and the chance that one retention step fails."
  (eligible-per-hour 0 :read-only t)           ; retention-eligible articles (RT-01)
  (archive-expiry-per-hour 0 :read-only t)     ; RT-14 rows
  (marker-per-hour 0 :read-only t)             ; RT-15 rows
  (orphan-per-hour 0 :read-only t)             ; collectable rows (SRC-12 to 14)
  (maintenance-per-hour 0 :read-only t)        ; MO-07, FW-10, RT-13, RT-17 rows
  (failure-probability 0d0 :read-only t))      ; RT-06 and RT-09

(defstruct pass-budget
  "What one timer tick may still spend (ADR 0017, \"Scheduler tick\")."
  (retention 100 :read-only t)
  (collection 100 :read-only t)
  (maintenance 100 :read-only t))

(defun new-pass-budget ()
  (make-pass-budget))

;; The one retention work item. PHASE is :pending (RT-01), :retry (RT-06,
;; RT-08, RT-09) or :held (a lease-held state; CHECKPOINT says which one:
;; :none = leased, :written = archive-written, :verified = archive-verified).
(defstruct retention-item
  (phase :pending :read-only t)
  (checkpoint :none :read-only t)
  (attempts 0 :read-only t)
  (next-at nil :read-only t)
  (token nil :read-only t)
  (claimed-at nil :read-only t)
  (expiry nil :read-only t))

(defparameter *pass-classes* '(:selection :archive-expiry :marker :orphan :maintenance))

(defstruct (pass-state (:constructor %make-pass-state))
  (load nil :read-only t)
  (time 0d0 :read-only t)
  (backlog '(:selection 0 :archive-expiry 0 :marker 0 :orphan 0 :maintenance 0) :read-only t)
  (carry '(:selection 0d0 :archive-expiry 0d0 :marker 0d0 :orphan 0d0 :maintenance 0d0)
   :read-only t)
  (item nil :read-only t))

(defun make-pass-state (load)
  (check-type load pass-load)
  (%make-pass-state :load load))

(defun pass-state-with (state &rest changes)
  "A copy of STATE with CHANGES (keyword and value pairs; the first wins)."
  (apply #'%make-pass-state
         (append changes
                 (list :load (pass-state-load state)
                       :time (pass-state-time state)
                       :backlog (pass-state-backlog state)
                       :carry (pass-state-carry state)
                       :item (pass-state-item state)))))

(defun retention-item-with (item &rest changes)
  (apply #'make-retention-item
         (append changes
                 (list :phase (retention-item-phase item)
                       :checkpoint (retention-item-checkpoint item)
                       :attempts (retention-item-attempts item)
                       :next-at (retention-item-next-at item)
                       :token (retention-item-token item)
                       :claimed-at (retention-item-claimed-at item)
                       :expiry (retention-item-expiry item)))))

(defun pass-budget-with (budget &rest changes)
  (apply #'make-pass-budget
         (append changes
                 (list :retention (pass-budget-retention budget)
                       :collection (pass-budget-collection budget)
                       :maintenance (pass-budget-maintenance budget)))))

(defun pass-backlog (state)
  (pass-state-backlog state))

(defun pass-count (state class)
  (getf (pass-state-backlog state) class))

(defun pass-count-minus (state class n)
  "The backlog plist of STATE with N rows fewer in CLASS."
  (mapcan (lambda (c) (list c (if (eq c class)
                                  (- (pass-count state c) n)
                                  (pass-count state c))))
          *pass-classes*))

(defun pass-lease (state)
  "NIL, or (values claimed-at expiry) of the retention lease."
  (let ((item (pass-state-item state)))
    (when (and item (eq (retention-item-phase item) :held))
      (values (retention-item-claimed-at item) (retention-item-expiry item)))))

;;; Arrivals.

(defun pass-class-rate (load class)
  (float (ecase class
           (:selection (pass-load-eligible-per-hour load))
           (:archive-expiry (pass-load-archive-expiry-per-hour load))
           (:marker (pass-load-marker-per-hour load))
           (:orphan (pass-load-orphan-per-hour load))
           (:maintenance (pass-load-maintenance-per-hour load)))
         1d0))

(defun pass-arrive (state now)
  "STATE with the arrivals since its last arrival time, up to NOW, added to
its backlogs: rate times elapsed time; the fraction carries over."
  (let ((elapsed (- now (pass-state-time state))))
    (if (<= elapsed 0)
        state
        (let* ((load (pass-state-load state))
               (totals (mapcar (lambda (class)
                                 (+ (getf (pass-state-carry state) class)
                                    (/ (* (pass-class-rate load class) elapsed) 3600d0)))
                               *pass-classes*)))
          (pass-state-with
           state
           :time now
           :backlog (mapcan (lambda (class total)
                              (list class (+ (pass-count state class) (floor total))))
                            *pass-classes* totals)
           :carry (mapcan (lambda (class total) (list class (- total (floor total))))
                          *pass-classes* totals))))))

;;; The backoff and the lease.

(defun retention-backoff (attempts)
  "ADR 0017: 60 seconds after the first attempt, doubling, capped at 3600."
  (float (min 3600 (* 60 (expt 2 (max 0 (1- attempts))))) 1d0))

(defun retention-lease-valid? (item now token)
  "The token is the item's and NOW is not past the expiry (ADR 0017, \"Fetch
lease\": the same rule for every step a lease holder takes)."
  (and (equal token (retention-item-token item))
       (<= now (retention-item-expiry item))))

;; JUDGEMENT: no record renews or extends the retention lease. RT-02 sets the
;; expiry once; RT-03, RT-04 and RT-05 only check it ("lease token valid"),
;; and ADR 0017 says an item the batch limit stops "keeps its lease". So no
;; step moves the expiry here. (A search of ADR 0017, ADR 0007 and the feed
;; state model for renew/extend found nothing.)

(defun retention-retry-item (item now keep-checkpoint?)
  "The item after RT-06, RT-08 or RT-09 below the attempt limit. RT-08 keeps
the checkpoint. RT-06 (a failed write or verification) resets it to none, as
the unverified candidate is deleted. RT-09 (a failed purge) is from verified
and keeps it, so a purge is never lost."
  (retention-item-with item
                       :phase :retry
                       :checkpoint (if keep-checkpoint? (retention-item-checkpoint item) :none)
                       :next-at (+ now (retention-backoff (retention-item-attempts item)))
                       :token nil :claimed-at nil :expiry nil))

;;; Recovery (RT-08, RT-10 after an expired lease). Runs in the recovery
;;; phase of every tick.

(defun pass-recover (state now keys &key (random 0.5d0))
  "(values state outcome): :nothing, :charged (RT-08) or :failed (RT-10)."
  (declare (ignore random))
  (let ((item (pass-state-item state)))
    ;; JUDGEMENT: "lease expiry passed" is NOW strictly after the expiry, the
    ;; same test the lease holder's steps use (stale only when NOW is past it),
    ;; so at NOW = expiry the holder may still step and recovery does nothing.
    (if (and item
             (eq (retention-item-phase item) :held)
             (> now (retention-item-expiry item)))
        (if (>= (retention-item-attempts item) (keys-retention-max-attempts keys))
            (values (pass-state-with state :item nil) :failed)
            (values (pass-state-with state :item (retention-retry-item item now t)) :charged))
        (values state :nothing))))

;;; One step.

(defun retention-spent (budget)
  ;; Every retention transaction costs one row of the retention budget.
  (pass-budget-with budget :retention (1- (pass-budget-retention budget))))

(defun retention-fail-step (state budget now keys)
  "RT-06 or RT-09 (below the limit), or RT-10 at it."
  (let ((item (pass-state-item state)))
    (if (>= (retention-item-attempts item) (keys-retention-max-attempts keys))
        (values (pass-state-with state :item nil) (retention-spent budget) :retention-failed)
        (values (pass-state-with state :item (retention-retry-item
                                       item now (eq (retention-item-checkpoint item) :verified)))
                (retention-spent budget) :retention-retry))))

(defun retention-holder-step (state budget now token random)
  "The lease holder's next step, or the stale outcome."
  (let* ((item (pass-state-item state))
         (load (pass-state-load state)))
    (cond
      ((not (retention-lease-valid? item now token))
       ;; JUDGEMENT: a stale step changes nothing in the state, and the
       ;; holder gives up the tick's retention work: it spends the rest of the
       ;; retention budget. Otherwise the scheduler would meet the same stale
       ;; item on every call until the budget ran out (100 stale steps), and
       ;; no other claim is possible while the item holds its lease anyway.
       ;; Recovery, at the start of the next tick, releases it. The records
       ;; do not say what a stale holder does next.
       (values state (pass-budget-with budget :retention 0) :retention-stale-lease))
      ((< random (pass-load-failure-probability load))
       (values state budget :retention-failing))
      (t
       (ecase (retention-item-checkpoint item)
         (:none (values (pass-state-with
                         state :item (retention-item-with item :checkpoint :written))
                        (retention-spent budget) :archive-write))
         (:written (values (pass-state-with
                            state :item (retention-item-with item :checkpoint :verified))
                           (retention-spent budget) :archive-verify))
         (:verified (values (pass-state-with state :item nil)
                            (retention-spent budget) :purge)))))))

(defun retention-claim-step (state budget now keys token)
  "RT-02. The lease expires KEYS-RETENTION-LEASE-SECONDS after NOW."
  (let ((item (pass-state-item state)))
    (values (pass-state-with
             state
             :item (retention-item-with
                    item
                    :phase :held
                    :attempts (1+ (retention-item-attempts item))
                    :token token :claimed-at now
                    :expiry (+ now (float (keys-retention-lease-seconds keys) 1d0))
                    :next-at nil))
            (retention-spent budget)
            :retention-claim)))

(defun retention-claimable? (item now)
  "RT-02's guard on the item: pending, or retry and due."
  (ecase (retention-item-phase item)
    (:pending t)
    (:retry (<= (retention-item-next-at item) now))
    (:held nil)))

(defun pass-next-step (state budget now keys token &key (random 0.5d0))
  "One local transaction. (values state budget step); STEP is NIL when the
budget is spent or nothing is due.

Order of the retention budget (ADR 0017): the item that holds the lease, then
other due retention work (the claim), then archive expiry and marker cleanup,
and selection last. Collection and maintenance have budgets of their own."
  (check-type now double-float)
  (let ((item (pass-state-item state))
        (retention (pass-budget-retention budget)))
    (cond
      ;; 1. The item that holds the retention lease.
      ((and (plusp retention) item (eq (retention-item-phase item) :held))
       (multiple-value-bind (state budget step)
           (retention-holder-step state budget now token random)
         (if (eq step :retention-failing)
             (retention-fail-step state budget now keys)
             (values state budget step))))
      ;; 2. Other due retention work: the claim (RT-02).
      ((and (plusp retention) item (retention-claimable? item now))
       (retention-claim-step state budget now keys token))
      ;; 3. Archive expiry (RT-14), one short transaction per article, then
      ;;    marker cleanup (RT-15). JUDGEMENT: each costs one row, and
      ;;    archive expiry comes before marker cleanup because the ADR names
      ;;    them in that order (the ADR does not rank the two).
      ((and (plusp retention) (plusp (pass-count state :archive-expiry)))
       (values (pass-state-with state :backlog (pass-count-minus state :archive-expiry 1))
               (retention-spent budget) :archive-expiry))
      ((and (plusp retention) (plusp (pass-count state :marker)))
       (values (pass-state-with state :backlog (pass-count-minus state :marker 1))
               (retention-spent budget) :marker-cleanup))
      ;; 4. Selection (RT-01), last. JUDGEMENT: one row per selected article,
      ;;    and an article is selected only when no retention work item
      ;;    exists. The ADR leases "one item at a time" but says nothing
      ;;    about how many pending items may wait; the interface says at most
      ;;    one item, so selection waits for it. An item always starts at the
      ;;    checkpoint none (RT-01's "already verified" start is not modeled).
      ((and (plusp retention) (null item) (plusp (pass-count state :selection)))
       (values (pass-state-with state
                                :backlog (pass-count-minus state :selection 1)
                                :item (make-retention-item))
               (retention-spent budget) :retention-selection))
      ;; 5. Orphan collection. JUDGEMENT: SRC-13 takes "as many collectable
      ;;    rows as the budget has left" in one transaction, so one call
      ;;    removes min(backlog, budget) rows and costs that many rows. The
      ;;    ADR's "continuing a source that is already collecting before it
      ;;    marks another" is not modeled: sources have no identity here.
      ((and (plusp (pass-budget-collection budget)) (plusp (pass-count state :orphan)))
       (let ((n (min (pass-count state :orphan) (pass-budget-collection budget))))
         (values (pass-state-with state :backlog (pass-count-minus state :orphan n))
                 (pass-budget-with budget :collection (- (pass-budget-collection budget) n))
                 :orphan-collection)))
      ;; 6. Maintenance. JUDGEMENT: the records give no batch rule for the
      ;;    housekeeping rows (MO-07, FW-10, RT-13, RT-17), so one call is
      ;;    one row and one transaction, and costs one row.
      ((and (plusp (pass-budget-maintenance budget)) (plusp (pass-count state :maintenance)))
       (values (pass-state-with state :backlog (pass-count-minus state :maintenance 1))
               (pass-budget-with budget :maintenance (1- (pass-budget-maintenance budget)))
               :maintenance))
      (t (values state budget nil)))))

;;; Examples.

(defun pass-example-run (state budget now keys count &key (random 0.5d0) (token :t1))
  "Call PASS-NEXT-STEP COUNT times at NOW. (values state budget steps)."
  (nlet walk ((state state) (budget budget) (steps '()) (left count))
    (if (zerop left)
        (values state budget (nreverse steps))
        (multiple-value-bind (state budget step)
            (pass-next-step state budget now keys token :random random)
          (walk state budget (cons step steps) (1- left))))))

(defun pass-example-state (&rest load-arguments)
  "A state after one hour of arrivals at LOAD-ARGUMENTS (rates per hour)."
  (pass-arrive (make-pass-state (apply #'make-pass-load load-arguments)) 3600d0))

(define-example "pass" "RT-01..RT-05" "an item goes selection, claim, write, verify, purge; the claim sets the expiry"
  (let ((keys (make-keys)))
    (multiple-value-bind (state budget steps)
        (pass-example-run (pass-example-state :eligible-per-hour 1) (new-pass-budget) 3600d0 keys 6)
      (expect (equal steps '(:retention-selection :retention-claim :archive-write
                             :archive-verify :purge nil)))
      (expect (null (pass-lease state)))
      (expect (= (pass-budget-retention budget) 95))
      (expect (= (getf (pass-backlog state) :selection) 0)))
    ;; The four calls after the item exists, with the lease and checkpoint between them.
    (let* ((state (pass-state-with (pass-example-state)
                                   :item (make-retention-item))))
      (multiple-value-bind (state budget step) (pass-next-step state (new-pass-budget) 3600d0 keys :t1)
        (expect (eq step :retention-claim))
        (multiple-value-bind (claimed expiry) (pass-lease state)
          (expect (= claimed 3600d0))
          (expect (= expiry 3900d0)))
        (expect (= (retention-item-attempts (pass-state-item state)) 1))
        (multiple-value-bind (state budget step) (pass-next-step state budget 3610d0 keys :t1)
          (expect (eq step :archive-write))
          (expect (eq (retention-item-checkpoint (pass-state-item state)) :written))
          (multiple-value-bind (state budget step) (pass-next-step state budget 3620d0 keys :t1)
            (expect (eq step :archive-verify))
            (expect (eq (retention-item-checkpoint (pass-state-item state)) :verified))
            (multiple-value-bind (state budget step) (pass-next-step state budget 3630d0 keys :t1)
              (expect (eq step :purge))
              (expect (null (pass-state-item state)))
              (expect (= (pass-budget-retention budget) 96)))))))))

(define-example "pass" "RT-02" "the lease length follows the key, and no later step moves the expiry"
  (let* ((keys (make-keys :retention-lease-seconds 600))
         (state (pass-state-with (pass-example-state) :item (make-retention-item))))
    (multiple-value-bind (state budget) (pass-next-step state (new-pass-budget) 3600d0 keys :t1)
      (expect (= (nth-value 1 (pass-lease state)) 4200d0))
      (multiple-value-bind (state) (pass-next-step state budget 3650d0 keys :t1)
        (expect (= (nth-value 1 (pass-lease state)) 4200d0))
        (expect (= (nth-value 0 (pass-lease state)) 3600d0))))))

(define-example "pass" "RT-02" "a retry item is not claimed before its next-at, and is claimed from then on"
  (let* ((keys (make-keys))
         (state (pass-state-with (pass-example-state)
                                 :item (make-retention-item :phase :retry :next-at 4000d0
                                                            :attempts 1 :checkpoint :written))))
    (expect (null (nth-value 2 (pass-next-step state (new-pass-budget) 3999d0 keys :t1))))
    (multiple-value-bind (state budget step) (pass-next-step state (new-pass-budget) 4000d0 keys :t1)
      (declare (ignore budget))
      (expect (eq step :retention-claim))
      (expect (= (retention-item-attempts (pass-state-item state)) 2))
      ;; The claim resumes from the kept checkpoint: the next step is the verification.
      (expect (eq (nth-value 2 (pass-next-step state (new-pass-budget) 4001d0 keys :t1))
                  :archive-verify)))))

(define-example "pass" "ADR 0017 tick" "the retention budget is spent leased item, then due work, then expiry and markers, then selection"
  (let* ((keys (make-keys))
         ;; One eligible article a second; archive-expiry rows at half that rate.
         (state (pass-arrive (make-pass-state (make-pass-load :eligible-per-hour 3600
                                                              :archive-expiry-per-hour 1800
                                                              :marker-per-hour 1800))
                             2d0)))
    ;; 2 eligible, 1 expiry row, 1 marker row: expiry, marker, selection come in that order.
    (expect (equal (pass-backlog state)
                   '(:selection 2 :archive-expiry 1 :marker 1 :orphan 0 :maintenance 0)))
    (multiple-value-bind (state budget steps) (pass-example-run state (new-pass-budget) 2d0 keys 3)
      (expect (equal steps '(:archive-expiry :marker-cleanup :retention-selection)))
      (let ((state (pass-arrive state 4d0)))
        ;; More expiry and marker rows have arrived; the item exists but has no lease:
        ;; due work (the claim) comes before expiry and markers.
        (expect (plusp (getf (pass-backlog state) :archive-expiry)))
        (multiple-value-bind (state budget step) (pass-next-step state budget 4d0 keys :t1)
          (expect (eq step :retention-claim))
          ;; Now the leased item comes before the expiry and marker rows still waiting.
          (expect (plusp (getf (pass-backlog state) :archive-expiry)))
          (multiple-value-bind (state budget steps) (pass-example-run state budget 5d0 keys 2)
            (expect (equal steps '(:archive-write :archive-verify)))
            (multiple-value-bind (state budget step) (pass-next-step state budget 6d0 keys :t1)
              (expect (eq step :purge))
              ;; Selection is last: expiry and markers, then the second selection.
              (multiple-value-bind (state budget steps) (pass-example-run state budget 7d0 keys 3)
                (declare (ignore budget))
                (expect (equal (first steps) :archive-expiry))
                (expect (eq (car (last steps)) :retention-selection))
                (expect (pass-state-item state))))))))))

(define-example "pass" "ADR 0017 tick" "selection is refused while an item exists"
  (let* ((keys (make-keys))
         (state (pass-state-with (pass-example-state :eligible-per-hour 5)
                                 :item (make-retention-item :phase :retry :next-at 9999d0
                                                            :attempts 1))))
    ;; The item waits for 9999; 5 articles are eligible but none is selected.
    (expect (null (nth-value 2 (pass-next-step state (new-pass-budget) 3600d0 keys :t1))))))

(define-example "pass" "ADR 0017 tick" "a tick's retention budget of 100 stops the work; the next budget continues the leased item first"
  (let* ((keys (make-keys))
         (state (pass-arrive (make-pass-state (make-pass-load :eligible-per-hour 3600
                                                              :archive-expiry-per-hour 360000))
                             1d0)))
    ;; Leave exactly 2 rows: selection is last, so give expiry rows first by
    ;; starting from a state that already holds the leased item.
    (let ((state (pass-state-with state :item (make-retention-item))))
      (multiple-value-bind (state budget steps)
          (pass-example-run state (make-pass-budget :retention 2) 1d0 keys 5)
        (expect (equal steps '(:retention-claim :archive-write nil nil nil)))
        (expect (= (pass-budget-retention budget) 0))
        (expect (pass-lease state))
        ;; 100 expiry rows are waiting; the new budget still goes to the leased item first.
        (expect (>= (getf (pass-backlog state) :archive-expiry) 100))
        (multiple-value-bind (state budget steps)
            (pass-example-run state (new-pass-budget) 61d0 keys 3)
          (declare (ignore budget))
          (expect (equal steps '(:archive-verify :purge :archive-expiry)))
          (expect (null (pass-lease state))))))))

(define-example "pass" "ADR 0017 tick" "each budget is 100 rows: retention, collection and maintenance stop at 100"
  (let* ((keys (make-keys))
         (state (pass-example-state :archive-expiry-per-hour 150 :orphan-per-hour 250
                                    :maintenance-per-hour 120)))
    (multiple-value-bind (state budget steps) (pass-example-run state (new-pass-budget) 3600d0 keys 220)
      (expect (= (count :archive-expiry steps) 100))
      (expect (= (count :orphan-collection steps) 1))   ; one batch takes the whole budget
      (expect (= (count :maintenance steps) 100))
      (expect (= (count nil steps) 19))
      (expect (equal (pass-backlog state)
                     '(:selection 0 :archive-expiry 50 :marker 0 :orphan 150 :maintenance 20)))
      (expect (equal (list (pass-budget-retention budget) (pass-budget-collection budget)
                           (pass-budget-maintenance budget))
                     '(0 0 0))))
    (expect (equal (list (pass-budget-retention (new-pass-budget))
                         (pass-budget-collection (new-pass-budget))
                         (pass-budget-maintenance (new-pass-budget)))
                   '(100 100 100)))))

(define-example "pass" "SRC-13/14" "collection takes the rows left in its budget, and the last batch ends the backlog"
  (let* ((keys (make-keys))
         (state (pass-example-state :orphan-per-hour 30)))
    (multiple-value-bind (state budget step)
        (pass-next-step state (make-pass-budget :collection 20) 3600d0 keys :t1)
      (expect (eq step :orphan-collection))
      (expect (= (getf (pass-backlog state) :orphan) 10))
      (expect (= (pass-budget-collection budget) 0))
      (multiple-value-bind (state budget step) (pass-next-step state (new-pass-budget) 3600d0 keys :t1)
        (expect (eq step :orphan-collection))
        (expect (= (getf (pass-backlog state) :orphan) 0))
        (expect (= (pass-budget-collection budget) 90))))))

(define-example "pass" "RT-03" "a step after the expiry is stale and changes nothing; the budget's retention rows end"
  (let* ((keys (make-keys))
         (state (pass-example-state :orphan-per-hour 5)))
    (multiple-value-bind (state budget)
        (pass-next-step (pass-state-with state :item (make-retention-item))
                        (new-pass-budget) 3600d0 keys :t1)
      ;; The lease runs to 3900. At exactly 3900 the step still works (not past it).
      (expect (eq (nth-value 2 (pass-next-step state budget 3900d0 keys :t1)) :archive-write))
      (multiple-value-bind (after budget-after step) (pass-next-step state budget 3900.5d0 keys :t1)
        (expect (eq step :retention-stale-lease))
        (expect (eq after state))
        (expect (eq (retention-item-checkpoint (pass-state-item after)) :none))
        (expect (= (pass-budget-retention budget-after) 0))
        ;; The other budgets are untouched: collection still runs.
        (expect (eq (nth-value 2 (pass-next-step after budget-after 3900.5d0 keys :t1))
                    :orphan-collection))))))

(define-example "pass" "RT-04" "a step with another token is stale, at every step of the item"
  (let* ((keys (make-keys))
         (state (pass-state-with (pass-example-state) :item (make-retention-item))))
    (multiple-value-bind (state budget) (pass-next-step state (new-pass-budget) 3600d0 keys :t1)
      (multiple-value-bind (state budget) (pass-next-step state budget 3601d0 keys :t1)
        ;; Checkpoint written: the verification, with the wrong token, is stale.
        (multiple-value-bind (after budget-after step) (pass-next-step state budget 3602d0 keys :t2)
          (declare (ignore budget-after))
          (expect (eq step :retention-stale-lease))
          (expect (eq after state)))
        (multiple-value-bind (state budget) (pass-next-step state budget 3602d0 keys :t1)
          ;; Checkpoint verified: the purge, with the wrong token, is stale; the item stays.
          (multiple-value-bind (after budget-after step) (pass-next-step state budget 3603d0 keys :t2)
            (declare (ignore budget-after))
            (expect (eq step :retention-stale-lease))
            (expect (eq after state))
            (expect (eq (retention-item-checkpoint (pass-state-item after)) :verified)))
          ;; And after the expiry the purge is stale even with the right token.
          (expect (eq (nth-value 2 (pass-next-step state budget 3901d0 keys :t1))
                      :retention-stale-lease)))))))

(define-example "pass" "RT-08" "recovery before the expiry does nothing; after it charges the attempt and sets the backoff"
  (let* ((keys (make-keys))
         (state (pass-state-with (pass-example-state) :item (make-retention-item))))
    (multiple-value-bind (state budget) (pass-next-step state (new-pass-budget) 3600d0 keys :t1)
      (multiple-value-bind (state budget) (pass-next-step state budget 3601d0 keys :t1)
        (declare (ignore budget))
        (multiple-value-bind (same outcome) (pass-recover state 3900d0 keys)
          (expect (eq outcome :nothing))
          (expect (eq same state)))
        (multiple-value-bind (state outcome) (pass-recover state 3950d0 keys)
          (expect (eq outcome :charged))
          (let ((item (pass-state-item state)))
            (expect (eq (retention-item-phase item) :retry))
            (expect (= (retention-item-attempts item) 1))     ; the attempt stays spent
            (expect (= (retention-item-next-at item) 4010d0)) ; 3950 + 60
            (expect (eq (retention-item-checkpoint item) :written)) ; kept
            (expect (null (retention-item-token item)))
            (expect (null (pass-lease state))))
          ;; The old token is invalid: the next claim has a new one, and resumes at the verification.
          (expect (null (nth-value 2 (pass-next-step state (new-pass-budget) 4009d0 keys :t2))))
          (multiple-value-bind (state budget step) (pass-next-step state (new-pass-budget) 4010d0 keys :t2)
            (expect (eq step :retention-claim))
            (expect (= (retention-item-attempts (pass-state-item state)) 2))
            (expect (eq (nth-value 2 (pass-next-step state budget 4011d0 keys :t2)) :archive-verify))))))))

(define-example "pass" "RT-08" "the backoff doubles from 60 seconds and is capped at 3600"
  (expect (equal (mapcar #'retention-backoff '(1 2 3 4 5 6 7 8 20))
                 '(60d0 120d0 240d0 480d0 960d0 1920d0 3600d0 3600d0 3600d0))))

(define-example "pass" "RT-10" "an expired lease at the attempt limit ends in :failed, and the article is not kept in the item"
  (let* ((keys (make-keys :retention-max-attempts 2))
         (state (pass-state-with (pass-example-state) :item (make-retention-item))))
    (multiple-value-bind (state) (pass-next-step state (new-pass-budget) 3600d0 keys :t1)
      (multiple-value-bind (state outcome) (pass-recover state 4000d0 keys)
        (expect (eq outcome :charged))
        (multiple-value-bind (state) (pass-next-step state (new-pass-budget) 4060d0 keys :t2)
          (expect (= (retention-item-attempts (pass-state-item state)) 2))
          (multiple-value-bind (state outcome) (pass-recover state 4400d0 keys)
            (expect (eq outcome :failed))
            (expect (null (pass-state-item state)))
            (multiple-value-bind (state outcome) (pass-recover state 4500d0 keys)
              (declare (ignore state))
              (expect (eq outcome :nothing)))))))))

(define-example "pass" "RT-06" "a failing write or verification goes to retry with checkpoint none and the backoff"
  (let* ((keys (make-keys))
         (load (make-pass-load :failure-probability 1d0))
         (state (pass-state-with (make-pass-state load) :item (make-retention-item))))
    (multiple-value-bind (state budget step) (pass-next-step state (new-pass-budget) 10d0 keys :t1)
      (declare (ignore state budget))
      ;; The claim itself does not fail; only the steps after it.
      (expect (eq step :retention-claim)))
    ;; Claim by hand through a load that cannot fail, then fail the write.
    (let* ((calm (pass-state-with (make-pass-state (make-pass-load)) :item (make-retention-item))))
      (multiple-value-bind (held budget) (pass-next-step calm (new-pass-budget) 10d0 keys :t1)
        (let ((held (pass-state-with held :load load)))
          (multiple-value-bind (after budget-after step) (pass-next-step held budget 20d0 keys :t1)
            (expect (eq step :retention-retry))
            (expect (= (pass-budget-retention budget-after) 98))
            (let ((item (pass-state-item after)))
              (expect (eq (retention-item-phase item) :retry))
              (expect (eq (retention-item-checkpoint item) :none))
              (expect (= (retention-item-next-at item) 80d0))
              (expect (= (retention-item-attempts item) 1))))
          ;; A written checkpoint that fails to verify goes back to none (the candidate is deleted).
          (let* ((written (pass-state-with held :load (make-pass-load)))
                 (written (pass-state-with written :item (retention-item-with (pass-state-item written)
                                                                              :checkpoint :written)))
                 (failing (pass-state-with written :load load)))
            (multiple-value-bind (after budget-after step) (pass-next-step failing budget 20d0 keys :t1)
              (declare (ignore budget-after))
              (expect (eq step :retention-retry))
              (expect (eq (retention-item-checkpoint (pass-state-item after)) :none)))))))))

(define-example "pass" "RT-09" "a failing purge keeps checkpoint verified"
  (let* ((keys (make-keys))
         (load (make-pass-load :failure-probability 1d0))
         (state (pass-state-with (make-pass-state load)
                                 :item (make-retention-item :phase :held :checkpoint :verified
                                                            :attempts 2 :token :t1
                                                            :claimed-at 10d0 :expiry 310d0))))
    (multiple-value-bind (after budget step) (pass-next-step state (new-pass-budget) 20d0 keys :t1)
      (declare (ignore budget))
      (expect (eq step :retention-retry))
      (let ((item (pass-state-item after)))
        (expect (eq (retention-item-checkpoint item) :verified))
        (expect (= (retention-item-next-at item) 140d0))))))      ; 20 + 120 after attempt 2

(define-example "pass" "RT-10" "a failing step at the attempt limit ends in :retention-failed"
  (let* ((keys (make-keys :retention-max-attempts 3))
         (load (make-pass-load :failure-probability 1d0))
         (state (pass-state-with (make-pass-state load)
                                 :item (make-retention-item :phase :held :checkpoint :none
                                                            :attempts 3 :token :t1
                                                            :claimed-at 10d0 :expiry 310d0))))
    (multiple-value-bind (after budget step) (pass-next-step state (new-pass-budget) 20d0 keys :t1)
      (declare (ignore budget))
      (expect (eq step :retention-failed))
      (expect (null (pass-state-item after))))
    ;; One attempt fewer: still a retry.
    (let ((below (pass-state-with state :item (retention-item-with (pass-state-item state) :attempts 2))))
      (expect (eq (nth-value 2 (pass-next-step below (new-pass-budget) 20d0 keys :t1))
                  :retention-retry)))))

(define-example "pass" "RT-06" "the random argument decides: it fails only below the probability"
  (let* ((keys (make-keys))
         (state (pass-state-with (make-pass-state (make-pass-load :failure-probability 0.5d0))
                                 :item (make-retention-item :phase :held :checkpoint :none
                                                            :attempts 1 :token :t1
                                                            :claimed-at 10d0 :expiry 310d0))))
    (expect (eq (nth-value 2 (pass-next-step state (new-pass-budget) 20d0 keys :t1 :random 0.1d0))
                :retention-retry))
    (expect (eq (nth-value 2 (pass-next-step state (new-pass-budget) 20d0 keys :t1 :random 0.5d0))
                :archive-write))
    (expect (eq (nth-value 2 (pass-next-step state (new-pass-budget) 20d0 keys :t1 :random 0.9d0))
                :archive-write))))

(define-example "pass" "arrivals" "arrivals grow the backlogs by rate times elapsed time, and the fraction carries over"
  (let* ((state (make-pass-state (make-pass-load :eligible-per-hour 10 :archive-expiry-per-hour 2
                                                 :marker-per-hour 4 :orphan-per-hour 100
                                                 :maintenance-per-hour 1))))
    (let ((half (pass-arrive state 1800d0)))
      (expect (equal (pass-backlog half)
                     '(:selection 5 :archive-expiry 1 :marker 2 :orphan 50 :maintenance 0))))
    ;; Two arrivals of 360 s add the same as one of 720 s.
    (let ((twice (pass-arrive (pass-arrive state 360d0) 720d0))
          (once (pass-arrive state 720d0)))
      (expect (equal (pass-backlog twice) (pass-backlog once)))
      (expect (equal (pass-backlog once)
                     '(:selection 2 :archive-expiry 0 :marker 0 :orphan 20 :maintenance 0))))
    ;; An arrival at a time that is not later changes nothing.
    (let ((later (pass-arrive state 3600d0)))
      (expect (eq (pass-arrive later 3600d0) later))
      (expect (eq (pass-arrive later 100d0) later))
      (expect (equal (pass-backlog later)
                     '(:selection 10 :archive-expiry 2 :marker 4 :orphan 100 :maintenance 1))))))

(define-example "pass" "ADR 0017 tick" "nothing is due: the step is NIL and the state and budget come back as they were"
  (let ((state (make-pass-state (make-pass-load)))
        (budget (new-pass-budget)))
    (multiple-value-bind (after budget-after step) (pass-next-step state budget 0d0 (make-keys) :t1)
      (expect (null step))
      (expect (eq after state))
      (expect (eq budget-after budget)))
    (expect (null (pass-lease state)))))

(define-example "pass" "ADR 0017 retention lease" "worst gap: a claim as the 100th row of one tick, the other steps in the next"
  (let* ((keys (make-keys))
         (state (pass-state-with (pass-example-state) :item (make-retention-item))))
    ;; Claim with one row left in the tick's budget; the tick then ends.
    (multiple-value-bind (state budget step)
        (pass-next-step state (make-pass-budget :retention 1) 3600d0 keys :t1)
      (expect (eq step :retention-claim))
      (expect (null (nth-value 2 (pass-next-step state budget 3600d0 keys :t1))))
      ;; The next tick that does pass work: 60 s of tick A's rest, 60 s idle wait,
      ;; recovery, then the three steps. The lease expiry is 3900.
      (multiple-value-bind (state budget steps)
          (pass-example-run state (new-pass-budget) 3780d0 keys 4)
        (declare (ignore budget))
        (expect (equal steps '(:archive-write :archive-verify :purge nil)))
        (expect (null (pass-state-item state)))))))
