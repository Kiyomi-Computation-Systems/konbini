;;;; Spike 5, one source and its fetch work as pure functions: the SRC rows
;;;; of shimbun-feed-state-model.org (health, failures, scheduling) and the
;;;; FW rows 01 to 04 and 12 (scan, claim, apply, lease recovery). Nothing
;;;; here reads a clock or a random source or changes an argument: every
;;;; function takes NOW and returns new values.

(in-package #:scheduler-sim)

;;; The structures. Slots are read-only: a change builds a new value.

(defstruct (work (:constructor make-work))
  (state :pending :read-only t)        ; :pending or :leased
  (eligible-at 0d0 :read-only t)
  (probe? nil :read-only t)
  (lease-expiry nil :read-only t)      ; NIL unless leased
  (token nil :read-only t))            ; NIL unless leased

(defstruct (source (:constructor make-source))
  (id 0 :read-only t)
  (health :active :read-only t)        ; :active, :deactivated or :gone
  (failures 0 :read-only t)
  (next-eligible-at nil :read-only t)
  (next-probe-at nil :read-only t)
  (work nil :read-only t))

(defun source-with (source &key (health (source-health source))
                             (failures (source-failures source))
                             (next-eligible-at (source-next-eligible-at source))
                             (next-probe-at (source-next-probe-at source))
                             (work (source-work source)))
  "A copy of SOURCE with the given slots replaced; NIL is a value."
  (make-source :id (source-id source) :health health :failures failures
               :next-eligible-at next-eligible-at :next-probe-at next-probe-at
               :work work))

;;; Time rules.

(defparameter *backoff-cap-seconds* 86400d0
  ;; JUDGEMENT: SH-04 names an "exponential-backoff cap =24 hours=" in the
  ;; initial policy, but ADR 0017 has no key for it (it only says the
  ;; interval ceiling of 1440 minutes must not exceed the 24-hour cap). So
  ;; it is a constant here, not a key.
  "The most a failure's local delay can be.")

(defun backoff-seconds (failures keys)
  "SH-04: for failure number n after the increment, min(cap, interval * 2^n)."
  (min *backoff-cap-seconds* (float (* (interval-seconds keys) (expt 2 failures)) 1d0)))

(defun later (now seconds)
  (+ now (float seconds 1d0)))

(defun threshold? (failures keys)
  (>= failures (keys-max-consecutive-failures keys)))

(defun probe-time (now keys)
  (later now (* 3600 (keys-deactivated-probe-hours keys))))

;;; Due.

(defun new-source (id)
  "SRC-01: active, no failures, no next-eligible time: the next scan finds it due."
  (make-source :id id))

(defun source-due-at (source)
  "The time from which SOURCE is fetch-permitted, or NIL if it never is.
fetch-due adds the clause that the source has no work."
  (ecase (source-health source)
    ;; JUDGEMENT: an absent next-eligible-at means due from the start of
    ;; time, so 0d0 stands for "always". Every simulated time is >= 0.
    (:active (or (source-next-eligible-at source) 0d0))
    (:deactivated (source-next-probe-at source))
    (:gone nil)))

(defun source-due? (source now)
  "fetch-due(source, now): permitted and no active fetch work."
  (let ((at (source-due-at source)))
    (and at (<= at now) (null (source-work source)) t)))

(defun source-lease-expiry (source)
  (and (source-work source) (work-lease-expiry (source-work source))))

;;; FW-01, FW-02.

(defun scan-source (source now)
  "FW-01: SOURCE with pending work due at NOW. The caller has checked
SOURCE-DUE?. A deactivated source's work is a probe."
  (source-with source
               :work (make-work :state :pending :eligible-at (float now 1d0)
                                :probe? (eq (source-health source) :deactivated))))

(defun claim-source (source now keys token)
  "FW-02: SOURCE with its pending work leased until NOW + lease seconds, or
NIL when a guard fails: the work is pending, due, and the source is
fetch-permitted (the work itself is the active work, so it is not tested)."
  (let ((work (source-work source))
        (at (source-due-at source)))
    (when (and work
               (eq (work-state work) :pending)
               (<= (work-eligible-at work) now)
               at (<= at now))
      (source-with source
                   :work (make-work :state :leased
                                    :eligible-at (work-eligible-at work)
                                    :probe? (work-probe? work)
                                    :lease-expiry (later now (keys-fetch-lease-seconds keys))
                                    :token token)))))

;;; The source's reaction to one outcome. All three take the source with its
;;; work already removed or replaced by the caller.

(defun succeeded (source now keys)
  "SRC-02 and SRC-08: active, no failures, next time one interval later."
  (source-with source :health :active :failures 0
                      :next-eligible-at (later now (interval-seconds keys))
                      :next-probe-at nil :work nil))

(defun gone (source)
  "SRC-04 for source-gone: terminal; the failure count is kept."
  (source-with source :health :gone :next-eligible-at nil :next-probe-at nil :work nil))

(defun failed (source now keys work-after)
  "SRC-03, SRC-04 (threshold) and SRC-09. Returns (values source kind), KIND
being :charged, :deactivated or :probe-moved. WORK-AFTER is the work the
source keeps in the :charged case (FW-04 keeps it; FW-03 completes it)."
  (ecase (source-health source)
    (:active
     (let ((failures (1+ (source-failures source))))
       (if (threshold? failures keys)
           (values (source-with source :health :deactivated :failures failures
                                       :next-eligible-at nil
                                       :next-probe-at (probe-time now keys) :work nil)
                   :deactivated)
           (values (source-with source :failures failures
                                       :next-eligible-at (later now (backoff-seconds failures keys))
                                       :work work-after)
                   :charged))))
    (:deactivated
     (values (source-with source :next-probe-at (probe-time now keys) :work nil)
             :probe-moved))))

;;; FW-03.

(defun lease-current? (source now token)
  (let ((work (source-work source)))
    (and work
         (eq (work-state work) :leased)
         (equal (work-token work) token)
         (<= now (work-lease-expiry work)))))

(defun apply-observation (source observation now keys token &key (random 0.5d0))
  "FW-03 with SRC-02, 03, 04, 08, 09: (values source outcome), the outcome
:applied or :stale-lease. A stale lease returns SOURCE itself."
  ;; JUDGEMENT: SH-04 has no jitter, so RANDOM is accepted and never read.
  (declare (ignore random))
  (check-type observation (member :success :failure :gone))
  ;; JUDGEMENT: the lease is valid through its expiry time and stale only
  ;; once NOW is past it (ADR 0017: "unexpired"; INTERFACES: "now is past the
  ;; expiry"), so an apply at exactly the expiry is applied.
  ;; JUDGEMENT: a :gone source never has leased work in this model (SRC-04
  ;; completes it), so an apply to one is refused as stale.
  (if (or (not (lease-current? source now token))
          (eq (source-health source) :gone))
      (values source :stale-lease)
      (values (ecase observation
                (:success (succeeded source now keys))
                (:gone (gone source))
                (:failure (values (failed source now keys nil))))
              :applied)))

;;; FW-04, FW-12.

(defun recover-source (source now keys &key (random 0.5d0))
  "FW-04 and FW-12: (values source outcome), the outcome :not-expired,
:charged, :deactivated or :probe-moved."
  (declare (ignore random))
  (let ((work (source-work source)))
    ;; JUDGEMENT: a lease is expired once NOW is past its expiry, the same
    ;; edge as APPLY-OBSERVATION, so the two never both succeed at one time.
    ;; JUDGEMENT: FW-09 (expired lease of a :gone source) is unreachable here
    ;; and not an interface outcome, so a :gone source reports :not-expired.
    (if (and work
             (eq (work-state work) :leased)
             (> now (work-lease-expiry work))
             (not (eq (source-health source) :gone)))
        ;; FW-04 puts the work back to pending with eligible-at unchanged
        ;; and the token gone; the new next-eligible-at keeps FW-02 from
        ;; claiming it before the backoff has passed.
        (failed source now keys
                (make-work :state :pending :eligible-at (work-eligible-at work)
                           :probe? (work-probe? work)))
        (values source :not-expired))))

;;; Examples.

(defun example-source (&key (failures 0) (health :active) (now 1000d0) (keys (make-keys))
                         (token :t1) (probe? nil))
  "A source with leased work claimed at NOW."
  (source-with (make-source :id 1 :health health :failures failures
                            :next-probe-at (and (eq health :deactivated) now))
               :work (make-work :state :leased :eligible-at now :probe? probe?
                                :lease-expiry (later now (keys-fetch-lease-seconds keys))
                                :token token)))

(defun source-unchanged? (a b)
  (and (eql (source-health a) (source-health b))
       (eql (source-failures a) (source-failures b))
       (eql (source-next-eligible-at a) (source-next-eligible-at b))
       (eql (source-next-probe-at a) (source-next-probe-at b))
       (eq (source-work a) (source-work b))))

(define-example "fetch" "SRC-01" "a new source is active, has no time, and is due at once"
  (let ((source (new-source 7)))
    (expect (eq (source-health source) :active))
    (expect (null (source-next-eligible-at source)))
    (expect (null (source-work source)))
    (expect (= (source-due-at source) 0d0))
    (expect (source-due? source 0d0))))

(define-example "fetch" "fetch-due" "an active source is due from its next-eligible-at, not before"
  (let ((source (source-with (new-source 1) :next-eligible-at 500d0)))
    (expect (not (source-due? source 499d0)))
    (expect (source-due? source 500d0))))

(define-example "fetch" "fetch-due" "a source with work is not fetch-due"
  (let ((source (scan-source (new-source 1) 10d0)))
    (expect (not (source-due? source 10d0)))
    (expect (not (source-due? source 99999d0)))))

(define-example "fetch" "SRC-04" "a gone source is never due, with or without a time"
  (let ((source (source-with (new-source 1) :health :gone)))
    (expect (null (source-due-at source)))
    (expect (not (source-due? source 1d12)))
    (expect (not (source-due? (source-with source :next-eligible-at 0d0 :next-probe-at 0d0) 1d12)))))

(define-example "fetch" "SRC-09" "a deactivated source is due at its probe time, not at next-eligible-at"
  (let ((source (source-with (new-source 1) :health :deactivated :next-probe-at 900d0
                                            :next-eligible-at 0d0)))
    (expect (not (source-due? source 899d0)))
    (expect (source-due? source 900d0))
    (expect (not (source-due? (source-with source :next-probe-at nil) 1d12)))))

(define-example "fetch" "FW-01" "a scan creates pending work due now; a deactivated source's work is a probe"
  (let ((work (source-work (scan-source (new-source 1) 42d0)))
        (probe (source-work (scan-source (source-with (new-source 1) :health :deactivated
                                                                     :next-probe-at 0d0)
                                         42d0))))
    (expect (eq (work-state work) :pending))
    (expect (= (work-eligible-at work) 42d0))
    (expect (not (work-probe? work)))
    (expect (null (work-token work)))
    (expect (work-probe? probe))))

(define-example "fetch" "FW-02" "a claim leases the work until now plus the lease seconds"
  (let* ((keys (make-keys))
         (claimed (claim-source (scan-source (new-source 1) 10d0) 10d0 keys :tok))
         (work (source-work claimed)))
    (expect (eq (work-state work) :leased))
    (expect (equal (work-token work) :tok))
    (expect (= (work-lease-expiry work) 370d0))
    (expect (= (source-lease-expiry claimed) 370d0))
    (expect (null (source-lease-expiry (new-source 1))))))

(define-example "fetch" "FW-02" "refused: no work, work already leased, or work not yet eligible"
  (let* ((keys (make-keys))
         (pending (scan-source (new-source 1) 10d0)))
    (expect (null (claim-source (new-source 1) 10d0 keys :tok)))
    (expect (null (claim-source (claim-source pending 10d0 keys :a) 11d0 keys :b)))
    (expect (null (claim-source pending 9d0 keys :tok)))))

(define-example "fetch" "FW-02" "refused: the source is not fetch-permitted (backoff running, or gone)"
  (let* ((keys (make-keys))
         (leased (claim-source (scan-source (new-source 1) 0d0) 0d0 keys :tok))
         (charged (recover-source leased 361d0 keys)))
    ;; FW-04 left pending work and a next-eligible-at in the future.
    (expect (eq (work-state (source-work charged)) :pending))
    (expect (null (claim-source charged 362d0 keys :tok)))
    (expect (claim-source charged (source-next-eligible-at charged) keys :tok))
    (expect (null (claim-source (source-with (scan-source (new-source 1) 0d0) :health :gone)
                                1d9 keys :tok)))))

(define-example "fetch" "FW-02" "a probe is claimable at its probe time and not before"
  (let* ((keys (make-keys))
         (probe (scan-source (source-with (new-source 1) :health :deactivated :next-probe-at 100d0)
                             100d0)))
    (expect (claim-source probe 100d0 keys :tok))
    (expect (null (claim-source (source-with probe :next-probe-at 101d0) 100d0 keys :tok)))))

(define-example "fetch" "SRC-02" "a success resets the failures and sets the next time one interval later"
  (let ((keys (make-keys)))
    (multiple-value-bind (source outcome)
        (apply-observation (example-source :failures 4) :success 1100d0 keys :t1)
      (expect (eq outcome :applied))
      (expect (= (source-failures source) 0))
      (expect (eq (source-health source) :active))
      (expect (= (source-next-eligible-at source) (+ 1100d0 1800d0)))
      (expect (null (source-work source))))))

(defun check-backoff-table (keys)
  "Failures 1 to 9: 1h, 2h, 4h, 8h, 16h, then the 24-hour cap."
  (let ((expected '(3600d0 7200d0 14400d0 28800d0 57600d0
                    86400d0 86400d0 86400d0 86400d0)))
    (nlet walk ((n 1) (left expected))
      (unless (endp left)
        (multiple-value-bind (source outcome)
            (apply-observation (example-source :failures (1- n)) :failure 1100d0 keys :t1)
          (expect (eq outcome :applied))
          (expect (eq (source-health source) :active))
          (expect (= (source-failures source) n))
          (expect (= (source-next-eligible-at source) (+ 1100d0 (first left))))
          (expect (null (source-work source))))
        (walk (1+ n) (rest left))))))

(define-example "fetch" "SRC-03" "the backoff after failures 1 to 9 is min(24h, interval x 2^n)"
  (let ((keys (make-keys)))
    (check-backoff-table keys)))

(define-example "fetch" "SRC-03" "the first failure waits twice the interval; a longer interval scales it"
  (let ((keys (make-keys :interval-minutes 60 :fetch-lease-seconds 360)))
    (expect (= (backoff-seconds 1 keys) 7200d0))
    (expect (= (backoff-seconds 5 keys) 86400d0))))

(define-example "fetch" "SRC-04" "the failure that reaches the threshold deactivates and sets the probe"
  (let ((keys (make-keys)))
    (multiple-value-bind (source outcome)
        (apply-observation (example-source :failures 9) :failure 1100d0 keys :t1)
      (expect (eq outcome :applied))
      (expect (eq (source-health source) :deactivated))
      (expect (= (source-failures source) 10))
      (expect (null (source-next-eligible-at source)))
      (expect (= (source-next-probe-at source) (+ 1100d0 86400d0)))
      (expect (null (source-work source))))))

(define-example "fetch" "SRC-04" "a lower threshold key moves the deactivation"
  (let ((keys (make-keys :max-consecutive-failures 3)))
    (expect (eq (source-health (apply-observation (example-source :failures 1) :failure 5d0 keys :t1))
                :active))
    (expect (eq (source-health (apply-observation (example-source :failures 2) :failure 5d0 keys :t1))
                :deactivated))))

(define-example "fetch" "SRC-04" "gone makes the source gone: no times, failures kept, never due"
  (let ((keys (make-keys)))
    (multiple-value-bind (source outcome)
        (apply-observation (example-source :failures 3) :gone 1100d0 keys :t1)
      (expect (eq outcome :applied))
      (expect (eq (source-health source) :gone))
      (expect (= (source-failures source) 3))
      (expect (null (source-next-eligible-at source)))
      (expect (null (source-next-probe-at source)))
      (expect (null (source-work source)))
      (expect (not (source-due? source 1d12))))))

(define-example "fetch" "SRC-04" "gone ends a deactivated source too"
  (let ((source (apply-observation (example-source :health :deactivated :failures 10)
                                   :gone 1100d0 (make-keys) :t1)))
    (expect (eq (source-health source) :gone))
    (expect (null (source-next-probe-at source)))))

(define-example "fetch" "SRC-08" "a successful probe reactivates: zero failures, no probe time, one interval"
  (let ((keys (make-keys)))
    (multiple-value-bind (source outcome)
        (apply-observation (example-source :health :deactivated :failures 10 :probe? t)
                           :success 1100d0 keys :t1)
      (expect (eq outcome :applied))
      (expect (eq (source-health source) :active))
      (expect (= (source-failures source) 0))
      (expect (null (source-next-probe-at source)))
      (expect (= (source-next-eligible-at source) (+ 1100d0 1800d0)))
      (expect (null (source-work source))))))

(define-example "fetch" "SRC-09" "a failed probe only moves the probe"
  (let ((keys (make-keys :deactivated-probe-hours 6)))
    (multiple-value-bind (source outcome)
        (apply-observation (example-source :health :deactivated :failures 10 :probe? t)
                           :failure 1100d0 keys :t1)
      (expect (eq outcome :applied))
      (expect (eq (source-health source) :deactivated))
      (expect (= (source-failures source) 10))
      (expect (null (source-next-eligible-at source)))
      (expect (= (source-next-probe-at source) (+ 1100d0 21600d0)))
      (expect (null (source-work source))))))

(define-example "fetch" "FW-03" "refused: an apply after the lease expiry is :stale-lease and changes nothing"
  (let* ((keys (make-keys))
         (source (example-source :failures 2)))
    (multiple-value-bind (after outcome) (apply-observation source :success 1361d0 keys :t1)
      (expect (eq outcome :stale-lease))
      (expect (eq after source)))
    (multiple-value-bind (after outcome) (apply-observation source :failure 1361d0 keys :t1)
      (expect (eq outcome :stale-lease))
      (expect (eq after source)))))

(define-example "fetch" "FW-03" "an apply at exactly the expiry is still applied"
  (expect (eq (nth-value 1 (apply-observation (example-source) :success 1360d0 (make-keys) :t1))
              :applied)))

(define-example "fetch" "FW-03" "refused: a wrong token, no token, or no work is :stale-lease"
  (let ((keys (make-keys))
        (source (example-source)))
    (dolist (token '(:other nil))
      (multiple-value-bind (after outcome) (apply-observation source :success 1100d0 keys token)
        (expect (eq outcome :stale-lease))
        (expect (eq after source))))
    (let ((idle (new-source 1)))
      (expect (eq (nth-value 1 (apply-observation idle :success 0d0 keys nil)) :stale-lease)))
    ;; Pending (never claimed) work cannot be applied either.
    (let ((pending (scan-source (new-source 1) 0d0)))
      (expect (eq (nth-value 1 (apply-observation pending :success 0d0 keys nil)) :stale-lease)))))

(define-example "fetch" "FW-03" "a recovered lease's old token is stale"
  (let* ((keys (make-keys))
         (charged (recover-source (example-source) 1361d0 keys)))
    (expect (eq (nth-value 1 (apply-observation charged :success 1362d0 keys :t1)) :stale-lease))))

(define-example "fetch" "FW-03" "an unknown observation is refused by check-type"
  (expect (handler-case (progn (apply-observation (example-source) :weird 1100d0 (make-keys) :t1) nil)
            (type-error () t))))

(define-example "fetch" "FW-04" "recovery before the expiry is :not-expired and changes nothing"
  (let* ((keys (make-keys))
         (source (example-source)))
    (dolist (now '(1000d0 1360d0))
      (multiple-value-bind (after outcome) (recover-source source now keys)
        (expect (eq outcome :not-expired))
        (expect (eq after source))))
    (multiple-value-bind (after outcome) (recover-source (new-source 1) 1d9 keys)
      (expect (eq outcome :not-expired))
      (expect (source-unchanged? after (new-source 1))))
    (let ((pending (scan-source (new-source 1) 0d0)))
      (expect (eq (nth-value 1 (recover-source pending 1d9 keys)) :not-expired)))))

(define-example "fetch" "FW-04" "an expired lease is charged as one failure, backs off, and returns the work to pending"
  (let ((keys (make-keys)))
    (multiple-value-bind (source outcome) (recover-source (example-source :failures 2) 1361d0 keys)
      (expect (eq outcome :charged))
      (expect (eq (source-health source) :active))
      (expect (= (source-failures source) 3))
      (expect (= (source-next-eligible-at source) (+ 1361d0 14400d0)))
      (let ((work (source-work source)))
        (expect (eq (work-state work) :pending))
        (expect (= (work-eligible-at work) 1000d0))
        (expect (null (work-token work)))
        (expect (null (work-lease-expiry work))))
      (expect (not (source-due? source 1d9))))))

(define-example "fetch" "FW-12" "an expired lease that reaches the threshold ends the work and deactivates"
  (let ((keys (make-keys)))
    (multiple-value-bind (source outcome) (recover-source (example-source :failures 9) 1361d0 keys)
      (expect (eq outcome :deactivated))
      (expect (eq (source-health source) :deactivated))
      (expect (= (source-failures source) 10))
      (expect (null (source-next-eligible-at source)))
      (expect (= (source-next-probe-at source) (+ 1361d0 86400d0)))
      (expect (null (source-work source))))))

(define-example "fetch" "FW-12" "an expired probe lease only moves the probe"
  (let ((keys (make-keys)))
    (multiple-value-bind (source outcome)
        (recover-source (example-source :health :deactivated :failures 10 :probe? t) 1361d0 keys)
      (expect (eq outcome :probe-moved))
      (expect (eq (source-health source) :deactivated))
      (expect (= (source-failures source) 10))
      (expect (= (source-next-probe-at source) (+ 1361d0 86400d0)))
      (expect (null (source-work source))))))

(define-example "fetch" "FW-04" "ten failed fetches in a row, by recovery alone, reach the threshold at the tenth"
  (let ((keys (make-keys)))
    (nlet walk ((source (example-source)) (now 1361d0) (n 1))
      (multiple-value-bind (after outcome) (recover-source source now keys)
        (if (= n 10)
            (expect (eq outcome :deactivated))
            (progn
              (expect (eq outcome :charged))
              (let* ((at (source-next-eligible-at after))
                     (claimed (claim-source after at keys :t1)))
                (expect claimed)
                (walk claimed (+ at 361d0) (1+ n)))))))))
