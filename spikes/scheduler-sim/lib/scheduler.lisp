;;;; Spike 5, the scheduler loop: ticks begun by a wake or by the timer, the
;;;; transport slots, the fake clock and the measurements. This is the
;;;; imperative shell of the simulation; the rules for one source are in
;;;; fetch.lisp and those for pass work in pass.lisp.
;;;;
;;;; What one tick does, in ADR 0017's order ("Scheduler tick"):
;;;;   1. apply every fetch result that had finished when the tick began;
;;;;   2. recover expired leases;
;;;;   3. scan for due sources, at most 100 new work rows;
;;;;   4. claim fetches while a slot is free;
;;;;   5. only in a tick the timer began: pass work, within its budgets.
;;;; Each of these local transactions takes time (the COSTS), and the clock
;;;; moves forward inside the tick.
;;;;
;;;; JUDGEMENT, each a choice the records do not settle:
;;;; - A transaction is checked at the time it starts; its wait for the lock
;;;;   and its cost pass after it.
;;;; - A slot is taken at the claim and is free when the transport hands its
;;;;   result over (ADR 0017: "source fetches in network I/O at once"), not
;;;;   when the result is applied.
;;;; - The timer does not interrupt a tick that a wake began: the timer's
;;;;   tick starts when that one ends.
;;;; - A wait for the write lock always ends in time; a busy timeout that
;;;;   fails is not modelled.
;;;; - Nothing detects a stalled scheduler or cancels a transport. A run
;;;;   whose ticks are longer than the fetch lease describes a process that
;;;;   the supervisor would have stopped.

(in-package #:scheduler-sim)

;;; Inputs the plans do not fix.

(defstruct (profile (:constructor make-profile
                        (&key (network '(:fixed 2d0)) (parse '(:fixed 0d0))
                              (failure-probability 0) (overrun-probability 0)
                              (overrun '(:fixed 0d0)))))
  "How the fetches of one class of source behave. NETWORK and PARSE are
duration specs: (:fixed s), (:uniform low high) or (:exponential mean).
Network time is cut off at the work bound of a fetch (six timeouts), as the
transport's timeouts would. With OVERRUN-PROBABILITY a fetch ignores that
bound and runs OVERRUN seconds beyond it: a transport that hangs."
  (network nil :read-only t)
  (parse nil :read-only t)
  (failure-probability 0 :read-only t)
  (overrun-probability 0 :read-only t)
  (overrun nil :read-only t))

(defstruct (workload (:constructor make-workload
                         (&key (sources 100) (classes (list (cons 1 (make-profile))))
                               (initial :spread) (pass-load (make-pass-load)))))
  "SOURCES is their number. CLASSES is a list of (fraction . profile); the
fractions sum to 1. INITIAL is :SPREAD (first due times spread evenly over
one interval, a system in steady state) or :ALL-DUE (every source due at
the start, as after an import)."
  (sources 0 :read-only t)
  (classes nil :read-only t)
  (initial :spread :read-only t)
  (pass-load nil :read-only t))

(defstruct (costs (:constructor make-costs
                      (&key (apply 0d0) (recover 0d0) (scan-row 0d0) (claim 0d0) (pass-row 0d0)
                            (busy-probability 0) (busy-seconds 5d0) (wake-loss-probability 0))))
  "Seconds one local transaction of each kind takes. With BUSY-PROBABILITY a
transaction first waits for the write lock, a uniform time up to
BUSY-SECONDS (ADR 0005's busy timeout is 5 seconds). With
WAKE-LOSS-PROBABILITY a finished fetch does not wake the scheduler."
  (apply 0d0 :read-only t)
  (recover 0d0 :read-only t)
  (scan-row 0d0 :read-only t)
  (claim 0d0 :read-only t)
  (pass-row 0d0 :read-only t)
  (busy-probability 0 :read-only t)
  (busy-seconds 5d0 :read-only t)
  (wake-loss-probability 0 :read-only t))

;;; What is measured. Mutable; one per run. Nothing is recorded before the
;;; warm-up has passed.

(defstruct (measures (:constructor make-measures ()))
  (claimed 0)
  (applied 0)
  (lateness (make-histogram))            ; claim time - time the source became due
  (margin (make-histogram))              ; lease expiry - time the result was applied
  (least-margin nil)                     ; may be negative: see STALE-HEALTHY
  (claim-to-apply (make-histogram))
  (period (make-histogram))              ; time between two applied results of one source
  (longest-wait 0d0)                     ; longest time from a fetch's end to its apply
  (stale-healthy 0)                      ; a healthy fetch's result thrown away: lease expired first
  (stale-overrun 0)                      ; the same for a fetch that overran its work bound
  (charged-healthy 0)                    ; a healthy fetch's lease expired and was charged as a failure
  (charged-overrun 0)
  (outlived-healthy 0)                   ; still running when its lease expired
  (outlived-overrun 0)
  (outlived-seconds (make-histogram))    ; how long past the expiry it ran
  (double-run 0)                         ; a source claimed while its earlier fetch still ran
  (deactivated 0)
  (ticks 0)
  (pass-ticks 0)
  (tick-seconds-sum 0d0)
  (longest-tick 0d0)
  (longest-pass-gap 0d0)                 ; longest time between the ends of two pass ticks
  (scan-limited-ticks 0)                 ; ticks whose scan stopped at 100 rows with more due
  (retention-completed 0)
  (retention-claim-to-purge (make-histogram))
  (retention-least-margin nil)
  (retention-stale 0)
  (retention-charged 0)
  (retention-failed 0)
  (pass-backlog nil)                     ; at the end of the run
  (overdue-at-end 0)                     ; sources due and not yet claimed at the end
  (oldest-overdue-seconds 0d0))

;;; The world of one run.

(defstruct (flight (:constructor make-flight (index token observation claimed-at expiry finish
                                              healthy? wake?)))
  "One fetch in a transport slot."
  (index 0 :read-only t)
  (token 0 :read-only t)
  (observation :success :read-only t)
  (claimed-at 0d0 :read-only t)
  (expiry 0d0 :read-only t)
  (finish 0d0 :read-only t)
  (healthy? t :read-only t)
  (wake? t :read-only t))

(defstruct (sim (:constructor %make-sim))
  (keys nil :read-only t)
  (workload nil :read-only t)
  (costs nil :read-only t)
  (rng nil :read-only t)
  (measures (make-measures) :read-only t)
  (warm-up 0d0 :read-only t)
  (now 0d0)
  (sources nil :read-only t)             ; vector of SOURCE
  (profiles nil :read-only t)            ; vector of PROFILE, by source index
  (due-since nil :read-only t)           ; vector: when the source became due
  (running nil :read-only t)             ; vector: flights of the source still in transport
  (last-applied nil :read-only t)        ; vector: when the source's last result was applied
  (due (make-timeline) :read-only t)     ; sources with no work, by the time they become due
  (pending (make-timeline) :read-only t) ; sources with pending work, by eligible time
  (flights (make-timeline) :read-only t) ; flights by finish time
  (leases (make-timeline) :read-only t)  ; flights by lease expiry
  (finished '())                         ; flights that ended and are not applied, newest first
  (free-slots 0)
  (next-token 0)
  (pass nil)
  (pass-token 0)
  (pass-claimed-at nil)
  (last-pass-end 0d0))

(defun recording? (sim)
  (>= (sim-now sim) (sim-warm-up sim)))

(defmacro measure! (sim &body body)
  "Run BODY, with M bound to the measures, once the warm-up has passed."
  `(when (recording? ,sim)
     (let ((m (sim-measures ,sim)))
       (declare (ignorable m))
       ,@body)))

(defun draw-duration! (rng spec)
  (ecase (first spec)
    (:fixed (float (second spec) 1d0))
    (:uniform (rng-between! rng (second spec) (third spec)))
    (:exponential (rng-exponential! rng (second spec)))))

(defun spend! (sim seconds)
  "One local transaction: maybe wait for the write lock, then SECONDS pass."
  (let* ((costs (sim-costs sim))
         (wait (if (rng-chance! (sim-rng sim) (costs-busy-probability costs))
                   (rng-between! (sim-rng sim) 0d0 (costs-busy-seconds costs))
                   0d0)))
    (incf (sim-now sim) (+ wait seconds))))

(defun class-of-index (classes index count)
  "The profile of source INDEX: classes take their fractions of the index
range in order."
  (let ((position (/ (+ index 0.5d0) count)))
    (nlet walk ((left classes) (below 0d0))
      (let ((upto (+ below (car (first left)))))
        (if (or (endp (rest left)) (< position upto))
            (cdr (first left))
            (walk (rest left) upto))))))

(defun make-sim (keys workload costs &key (seed 1) (warm-up 0d0))
  (let* ((count (workload-sources workload))
         (sim (%make-sim :keys keys :workload workload :costs costs
                         :rng (make-rng seed) :warm-up (float warm-up 1d0)
                         :sources (make-array count)
                         :profiles (make-array count)
                         :due-since (make-array count :initial-element 0d0)
                         :running (make-array count :initial-element 0)
                         :last-applied (make-array count :initial-element nil)
                         :free-slots (keys-max-concurrent keys)
                         :pass (make-pass-state (workload-pass-load workload)))))
    (dotimes (index count sim)
      (setf (aref (sim-sources sim) index) (new-source index)
            (aref (sim-profiles sim) index)
            (class-of-index (workload-classes workload) index count))
      (timeline-add! (sim-due sim)
                     (ecase (workload-initial workload)
                       (:all-due 0d0)
                       (:spread (* (interval-seconds keys) (/ (float index 1d0) count))))
                     index))))

;;; The five parts of a tick.

(defun work-ready-at (source)
  "When the pending work of SOURCE can be claimed. FW-04 leaves the work's
eligible-at as it was and moves the source's next-eligible-at, and FW-02
tests both."
  (max (work-eligible-at (source-work source))
       (or (if (eq (source-health source) :deactivated)
               (source-next-probe-at source)
               (source-next-eligible-at source))
           0d0)))

(defun requeue! (sim index)
  "Put source INDEX where its state says it waits next."
  (let* ((source (aref (sim-sources sim) index))
         (work (source-work source)))
    (cond (work
           (timeline-add! (sim-pending sim) (work-ready-at source) index))
          (t
           (let ((due-at (source-due-at source)))
             (when due-at
               (timeline-add! (sim-due sim) due-at index)))))))

(defun apply-results! (sim)
  (let ((results (reverse (sim-finished sim))))
    (setf (sim-finished sim) '())
    (dolist (flight results)
      (let* ((index (flight-index flight))
             (now (sim-now sim))
             (before (aref (sim-sources sim) index)))
        (multiple-value-bind (source outcome)
            (apply-observation before (flight-observation flight) now (sim-keys sim)
                               (flight-token flight)
                               :random (rng-uniform! (sim-rng sim)))
          (ecase outcome
            (:applied
             (setf (aref (sim-sources sim) index) source)
             (requeue! sim index)
             (let ((last (aref (sim-last-applied sim) index)))
               (when last
                 (measure! sim (histogram-record! (measures-period m) (- now last))))
               (setf (aref (sim-last-applied sim) index) now))
             (measure! sim
               (incf (measures-applied m))
               (histogram-record! (measures-margin m) (- (flight-expiry flight) now))
               (histogram-record! (measures-claim-to-apply m) (- now (flight-claimed-at flight)))
               (when (and (eq (source-health source) :deactivated)
                          (not (eq (source-health before) :deactivated)))
                 (incf (measures-deactivated m)))))
            (:stale-lease
             (measure! sim
               (if (flight-healthy? flight)
                   (incf (measures-stale-healthy m))
                   (incf (measures-stale-overrun m))))))
          (measure! sim
            (when (> (- now (flight-finish flight)) (measures-longest-wait m))
              (setf (measures-longest-wait m) (- now (flight-finish flight))))
            (let ((margin (- (flight-expiry flight) now)))
              (when (and (flight-healthy? flight)
                         (or (null (measures-least-margin m)) (< margin (measures-least-margin m))))
                (setf (measures-least-margin m) margin))))
          (spend! sim (costs-apply (sim-costs sim))))))))

(defun recover-leases! (sim)
  (nlet next ()
    (let ((first-expiry (timeline-first-time (sim-leases sim))))
      (when (and first-expiry (< first-expiry (sim-now sim)))
        (let* ((flight (timeline-pop! (sim-leases sim)))
               (index (flight-index flight))
               (before (aref (sim-sources sim) index))
               (work (source-work before)))
          ;; Only a lease that is still this flight's: an applied result
          ;; ended it, and a later claim has another token.
          (when (and work (eq (work-state work) :leased) (eql (work-token work) (flight-token flight)))
            (multiple-value-bind (source outcome)
                (recover-source before (sim-now sim) (sim-keys sim)
                                :random (rng-uniform! (sim-rng sim)))
              (unless (eq outcome :not-expired)
                (setf (aref (sim-sources sim) index) source)
                (requeue! sim index)
                (measure! sim
                  (if (flight-healthy? flight)
                      (incf (measures-charged-healthy m))
                      (incf (measures-charged-overrun m)))
                  (when (eq outcome :deactivated)
                    (incf (measures-deactivated m))))
                (spend! sim (costs-recover (sim-costs sim))))))
          (next)))))
  (multiple-value-bind (pass outcome)
      (pass-recover (sim-pass sim) (sim-now sim) (sim-keys sim)
                    :random (rng-uniform! (sim-rng sim)))
    (unless (eq outcome :nothing)
      (setf (sim-pass sim) pass
            (sim-pass-claimed-at sim) nil)
      (incf (sim-pass-token sim))
      (measure! sim
        (setf (measures-retention-least-margin m)
              (min (or (measures-retention-least-margin m) 0d0) 0d0))
        (ecase outcome
          (:charged (incf (measures-retention-charged m)))
          (:failed (incf (measures-retention-failed m)))))
      (spend! sim (costs-recover (sim-costs sim))))))

(defparameter *scan-limit* 100
  "ADR 0017: at most 100 new work rows per tick.")

(defun scan! (sim)
  (nlet next ((created 0))
    (let ((first-due (timeline-first-time (sim-due sim))))
      (cond ((or (null first-due) (> first-due (sim-now sim))) nil)
            ((>= created *scan-limit*)
             (measure! sim (incf (measures-scan-limited-ticks m))))
            (t
             (multiple-value-bind (index due-at) (timeline-pop! (sim-due sim))
               (let ((source (aref (sim-sources sim) index)))
                 (when (source-due? source (sim-now sim))
                   (setf (aref (sim-sources sim) index) (scan-source source (sim-now sim))
                         (aref (sim-due-since sim) index) due-at)
                   ;; Due order, oldest first (FW-01, SH-04): pending work is
                   ;; claimed by the time its source became due.
                   (timeline-add! (sim-pending sim) due-at index)
                   (spend! sim (costs-scan-row (sim-costs sim)))))
               (next (1+ created))))))))

(defun start-flight! (sim index token claimed-at expiry)
  (let* ((rng (sim-rng sim))
         (profile (aref (sim-profiles sim) index))
         (bound (float (fetch-work-bound (sim-keys sim)) 1d0))
         (overrun? (rng-chance! rng (profile-overrun-probability profile)))
         (network (if overrun?
                      (+ bound (draw-duration! rng (profile-overrun profile)))
                      (min bound (draw-duration! rng (profile-network profile)))))
         (parse (draw-duration! rng (profile-parse profile)))
         (finish (+ (sim-now sim) network parse))
         (observation (if (rng-chance! rng (profile-failure-probability profile))
                          :failure
                          :success))
         (wake? (not (rng-chance! rng (costs-wake-loss-probability (sim-costs sim)))))
         (flight (make-flight index token observation claimed-at expiry finish
                              (not overrun?) wake?)))
    (timeline-add! (sim-flights sim) finish flight)
    (timeline-add! (sim-leases sim) expiry flight)
    (measure! sim
      (when (plusp (aref (sim-running sim) index))
        (incf (measures-double-run m)))
      (when (> finish expiry)
        (if overrun?
            (incf (measures-outlived-overrun m))
            (incf (measures-outlived-healthy m)))
        (histogram-record! (measures-outlived-seconds m) (- finish expiry))))
    (incf (aref (sim-running sim) index))
    flight))

(defun claim! (sim)
  (nlet next ()
    (let ((first-eligible (timeline-first-time (sim-pending sim))))
      (when (and (plusp (sim-free-slots sim))
                 first-eligible
                 (<= first-eligible (sim-now sim)))
        (let* ((index (timeline-pop! (sim-pending sim)))
               (now (sim-now sim))
               (token (incf (sim-next-token sim)))
               (before (aref (sim-sources sim) index))
               (work (source-work before)))
          (cond ((and work (> (work-ready-at before) now))
                 (timeline-add! (sim-pending sim) (work-ready-at before) index))
                (t
                 (let ((source (claim-source before now (sim-keys sim) token)))
                   (cond (source
                          (setf (aref (sim-sources sim) index) source)
                          (decf (sim-free-slots sim))
                          (measure! sim
                            (incf (measures-claimed m))
                            (histogram-record! (measures-lateness m)
                                               (max 0d0 (- now (aref (sim-due-since sim) index)))))
                          (spend! sim (costs-claim (sim-costs sim)))
                          (start-flight! sim index token now (source-lease-expiry source)))
                         (t
                          ;; FW-02's guards failed. Look again one tick later.
                          (timeline-add! (sim-pending sim)
                                         (+ now (keys-tick-seconds (sim-keys sim)))
                                         index))))))
          (next))))))

(defun pass-work! (sim)
  (setf (sim-pass sim) (pass-arrive (sim-pass sim) (sim-now sim)))
  (nlet next ((budget (new-pass-budget)))
    (multiple-value-bind (pass budget step)
        (pass-next-step (sim-pass sim) budget (sim-now sim) (sim-keys sim) (sim-pass-token sim)
                        :random (rng-uniform! (sim-rng sim)))
      (when step
        (setf (sim-pass sim) pass)
        (case step
          (:retention-claim
           (setf (sim-pass-claimed-at sim) (sim-now sim)))
          (:purge
           (multiple-value-bind (claimed-at expiry) (pass-lease (sim-pass sim))
             (declare (ignore claimed-at expiry)))
           (let ((claimed-at (sim-pass-claimed-at sim)))
             (measure! sim
               (incf (measures-retention-completed m))
               (when claimed-at
                 (histogram-record! (measures-retention-claim-to-purge m)
                                    (- (sim-now sim) claimed-at))
                 (let ((margin (- (+ claimed-at (keys-retention-lease-seconds (sim-keys sim)))
                                  (sim-now sim))))
                   (when (or (null (measures-retention-least-margin m))
                             (< margin (measures-retention-least-margin m)))
                     (setf (measures-retention-least-margin m) margin))))))
           (setf (sim-pass-claimed-at sim) nil)
           (incf (sim-pass-token sim)))
          ((:retention-retry :retention-failed)
           (setf (sim-pass-claimed-at sim) nil)
           (incf (sim-pass-token sim)))
          (:retention-stale-lease
           (measure! sim (incf (measures-retention-stale m)))))
        (spend! sim (costs-pass-row (sim-costs sim)))
        (next budget))))
  (let ((gap (- (sim-now sim) (sim-last-pass-end sim))))
    (measure! sim
      (incf (measures-pass-ticks m))
      (when (> gap (measures-longest-pass-gap m))
        (setf (measures-longest-pass-gap m) gap))))
  (setf (sim-last-pass-end sim) (sim-now sim)))

(defun tick! (sim timer?)
  (let ((start (sim-now sim)))
    (apply-results! sim)
    (recover-leases! sim)
    (scan! sim)
    (claim! sim)
    (when timer?
      (pass-work! sim))
    (let ((took (- (sim-now sim) start)))
      (measure! sim
        (incf (measures-ticks m))
        (incf (measures-tick-seconds-sum m) took)
        (when (> took (measures-longest-tick m))
          (setf (measures-longest-tick m) took))))))

;;; The loop.

(defun collect-finished! (sim)
  "Move every flight that has ended by now to the finished list. Returns
true when one of them wakes the scheduler."
  (nlet next ((wake? nil))
    (let ((first-finish (timeline-first-time (sim-flights sim))))
      (if (and first-finish (<= first-finish (sim-now sim)))
          (let ((flight (timeline-pop! (sim-flights sim))))
            (push flight (sim-finished sim))
            (incf (sim-free-slots sim))
            (decf (aref (sim-running sim) (flight-index flight)))
            (next (or wake? (flight-wake? flight))))
          wake?))))

(defun run-sim! (sim until)
  "Run until the clock reaches UNTIL. A tick begins when a fetch finishes
and wakes the scheduler, or when tick-seconds have passed since the last
tick that did pass work ended, whichever comes first."
  (nlet next ((woken? nil))
    (let* ((woken? (or (collect-finished! sim) woken?))
           (timer-at (+ (sim-last-pass-end sim) (keys-tick-seconds (sim-keys sim))))
           (now (sim-now sim)))
      (cond ((>= now until) sim)
            ((or woken? (>= now timer-at))
             (tick! sim (>= now timer-at))
             (next nil))
            (t
             ;; Idle: sleep until the next fetch ends or the timer fires.
             (let ((first-finish (timeline-first-time (sim-flights sim))))
               (setf (sim-now sim)
                     (min until (if first-finish (min first-finish timer-at) timer-at)))
               (next nil)))))))

(defun finish-measures! (sim)
  (let ((m (sim-measures sim))
        (now (sim-now sim)))
    (setf (measures-pass-backlog m) (pass-backlog (sim-pass sim)))
    (flet ((count-overdue! (timeline)
             (let ((heap (timeline-heap timeline)))
               (dotimes (i (fill-pointer heap))
                 (let ((since (car (aref heap i))))
                   (when (<= since now)
                     (incf (measures-overdue-at-end m))
                     (when (> (- now since) (measures-oldest-overdue-seconds m))
                       (setf (measures-oldest-overdue-seconds m) (- now since)))))))))
      (count-overdue! (sim-due sim))
      (count-overdue! (sim-pending sim)))
    m))

(defun simulate (keys workload costs &key (hours 6) (warm-up-hours 1) (seed 1))
  "Run one simulation and return its MEASURES."
  (let ((sim (make-sim keys workload costs :seed seed :warm-up (* 3600d0 warm-up-hours))))
    (run-sim! sim (* 3600d0 hours))
    (finish-measures! sim)))

;;; Examples.

(defun steady (sources seconds &rest profile-arguments)
  (make-workload :sources sources
                 :classes (list (cons 1 (apply #'make-profile :network (list :fixed seconds)
                                               profile-arguments)))))

(define-example "scheduler" "ADR 0017 capacity" "4 slots and 2-second fetches keep 3000 sources on a 30-minute schedule"
  (let ((m (simulate (make-keys) (steady 3000 2d0) (make-costs) :hours 4 :warm-up-hours 1)))
    (expect (> (measures-applied m) 17000))
    ;; Not 0: when every slot is idle nothing wakes the scheduler, so a source
    ;; that becomes due waits for the timer, up to tick-seconds.
    (expect (<= (histogram-quantile (measures-lateness m) 0.99) 60))
    (expect (zerop (measures-stale-healthy m)))
    (expect (zerop (measures-charged-healthy m)))))

(define-example "scheduler" "ADR 0017 capacity" "the same slots cannot keep 5000 such sources on schedule: lateness grows"
  (let ((m (simulate (make-keys) (steady 5000 2d0) (make-costs) :hours 4 :warm-up-hours 1)))
    (expect (> (histogram-quantile (measures-lateness m) 0.5) 300))
    (expect (plusp (measures-overdue-at-end m)))))

(define-example "scheduler" "ADR 0017 fetch lease" "a worst-case fetch of six timeouts leaves the default lease 180 seconds of margin"
  (let ((m (simulate (make-keys) (steady 20 180d0) (make-costs) :hours 3 :warm-up-hours 0)))
    (expect (plusp (measures-applied m)))
    (expect (near? (measures-least-margin m) 180d0 1d-3))
    (expect (zerop (measures-outlived-healthy m)))))

(define-example "scheduler" "ADR 0017 fetch lease" "a lost wake delays the result by at most one idle wait"
  (let ((m (simulate (make-keys) (steady 20 170d0) (make-costs :wake-loss-probability 1)
                     :hours 3 :warm-up-hours 0)))
    (expect (plusp (measures-applied m)))
    ;; With the wake: 360 - 170 = 190. Without it the result waits for the
    ;; timer, at most tick-seconds more.
    (expect (< (measures-least-margin m) 189d0))
    (expect (>= (measures-least-margin m) 130d0))
    (expect (zerop (measures-stale-healthy m)))))

(define-example "scheduler" "ADR 0017 fetch lease" "a fetch that hangs past its lease is charged, and its late result is stale"
  (let ((m (simulate (make-keys)
                     (steady 20 2d0 :overrun-probability 1 :overrun '(:fixed 400d0))
                     (make-costs) :hours 3 :warm-up-hours 0)))
    (expect (zerop (measures-applied m)))
    (expect (plusp (measures-charged-overrun m)))
    (expect (plusp (measures-stale-overrun m)))
    (expect (plusp (measures-outlived-overrun m)))
    (expect (zerop (measures-charged-healthy m)))))

(define-example "scheduler" "ADR 0017 scheduler tick" "pass work is done once per tick-seconds however often a fetch finishes"
  (let ((m (simulate (make-keys) (steady 3000 2d0) (make-costs) :hours 2 :warm-up-hours 0)))
    (expect (<= 118 (measures-pass-ticks m) 121))
    (expect (> (measures-ticks m) 2000))))

(define-example "scheduler" "ADR 0017 scheduler tick" "an idle scheduler scans 100 sources per tick: of 1000 due at once, 900 wait after the first"
  (let* ((keys (make-keys))
         (sim (make-sim keys (make-workload :sources 1000 :initial :all-due
                                            :classes (list (cons 1 (make-profile
                                                                    :network '(:fixed 1000d0)))))
                        (make-costs))))
    ;; Fetches never finish in this window, so only the timer begins ticks.
    (run-sim! sim 100d0)
    (expect (= (timeline-count (sim-due sim)) 900))))

(define-example "scheduler" "determinism" "the same seed gives the same run"
  (flet ((run ()
           (let ((m (simulate (make-keys)
                              (make-workload :sources 500
                                             :classes (list (cons 1 (make-profile
                                                                     :network '(:exponential 3d0)
                                                                     :failure-probability 0.1))))
                              (make-costs :apply 0.01d0 :busy-probability 0.01)
                              :hours 2 :warm-up-hours 0 :seed 42)))
             (list (measures-applied m) (measures-claimed m) (measures-least-margin m)))))
    (expect (equal (run) (run)))))

(define-example "scheduler" "cost" "a timer tick with a full budget takes its transactions' time"
  (let ((m (simulate (make-keys) (make-workload :sources 4
                                                :pass-load (make-pass-load
                                                            :maintenance-per-hour 100000))
                     (make-costs :pass-row 0.1d0) :hours 1 :warm-up-hours 0)))
    (expect (near? (measures-longest-tick m) 10d0 0.01d0))
    ;; The timer runs from the end of a pass tick: 60 idle + 10 of work.
    (expect (<= 50 (measures-pass-ticks m) 52))))

(define-example "scheduler" "ADR 0017 fetch lease" "work after the last request is outside the lease rule: 200 seconds of it gets a healthy fetch charged"
  (let ((m (simulate (make-keys)
                     (make-workload :sources 8
                                    :classes (list (cons 1 (make-profile :network '(:fixed 180d0)
                                                                         :parse '(:fixed 200d0)))))
                     (make-costs) :hours 3 :warm-up-hours 0)))
    (expect (zerop (measures-applied m)))
    (expect (plusp (measures-charged-healthy m)))
    (expect (plusp (measures-stale-healthy m)))
    (expect (plusp (measures-outlived-healthy m)))))

(define-example "scheduler" "ADR 0017 fetch lease" "network time is cut off at six timeouts, so a slow healthy fetch never outlives a valid lease"
  (let ((m (simulate (make-keys) (make-workload :sources 20
                                                :classes (list (cons 1 (make-profile
                                                                        :network '(:exponential 1000d0)))))
                     (make-costs) :hours 6 :warm-up-hours 0)))
    (expect (plusp (measures-applied m)))
    (expect (near? (measures-least-margin m) 180d0 1d-3))
    (expect (zerop (measures-outlived-healthy m)))
    (expect (zerop (measures-charged-healthy m)))))
