;;;; Spike 5, shared core: the package, the keys of ADR 0017 with their
;;;; validation, a seeded random source, a time-ordered queue, a histogram,
;;;; and the example harness. Everything else in lib/ builds on this file.

(defpackage #:scheduler-sim
  (:use #:common-lisp)
  (:import-from #:serapeum #:nlet))

(in-package #:scheduler-sim)

;;; Conditions.

(define-condition expectation-failed (error)
  ((what :initarg :what :reader expectation-what))
  (:report (lambda (condition stream)
             (format stream "expected ~S" (expectation-what condition)))))

(define-condition invalid-keys (error)
  ((why :initarg :why :reader invalid-keys-why))
  (:report (lambda (condition stream)
             (format stream "the keys fail validation: ~A" (invalid-keys-why condition)))))

;;; The keys. Times are in seconds unless the name says otherwise. All times
;;; in the simulation are double-floats of seconds since the start.

(defstruct (keys (:constructor %make-keys))
  "The ADR 0017 keys the simulation reads, with their defaults."
  (interval-minutes 30 :read-only t)          ; shimbun.fetch.interval-minutes
  (max-concurrent 4 :read-only t)             ; shimbun.fetch.max-concurrent
  (deactivated-probe-hours 24 :read-only t)   ; shimbun.fetch.deactivated-probe-hours
  (fetch-lease-seconds 360 :read-only t)      ; shimbun.fetch.lease-seconds
  (retention-lease-seconds 300 :read-only t)  ; shimbun.retention.lease-seconds
  (retention-max-attempts 5 :read-only t)     ; shimbun.retention.max-attempts
  (tick-seconds 60 :read-only t)              ; shimbun.scheduler.tick-seconds
  (http-timeout-seconds 30 :read-only t)      ; shimbun.http.timeout-seconds
  (max-consecutive-failures 10 :read-only t)) ; shimbun.fetch.max-consecutive-failures

(defun fetch-work-bound (keys)
  "ADR 0017: six requests, each bounded by the HTTP timeout."
  (* 6 (keys-http-timeout-seconds keys)))

(defun minimum-fetch-lease (keys)
  "The smallest fetch lease that ADR 0017's rule accepts."
  (+ (keys-tick-seconds keys) (fetch-work-bound keys) 60 1))

(defun minimum-retention-lease (keys)
  (+ (keys-tick-seconds keys) 60 1))

(defun keys-problem (keys)
  "NIL when KEYS pass ADR 0017's ranges and lease rules, else a string."
  (flet ((outside (value low high) (not (and (integerp value) (<= low value high)))))
    (cond ((outside (keys-interval-minutes keys) 5 1440) "interval-minutes")
          ((outside (keys-max-concurrent keys) 1 16) "max-concurrent")
          ((outside (keys-deactivated-probe-hours keys) 1 168) "deactivated-probe-hours")
          ((outside (keys-fetch-lease-seconds keys) 60 86400) "fetch-lease-seconds")
          ((outside (keys-retention-lease-seconds keys) 60 3600) "retention-lease-seconds")
          ((outside (keys-retention-max-attempts keys) 1 20) "retention-max-attempts")
          ((outside (keys-tick-seconds keys) 1 60) "tick-seconds")
          ((< (keys-fetch-lease-seconds keys) (minimum-fetch-lease keys))
           "fetch lease not greater than tick + 6 x timeout + 60")
          ((< (keys-retention-lease-seconds keys) (minimum-retention-lease keys))
           "retention lease not greater than tick + 60"))))

(defun without-key (key plist)
  (nlet walk ((left plist) (kept '()))
    (cond ((endp left) (nreverse kept))
          ((eq (first left) key) (walk (cddr left) kept))
          (t (walk (cddr left) (list* (second left) (first left) kept))))))

(defun make-keys (&rest arguments)
  "Keys that pass validation, or an INVALID-KEYS error. :VALIDATE? NIL skips
the check, for experiments that go outside the rules on purpose."
  (let* ((validate? (getf arguments :validate? t))
         (keys (apply #'%make-keys (without-key :validate? arguments)))
         (problem (and validate? (keys-problem keys))))
    (when problem
      (error 'invalid-keys :why problem))
    keys))

(defun interval-seconds (keys)
  (* 60 (keys-interval-minutes keys)))

;;; A seeded random source. Mutable: the simulation's shell owns one.

(defstruct (rng (:constructor make-rng (seed &aux (state (logand (+ seed 1442695040888963407)
                                                                  #xFFFFFFFFFFFFFFFF)))))
  (state 0 :type (unsigned-byte 64)))

(defun rng-next! (rng)
  "The next 64 bits (splitmix64)."
  (let* ((s (logand (+ (rng-state rng) #x9E3779B97F4A7C15) #xFFFFFFFFFFFFFFFF))
         (z s)
         (z (logand (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9) #xFFFFFFFFFFFFFFFF))
         (z (logand (* (logxor z (ash z -27)) #x94D049BB133111EB) #xFFFFFFFFFFFFFFFF)))
    (setf (rng-state rng) s)
    (logxor z (ash z -31))))

(defun rng-uniform! (rng)
  "A double-float in [0, 1)."
  (/ (float (ash (rng-next! rng) -11) 1d0) (float (ash 1 53) 1d0)))

(defun rng-between! (rng low high)
  (+ low (* (- high low) (rng-uniform! rng))))

(defun rng-exponential! (rng mean)
  (* (- mean) (log (- 1d0 (rng-uniform! rng)))))

(defun rng-chance! (rng probability)
  "True with PROBABILITY. Draws nothing when PROBABILITY is 0 or 1."
  (cond ((<= probability 0) nil)
        ((>= probability 1) t)
        (t (< (rng-uniform! rng) probability))))

;;; A queue ordered by time: a binary heap of (time . item). Mutable.

(defstruct (timeline (:constructor make-timeline ()))
  (heap (make-array 64 :adjustable t :fill-pointer 0)))

(defun timeline-empty? (timeline)
  (zerop (fill-pointer (timeline-heap timeline))))

(defun timeline-count (timeline)
  (fill-pointer (timeline-heap timeline)))

(defun timeline-add! (timeline time item)
  (let ((heap (timeline-heap timeline)))
    (vector-push-extend (cons time item) heap)
    (nlet up ((i (1- (fill-pointer heap))))
      (let ((parent (floor (1- i) 2)))
        (when (and (plusp i) (< (car (aref heap i)) (car (aref heap parent))))
          (rotatef (aref heap i) (aref heap parent))
          (up parent))))
    timeline))

(defun timeline-first-time (timeline)
  "The earliest time, or NIL when empty."
  (unless (timeline-empty? timeline)
    (car (aref (timeline-heap timeline) 0))))

(defun timeline-pop! (timeline)
  "Remove the earliest entry. Returns (values item time)."
  (let* ((heap (timeline-heap timeline))
         (top (aref heap 0))
         (last (vector-pop heap))
         (size (fill-pointer heap)))
    (when (plusp size)
      (setf (aref heap 0) last)
      (nlet down ((i 0))
        (let* ((left (1+ (* 2 i)))
               (right (1+ left))
               (least i)
               (least (if (and (< left size) (< (car (aref heap left)) (car (aref heap least))))
                          left least))
               (least (if (and (< right size) (< (car (aref heap right)) (car (aref heap least))))
                          right least)))
          (unless (= least i)
            (rotatef (aref heap i) (aref heap least))
            (down least)))))
    (values (cdr top) (car top))))

;;; A histogram of non-negative seconds, one bucket per second up to a
;;; limit; larger values share the last bucket. Mutable.

(defstruct (histogram (:constructor make-histogram
                          (&optional (limit 172800)
                           &aux (buckets (make-array (1+ limit) :element-type 'fixnum
                                                                :initial-element 0)))))
  (buckets nil)
  (count 0)
  (sum 0d0)
  (largest 0d0)
  (least nil))

(defun histogram-record! (histogram seconds)
  (let* ((buckets (histogram-buckets histogram))
         (index (min (1- (length buckets)) (max 0 (floor seconds)))))
    (incf (aref buckets index))
    (incf (histogram-count histogram))
    (incf (histogram-sum histogram) seconds)
    (when (> seconds (histogram-largest histogram))
      (setf (histogram-largest histogram) seconds))
    (when (or (null (histogram-least histogram)) (< seconds (histogram-least histogram)))
      (setf (histogram-least histogram) seconds))
    histogram))

(defun histogram-mean (histogram)
  (if (zerop (histogram-count histogram))
      0d0
      (/ (histogram-sum histogram) (histogram-count histogram))))

(defun histogram-quantile (histogram fraction)
  "The lower edge of the bucket that holds the FRACTION quantile, in seconds;
0 when nothing was recorded."
  (let ((target (* fraction (histogram-count histogram)))
        (buckets (histogram-buckets histogram)))
    (nlet walk ((index 0) (seen 0))
      (if (>= index (length buckets))
          (1- (length buckets))
          (let ((seen (+ seen (aref buckets index))))
            (if (and (plusp seen) (>= seen target))
                index
                (walk (1+ index) seen)))))))

;;; Examples.

(defvar *examples* '()
  "Entries (file rule title function), newest first.")

(defmacro define-example (file rule title &body body)
  "Define a check of RULE (an ID from the records, such as \"FW-04\"), listed
under FILE. It passes when BODY returns without an error. Use EXPECT."
  `(push (list ,file ,rule ,title (lambda () ,@body t)) *examples*))

(defmacro expect (form)
  `(unless ,form (error 'expectation-failed :what ',form)))

(defun near? (a b &optional (tolerance 1d-6))
  (<= (abs (- a b)) tolerance))

(define-example "core" "ADR 0017" "the default keys pass, and the default lease is 60 above the rule"
  (let ((keys (make-keys)))
    (expect (= (minimum-fetch-lease keys) 301))
    (expect (= (minimum-retention-lease keys) 121))))

(define-example "core" "ADR 0017" "a fetch lease at tick + 6 x timeout + 60 is refused; one more second passes"
  (expect (handler-case (progn (make-keys :fetch-lease-seconds 300) nil)
            (invalid-keys () t)))
  (expect (make-keys :fetch-lease-seconds 301)))

(define-example "core" "timeline" "entries come out in time order"
  (let ((timeline (make-timeline)))
    (dolist (time '(5d0 1d0 3d0 4d0 2d0))
      (timeline-add! timeline time time))
    (expect (equal (list (timeline-pop! timeline) (timeline-pop! timeline) (timeline-pop! timeline)
                         (timeline-pop! timeline) (timeline-pop! timeline))
                   '(1d0 2d0 3d0 4d0 5d0)))
    (expect (timeline-empty? timeline))))

(define-example "core" "rng" "the same seed gives the same numbers, in [0, 1)"
  (let ((a (make-rng 7)) (b (make-rng 7)))
    (dotimes (i 1000)
      (let ((x (rng-uniform! a)))
        (expect (= x (rng-uniform! b)))
        (expect (and (<= 0d0 x) (< x 1d0)))))))

(define-example "core" "histogram" "quantiles and the mean"
  (let ((histogram (make-histogram 100)))
    (dotimes (i 100)
      (histogram-record! histogram (float i 1d0)))
    (expect (= (histogram-quantile histogram 0.5) 49))
    (expect (= (histogram-quantile histogram 1) 99))
    (expect (near? (histogram-mean histogram) 49.5d0))))
