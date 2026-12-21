;;;; Spike 5, the experiments: the sweeps that answer the question, and the
;;;; report. Every table states its inputs; nothing here is a measurement of
;;;; a real system.

(in-package #:scheduler-sim)

(defvar *quick?* nil
  "Shorter runs, for a first look.")

(defun run-hours ()
  (if *quick?* 3 6))

;;; Capacity.
;;;
;;; SH-04 counts the interval from the time a result is applied, so a
;;; scheduler with too many sources does not fall behind a fixed timetable:
;;; every source's refresh period stretches. Capacity is therefore shown as
;;; the period the sources really get, at multiples of ADR 0017's figure.

(defun seconds (value)
  (format nil "~,1F" value))

(defun small-costs (&rest more)
  "Two milliseconds for every local transaction: enough to keep the timer
from falling in step with the sources, which it does when nothing takes
time."
  (apply #'make-costs (append more (list :apply 0.002d0 :recover 0.002d0 :scan-row 0.002d0
                                         :claim 0.002d0 :pass-row 0.002d0))))

(defun formula-capacity (keys mean-fetch-seconds)
  "ADR 0017: slots divided by the mean fetch time, times the interval."
  (floor (* (keys-max-concurrent keys) (interval-seconds keys)) mean-fetch-seconds))

(defun period-cells (keys profile costs sources)
  (let ((m (simulate keys (make-workload :sources sources :classes (list (cons 1 profile)))
                     costs :hours (* 2 (run-hours)) :warm-up-hours 2)))
    (list sources
          (seconds (histogram-mean (measures-period m)))
          (histogram-quantile (measures-period m) 0.99)
          (seconds (/ (histogram-mean (measures-period m)) (interval-seconds keys)))
          (format nil "~D" (round (measures-applied m) (- (* 2 (run-hours)) 2))))))

(defun capacity-table ()
  (list
   "Capacity against the keys"
   "'Fast' is a fetch of 2 seconds on average (exponential, cut off at six timeouts); 'worst' is every fetch at six timeouts of 30 seconds. Each local transaction takes 2 milliseconds. 'Sources' is ADR 0017's figure (slots divided by the mean fetch time, times the interval) times the load. 'Period' is the time between two applied results of one source; the interval is its least value. Nothing is dropped when there are too many sources: every period stretches."
   '("Slots" "Interval (min)" "Fetch" "Load" "Sources" "Mean period (s)" "99th percentile (s)" "Period / interval" "Fetches per hour")
   (mapcan (lambda (case)
             (destructuring-bind (slots interval name mean profile) case
               (let* ((keys (make-keys :max-concurrent slots :interval-minutes interval))
                      (formula (formula-capacity keys mean)))
                 (mapcar (lambda (load)
                           (list* slots interval name load
                                  (period-cells keys profile (small-costs)
                                                (max 1 (round (* load formula))))))
                         '(0.5 0.9 1.0 1.1 1.5)))))
           (let ((fast (make-profile :network '(:exponential 2d0)))
                 (worst (make-profile :network '(:fixed 180d0))))
             `((1 30 "fast" 2 ,fast) (4 30 "fast" 2 ,fast) (16 30 "fast" 2 ,fast)
               (4 5 "fast" 2 ,fast)
               (4 30 "worst" 180 ,worst) (16 30 "worst" 180 ,worst))))))

(defun apply-cost-table ()
  (list
   "Capacity when applying a result takes time"
   "Default keys, 'fast' fetches, 3600 sources (ADR 0017's figure). ADR 0017 assumes that applying a result takes little time beside the fetch. The scheduler applies results one at a time, so it cannot apply more than one result per apply time."
   '("Apply (s)" "One writer's limit, per hour" "Sources" "Mean period (s)" "99th percentile (s)" "Period / interval" "Fetches per hour")
   (mapcar (lambda (apply)
             (let ((keys (make-keys)))
               (list* (format nil "~,2F" apply) (floor 3600 apply)
                      (period-cells keys (make-profile :network '(:exponential 2d0))
                                    (small-costs :apply apply) 3600))))
           '(0.01d0 0.05d0 0.25d0 0.5d0 1d0 2d0))))

;;; Lease margin of a healthy fetch.

(defun full-pass-load ()
  "Enough arrivals that every timer tick spends its whole budget."
  (make-pass-load :eligible-per-hour 3000 :archive-expiry-per-hour 3000
                  :marker-per-hour 3000 :orphan-per-hour 12000
                  :maintenance-per-hour 12000))

(defun retention-pass-load ()
  "As FULL-PASS-LOAD, but with few expiry and marker rows: those are spent
before selection, so a full budget of them leaves no row for an item."
  (make-pass-load :eligible-per-hour 12000 :archive-expiry-per-hour 600
                  :marker-per-hour 600 :orphan-per-hour 12000
                  :maintenance-per-hour 12000))

(defun margin-run (keys costs &key (parse '(:fixed 0d0)) (hours (* 4 (run-hours))))
  "Sixteen slots; 2000 sources of 2-second fetches keep the scheduler busy,
and 100 sources whose every fetch takes the full six timeouts show the
margin in the worst case."
  (simulate (make-keys :max-concurrent 16
                       :fetch-lease-seconds (keys-fetch-lease-seconds keys))
            (make-workload :sources 2100
                           :classes (list (cons 20/21 (make-profile :network '(:exponential 2d0)))
                                          (cons 1/21 (make-profile :network '(:fixed 180d0)
                                                                   :parse parse)))
                           :pass-load (full-pass-load))
            costs :hours hours :warm-up-hours 0))

(defun uniform-costs (seconds &rest more)
  (apply #'make-costs :apply seconds :recover seconds :scan-row seconds :claim seconds
                      :pass-row seconds more))

(defun margin-cells (measures keys)
  "The margin a fetch of the full six timeouts has left when its result
waits the longest wait seen: lease - work bound - longest wait."
  (list (format nil "~,1F" (- (keys-fetch-lease-seconds keys) (fetch-work-bound keys)
                              (measures-longest-wait measures)))
        (format nil "~,1F" (measures-longest-wait measures))
        (format nil "~,1F" (measures-longest-tick measures))
        (measures-applied measures)
        (measures-stale-healthy measures)
        (measures-charged-healthy measures)))

(defun lease-names (keys)
  (format nil "~D" (keys-fetch-lease-seconds keys)))

(defun margin-table ()
  (list
   "Lease margin of a healthy fetch against the cost of a local transaction"
   "Sixteen slots. 2000 sources with 2-second fetches keep the scheduler busy; 100 more take the full six timeouts (180 seconds) every time. All succeed. Every timer tick has a full budget of pass work. 'Longest wait' is the longest time from the end of a fetch to the apply of its result. 'Cost' is the time of each local transaction of the tick. 'Worst-case margin' is the lease minus six timeouts minus the longest wait: what a six-timeout fetch has left if its result meets that wait. Below 0 such a fetch's result would be thrown away and its lease's expiry charged to the source as a failure. 'Stale' and 'charged' count how often that happened to one of the 100 slow sources in this run, which is rarer: the longest wait has to fall on one of them. A full timer tick here is about 330 transactions, so its length is about 330 times the cost. The longest wait grows with the length of the run; these are samples, not bounds."
   '("Fetch lease (s)" "Cost (s)" "Wake lost" "Worst-case margin (s)" "Longest wait (s)" "Longest tick (s)" "Applied" "Stale" "Charged")
   (mapcan (lambda (lease)
             (mapcan (lambda (cost)
                       (mapcar (lambda (loss)
                                 (let ((keys (make-keys :fetch-lease-seconds lease)))
                                   (list* (lease-names keys) (format nil "~,3F" cost) (if (zerop loss) "never" "always")
                                          (margin-cells
                                           (margin-run keys (uniform-costs
                                                             cost :wake-loss-probability loss))
                                           keys))))
                               '(0 1)))
                     '(0.001d0 0.01d0 0.05d0 0.1d0 0.15d0 0.2d0 0.3d0)))
           '(301 360))))

(defun busy-table ()
  (list
   "Lease margin when transactions wait for the write lock"
   "As above, with each transaction costing 0.01 seconds, and each one waiting for the write lock with the given probability, a uniform time up to ADR 0005's busy timeout of 5 seconds."
   '("Fetch lease (s)" "Wait probability" "Worst-case margin (s)" "Longest wait (s)" "Longest tick (s)" "Applied" "Stale" "Charged")
   (mapcan (lambda (lease)
             (mapcar (lambda (probability)
                       (let ((keys (make-keys :fetch-lease-seconds lease)))
                         (list* (lease-names keys) probability
                                (margin-cells
                                 (margin-run keys (uniform-costs
                                                   0.01d0 :busy-probability probability))
                                 keys))))
                     '(0.01 0.05 0.1 0.15)))
           '(301 360))))

(defun parse-table ()
  (list
   "Lease margin when work follows the last request"
   "The lease rule counts six requests. The model's fetch pipeline also parses and sanitizes in the transport thread before it wakes the scheduler. Here the 100 slow sources take 180 seconds of network time and then the given time before the wake; local transactions cost 0.01 seconds. 'Outlived' counts fetches still running when their lease expired."
   '("Fetch lease (s)" "After the last request (s)" "Least margin (s)" "Applied" "Stale" "Charged" "Outlived")
   (mapcan (lambda (lease)
             (mapcar (lambda (parse)
                       (let* ((keys (make-keys :fetch-lease-seconds lease))
                              (m (margin-run keys (uniform-costs 0.01d0)
                                             :parse (list :fixed parse))))
                         (list (lease-names keys) (round parse)
                               (if (measures-least-margin m)
                                   (format nil "~,1F" (measures-least-margin m))
                                   "-")
                               (measures-applied m) (measures-stale-healthy m)
                               (measures-charged-healthy m) (measures-outlived-healthy m))))
                     '(0d0 30d0 60d0 110d0 130d0 170d0 190d0)))
           '(301 360))))

;;; The retention lease.

(defun retention-cells (m)
  (list (seconds (histogram-largest (measures-retention-claim-to-purge m)))
        (seconds (measures-longest-tick m))
        (seconds (measures-longest-pass-gap m))
        (measures-retention-completed m) (measures-retention-charged m)
        (measures-retention-failed m)))

(defun retention-table ()
  (list
   "The retention lease"
   "A full budget of pass work in every timer tick. 'Claim to purge' is the longest time from a retention item's claim (RT-02) to its purge (RT-05) among the items that finished. 'Pass gap' is the longest time between the ends of two timer ticks. 'Charged' counts leases that expired and cost an attempt. The first rows give every local transaction the same cost with 40 sources. The last rows are the case a reviewer built: a scan row costs 0.5 seconds and every other transaction 0.001, with 30000 sources on 16 slots, so every tick scans 100 rows and stays under 60 seconds."
   '("Retention lease (s)" "Case" "Longest claim to purge (s)" "Longest tick (s)" "Longest pass gap (s)" "Completed" "Charged" "Failed")
   (mapcan (lambda (lease)
             (let ((keys (make-keys :retention-lease-seconds lease :max-concurrent 16)))
               (append
                (mapcar (lambda (cost)
                          (list* lease (format nil "every transaction ~,2F s" cost)
                                 (retention-cells
                                  (simulate keys
                                            (make-workload :sources 40
                                                           :pass-load (retention-pass-load))
                                            (uniform-costs cost)
                                            :hours (run-hours) :warm-up-hours 0))))
                        '(0.001d0 0.05d0 0.1d0 0.15d0))
                (list
                 (list* lease "scan row 0.50 s, others 0.001 s"
                        (retention-cells
                         (simulate keys
                                   (make-workload :sources 30000
                                                  :classes (list (cons 1 (make-profile
                                                                          :network '(:exponential 2d0))))
                                                  :pass-load (make-pass-load
                                                              :eligible-per-hour 12000
                                                              :archive-expiry-per-hour 1200
                                                              :marker-per-hour 1200))
                                   (make-costs :apply 0.001d0 :recover 0.001d0 :scan-row 0.5d0
                                               :claim 0.001d0 :pass-row 0.001d0)
                                   :hours (run-hours) :warm-up-hours 0)))))))
           '(121 300))))

;;; Work that outlives its lease (MD-LIF-08).

(defun outlived-table ()
  (list
   "Work still running when its lease expires"
   "Default keys except the lease. 400 sources of 2-second fetches; local transactions cost 0.01 seconds. With the given probability a fetch ignores its timeouts and runs a uniform 0 to 600 seconds beyond the six timeouts. Both numbers are inputs. 'Expected' is that probability times the share of such overruns that pass the lease, worked out by hand. The simulation returns it: whether a fetch outlives its lease is fixed when it is claimed, and nothing the scheduler does changes it."
   '("Fetch lease (s)" "Overrun probability" "Fetches" "Outlived" "Per 1000 fetches" "Expected per 1000" "Longest time past the expiry (s)")
   (mapcan (lambda (lease)
             (mapcar (lambda (probability)
                       (let* ((keys (make-keys :fetch-lease-seconds lease))
                              (m (simulate keys
                                           (make-workload
                                            :sources 400
                                            :classes (list (cons 1 (make-profile
                                                                    :overrun-probability probability
                                                                    :overrun '(:uniform 0d0 600d0)))))
                                           (uniform-costs 0.01d0)
                                           :hours (* 4 (run-hours)) :warm-up-hours 0))
                              (outlived (+ (measures-outlived-overrun m)
                                           (measures-outlived-healthy m)))
                              (share (/ (max 0 (- 600 (- lease 180))) 600)))
                         (list lease probability (measures-claimed m) outlived
                               (format nil "~,2F" (/ (* 1000d0 outlived)
                                                     (max 1 (measures-claimed m))))
                               (format nil "~,2F" (* 1000d0 probability share))
                               (seconds (histogram-largest (measures-outlived-seconds m))))))
                     '(0 0.001 0.01)))
           '(301 360 780))))

;;; The idle wait.

(defun idle-table ()
  (list
   "Lateness when the slots are not full"
   "'Fast' fetches; each local transaction takes 2 milliseconds. Nothing begins a tick when a source becomes due: a tick begins when a fetch finishes or when the timer fires. So while no fetch is in flight, a source that becomes due waits for the timer. How long depends on where its due time falls between two timer ticks; the limit is one tick-seconds plus the length of a tick."
   '("Sources" "Tick (s)" "Median lateness (s)" "99th percentile (s)" "Largest (s)" "Ticks that hit the scan limit")
   (mapcar (lambda (case)
             (destructuring-bind (sources tick) case
               (let ((m (simulate (make-keys :tick-seconds tick)
                                  (make-workload :sources sources
                                                 :classes (list (cons 1 (make-profile
                                                                         :network '(:exponential 2d0)))))
                                  (small-costs) :hours (run-hours) :warm-up-hours 1)))
                 (list sources tick
                       (histogram-quantile (measures-lateness m) 0.5)
                       (histogram-quantile (measures-lateness m) 0.99)
                       (format nil "~,1F" (histogram-largest (measures-lateness m)))
                       (measures-scan-limited-ticks m)))))
           '((100 60) (500 60) (1000 60) (100 10) (1000 10) (1000 1)))))

;;; The report.

(defparameter *tables*
  '(capacity-table apply-cost-table idle-table margin-table busy-table parse-table
    retention-table outlived-table))

(defun write-table (stream table)
  (destructuring-bind (title note header rows) table
    (format stream "~&** ~A~%~%~A~%~%" title note)
    (format stream "|~{ ~A |~}~%|-~%" header)
    (dolist (row rows)
      (format stream "|~{ ~A |~}~%" row))
    (terpri stream)))

(defun run-experiments! (directory example-failures)
  "Run every table and write out/report.org. Returns the exit code."
  (let* ((*quick?* (equal (uiop:getenv "QUICK") "1"))
         (path (merge-pathnames "out/report.org" directory))
         (start (get-internal-real-time)))
    (ensure-directories-exist path)
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (format stream "#+title: Scheduler simulation: report~%~%")
      (format stream "Written by =make spike NAME=scheduler-sim=~:[~;, with QUICK=1~]. Each run simulates ~D hours; the outlived table four times that. Seed 1.~%~%"
              *quick?* (run-hours))
      (format stream "* Examples~%~%| File | Rule | Example | Result |~%|-~%")
      (run-examples nil stream)
      (format stream "~%Example failures: ~D~%~%* Tables~%~%" example-failures)
      (dolist (name *tables*)
        (let ((began (get-internal-real-time)))
          (write-table stream (funcall name))
          (format t "~&~(~A~): ~,1F s~%" name
                  (/ (- (get-internal-real-time) began) internal-time-units-per-second))
          (finish-output))))
    (format t "~&Report: ~A (~,1F s)~%" path
            (/ (- (get-internal-real-time) start) internal-time-units-per-second))
    (if (zerop example-failures) 0 1)))
