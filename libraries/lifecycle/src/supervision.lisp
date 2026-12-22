;;;; The worker supervision decisions of ADR 0007, "Workers and
;;;; supervision": pure. They read no clock and hold no state; the
;;;; supervisor in supervisor.lisp gives them times and applies what they
;;;; answer.

(in-package #:konbini.lib.lifecycle)

(alexandria:define-constant +restart-backoff-cap-ms+ 60000
  :documentation "The fixed cap on the restart backoff, jitter included.")

(defun restart-backoff-ms (attempt jitter)
  "The wait before restart number ATTEMPT of a worker, 1 for its first
restart, in milliseconds: 1000 doubled for each earlier attempt, times one
plus JITTER, a real in [0, 1), rounded down, and never more than
+RESTART-BACKOFF-CAP-MS+, jitter included. An ATTEMPT that is not a positive
integer or a JITTER outside [0, 1) is a TYPE-ERROR."
  (check-type attempt (integer 1))
  (check-type jitter (real 0 (1)))
  ;; 1000 * 2^7 already passes the cap, so the exponent stops growing there:
  ;; a huge attempt costs no huge number. The jitter is taken exactly, so a
  ;; float just under 1 does not round up to 1.
  (let ((doubled (* 1000 (expt 2 (min (1- attempt) 7)))))
    (min +restart-backoff-cap-ms+ (floor (* doubled (+ 1 (rational jitter)))))))

(defun restart-budget-exhausted? (restart-times now-ms restart-max window-seconds)
  "True when a worker that needs a restart at NOW-MS may not have one: it
was already restarted RESTART-MAX times within the last WINDOW-SECONDS.
RESTART-TIMES is the list of the times, in milliseconds on the same clock, at
which its earlier restarts were started, in any order. A restart exactly
WINDOW-SECONDS old has left the window."
  (check-type restart-times list)
  (check-type now-ms integer)
  (check-type restart-max (integer 1))
  (check-type window-seconds (integer 1))
  (let ((window-ms (* 1000 window-seconds)))
    (>= (count-if (lambda (started-ms) (< (- now-ms started-ms) window-ms))
                  restart-times)
        restart-max)))

(defun heartbeat-stalled? (last-heartbeat-ms now-ms stall-threshold-ms)
  "True when a heartbeat recorded at LAST-HEARTBEAT-MS is older at NOW-MS
than STALL-THRESHOLD-MS: at the threshold exactly it is not."
  (check-type last-heartbeat-ms integer)
  (check-type now-ms integer)
  (check-type stall-threshold-ms (integer 1))
  (> (- now-ms last-heartbeat-ms) stall-threshold-ms))

(defun supervisor-tick-ms (stall-thresholds-ms)
  "The period of a supervisor's tick for workers with STALL-THRESHOLDS-MS, a
list of positive integers: one tenth of the smallest, rounded down, at least
1 and at most 1000 (the Phase 1 plan, decision 14). 1000 for no worker."
  (check-type stall-thresholds-ms list)
  (if (endp stall-thresholds-ms)
      1000
      (max 1 (min 1000 (floor (reduce #'min stall-thresholds-ms) 10)))))

(defun supervision-step (observation now-ms &key restart-max window-seconds cancel-wait-ms
                                              jitter replacement-inhibited?)
  "What the supervisor does next for one worker, as a list: a keyword and its
arguments. OBSERVATION is a property list of what the supervisor sees:

  :phase               :live, a generation's thread was started and the
                       worker is not waiting for a restart; :waiting, a
                       restart is scheduled; :terminal; or :stopped
  :thread-alive?       whether the current generation's thread is alive
  :reported?           whether that generation made its initial report
  :last-heartbeat-ms   its last heartbeat (its start time before the first)
  :stall-threshold-ms  the worker's declared threshold
  :cancel-requested-ms when its cancellation was requested for a stall, or NIL
  :restart-times       the start times of the worker's earlier restarts
  :restart-due-ms      when the scheduled restart is due (:waiting only)

The answers, by the first rule that fits:

- (:none) in :terminal and :stopped, and in :waiting before :restart-due-ms.
- (:start-generation) in :waiting at or after :restart-due-ms; with
  REPLACEMENT-INHIBITED? it is (:stop) instead: no replacement is started
  once a drain began.
- In :live with the thread dead: the generation ended, by an error at its
  boundary, by returning, or after a cancellation. With
  REPLACEMENT-INHIBITED?, (:stop). Else (:terminal :restart-budget-exhausted)
  when RESTART-BUDGET-EXHAUSTED? says so, else (:schedule-restart DUE-MS)
  with DUE-MS = NOW-MS plus RESTART-BACKOFF-MS of the next attempt number
  (one more than the length of :restart-times) and JITTER.
- In :live with the thread alive and :cancel-requested-ms set:
  (:terminal :stall-outlasted-cancel-wait) once CANCEL-WAIT-MS has passed
  since the request (at exactly the wait it has), else (:none). No
  replacement is ever started beside a live thread.
- In :live with the thread alive and no cancellation requested:
  (:request-cancel) when HEARTBEAT-STALLED? says the heartbeat is older than
  the threshold, else (:none).

It is pure: the same arguments give the same answer."
  (let ((phase (getf observation :phase))
        (alive? (getf observation :thread-alive?))
        (cancel-requested-ms (getf observation :cancel-requested-ms)))
    (ecase phase
      ((:terminal :stopped) '(:none))
      (:waiting
       (cond ((< now-ms (getf observation :restart-due-ms)) '(:none))
             (replacement-inhibited? '(:stop))
             (t '(:start-generation))))
      (:live
       (cond ((not alive?)
              (let ((restart-times (getf observation :restart-times)))
                (cond (replacement-inhibited? '(:stop))
                      ((restart-budget-exhausted? restart-times now-ms restart-max
                                                  window-seconds)
                       '(:terminal :restart-budget-exhausted))
                      (t (list :schedule-restart
                               (+ now-ms (restart-backoff-ms (1+ (length restart-times))
                                                             jitter)))))))
             (cancel-requested-ms
              (if (>= (- now-ms cancel-requested-ms) cancel-wait-ms)
                  '(:terminal :stall-outlasted-cancel-wait)
                  '(:none)))
             ((heartbeat-stalled? (getf observation :last-heartbeat-ms) now-ms
                                  (getf observation :stall-threshold-ms))
              '(:request-cancel))
             (t '(:none)))))))
