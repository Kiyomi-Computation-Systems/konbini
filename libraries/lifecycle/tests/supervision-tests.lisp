(in-package #:konbini.lib.lifecycle.tests)

;;;; The pure supervision decisions (ADR 0007, "Workers and supervision").

(define-test the-backoff-never-exceeds-its-cap
  (is = 60000 +restart-backoff-cap-ms+)
  (is = 1000 (restart-backoff-ms 1 0))
  (is = 2000 (restart-backoff-ms 2 0))
  (is = 60000 (restart-backoff-ms 30 0.999)))

(define-test the-backoff-doubles-then-caps
  (is = 1000 (restart-backoff-ms 1 0))
  (is = 2000 (restart-backoff-ms 2 0))
  (is = 4000 (restart-backoff-ms 3 0))
  (is = 32000 (restart-backoff-ms 6 0))
  (is = 60000 (restart-backoff-ms 7 0) "64000 is capped")
  (is = 60000 (restart-backoff-ms 60 0))
  (is = 60000 (restart-backoff-ms 5000 0) "a huge attempt needs no huge number"))

(define-test the-backoff-applies-jitter-and-rounds-down
  (is = 1500 (restart-backoff-ms 1 1/2))
  (is = 1999 (restart-backoff-ms 1 0.9999999))
  (is = 1999 (restart-backoff-ms 1 (- 1 (/ 1 1000000))))
  (is = 3999 (restart-backoff-ms 2 (- 1 (/ 1 1000000))))
  (is = 60000 (restart-backoff-ms 6 0.999) "63968 is capped")
  (is = 60000 (restart-backoff-ms 7 0.999))
  (is = 24000 (restart-backoff-ms 5 1/2)))

(define-test the-backoff-refuses-wrong-types
  (fail (restart-backoff-ms 0 0) 'type-error)
  (fail (restart-backoff-ms -1 0) 'type-error)
  (fail (restart-backoff-ms 1.5 0) 'type-error)
  (fail (restart-backoff-ms 1 1) 'type-error)
  (fail (restart-backoff-ms 1 -0.1) 'type-error)
  (fail (restart-backoff-ms 1 "0") 'type-error))

(define-test the-backoff-is-bounded-and-monotone
  (true (check-property
         "backoff bounds"
         (gen-tuple (gen-integer 1 200) (gen-integer 0 999999))
         (lambda (input)
           (destructuring-bind (attempt micro) input
             (let ((ms (restart-backoff-ms attempt (/ micro 1000000))))
               (and (<= 1000 ms +restart-backoff-cap-ms+)))))
         :cases 300))
  (true (check-property
         "backoff is non-decreasing in the attempt"
         (gen-tuple (gen-integer 1 100) (gen-integer 0 999999))
         (lambda (input)
           (destructuring-bind (attempt micro) input
             (let ((jitter (/ micro 1000000)))
               (<= (restart-backoff-ms attempt jitter)
                   (restart-backoff-ms (1+ attempt) jitter)))))
         :cases 300)))

(define-test a-restart-exactly-a-window-old-has-left-the-window
  ;; Window 100 s = 100000 ms.
  (false (restart-budget-exhausted? '(0) 100000 1 100) "exactly a window old")
  (true (restart-budget-exhausted? '(0) 99999 1 100) "a millisecond short of a window")
  (true (restart-budget-exhausted? '(1) 100000 1 100))
  (false (restart-budget-exhausted? '() 5 1 100) "no restart at all")
  (true (restart-budget-exhausted? '(300 100 200) 1000 3 100) "any order")
  (false (restart-budget-exhausted? '(300 100 200) 1000 4 100) "one short of the maximum")
  (false (restart-budget-exhausted? '(0 50000 60000) 100000 3 100)
         "the oldest has left, two remain")
  (true (restart-budget-exhausted? '(1 50000 60000) 100000 3 100)))

(define-test a-heartbeat-is-stalled-only-past-the-threshold
  (false (heartbeat-stalled? 1000 1500 500) "exactly at the threshold")
  (true (heartbeat-stalled? 1000 1501 500) "one millisecond past")
  (false (heartbeat-stalled? 1000 1000 500))
  (false (heartbeat-stalled? 1000 1499 500)))

(define-test the-tick-is-a-tenth-of-the-smallest-threshold
  (is = 1 (supervisor-tick-ms '(5)) "at least 1")
  (is = 1 (supervisor-tick-ms '(10)))
  (is = 999 (supervisor-tick-ms '(9999)))
  (is = 1000 (supervisor-tick-ms '(10000)))
  (is = 1000 (supervisor-tick-ms '(20000)) "at most 1000")
  (is = 1000 (supervisor-tick-ms '()) "no worker")
  (is = 50 (supervisor-tick-ms '(900 500 7000)) "the smallest counts")
  (is = 1 (supervisor-tick-ms '(1))))

;;; supervision-step

(defun observation (&rest overrides)
  (append overrides
          (list :phase :live :thread-alive? t :reported? t :last-heartbeat-ms 0
                :stall-threshold-ms 1000 :cancel-requested-ms nil
                :restart-times '() :restart-due-ms 0)))

(defun step-for (observation now &rest keys)
  (apply #'supervision-step observation now
         (append keys (list :restart-max 3 :window-seconds 100 :cancel-wait-ms 5000
                            :jitter 0 :replacement-inhibited? nil))))

(define-test a-terminal-or-stopped-worker-is-left-alone
  (is equal '(:none) (step-for (observation :phase :terminal :thread-alive? nil) 10))
  (is equal '(:none) (step-for (observation :phase :stopped :thread-alive? nil) 10))
  (is equal '(:none) (step-for (observation :phase :terminal :thread-alive? t
                                            :cancel-requested-ms 0) 999999))
  (is equal '(:none) (step-for (observation :phase :stopped :restart-due-ms 0) 10)))

(define-test a-waiting-worker-starts-when-its-restart-is-due
  (is equal '(:none) (step-for (observation :phase :waiting :thread-alive? nil
                                            :restart-due-ms 5000) 4999))
  (is equal '(:start-generation) (step-for (observation :phase :waiting :thread-alive? nil
                                                        :restart-due-ms 5000) 5000))
  (is equal '(:start-generation) (step-for (observation :phase :waiting :thread-alive? nil
                                                        :restart-due-ms 5000) 9000)))

(define-test an-inhibited-replacement-is-a-stop
  (is equal '(:stop) (step-for (observation :phase :waiting :thread-alive? nil
                                            :restart-due-ms 5000) 5000
                               :replacement-inhibited? t))
  (is equal '(:stop) (step-for (observation :thread-alive? nil) 10
                               :replacement-inhibited? t))
  (is equal '(:none) (step-for (observation :phase :waiting :thread-alive? nil
                                            :restart-due-ms 5000) 4999
                               :replacement-inhibited? t)))

(define-test an-ended-generation-schedules-a-restart-after-the-backoff
  (is equal '(:schedule-restart 11000)
      (step-for (observation :thread-alive? nil) 10000))
  (is equal '(:schedule-restart 12000)
      (step-for (observation :thread-alive? nil :restart-times '(1)) 10000)
      "the second attempt")
  (is equal '(:schedule-restart 11999)
      (step-for (observation :thread-alive? nil) 10000 :jitter 0.9999999)
      "jitter just under 1")
  (is equal '(:schedule-restart 11500)
      (step-for (observation :thread-alive? nil) 10000 :jitter 1/2))
  (is equal '(:schedule-restart 14000)
      (step-for (observation :thread-alive? nil :restart-times '(1 2)) 10000)))

(define-test an-ended-generation-with-no-budget-is-terminal
  (is equal '(:terminal :restart-budget-exhausted)
      (step-for (observation :thread-alive? nil :restart-times '(1000 2000 3000)) 10000))
  (is equal '(:schedule-restart 109000)
      (step-for (observation :thread-alive? nil :restart-times '(1000 2000 3000)) 101000)
      "the oldest has left the window: two remain, the next attempt is the fourth")
  (is equal '(:terminal :restart-budget-exhausted)
      (step-for (observation :thread-alive? nil :restart-times '(1000 2000 3000)) 100999)
      "the oldest is a millisecond short of leaving"))

(define-test a-stall-cancelled-thread-is-terminal-once-the-wait-has-passed
  (let ((observation (observation :cancel-requested-ms 20000)))
    (is equal '(:none) (step-for observation 24999))
    (is equal '(:terminal :stall-outlasted-cancel-wait) (step-for observation 25000)
        "exactly the wait")
    (is equal '(:terminal :stall-outlasted-cancel-wait) (step-for observation 90000))))

(define-test a-live-thread-is-cancelled-when-its-heartbeat-is-stale
  (is equal '(:none) (step-for (observation) 1000) "exactly the threshold")
  (is equal '(:request-cancel) (step-for (observation) 1001))
  (is equal '(:none) (step-for (observation :last-heartbeat-ms 500) 1500))
  (is equal '(:request-cancel) (step-for (observation :last-heartbeat-ms 500) 1501))
  (is equal '(:none) (step-for (observation :reported? nil) 1000)
      "a worker that has not reported is watched from its start")
  (is equal '(:request-cancel) (step-for (observation :reported? nil) 1001)))

(define-test no-replacement-is-started-beside-a-live-thread
  (true (check-property
         "no replacement beside a live thread"
         (gen-tuple (gen-choice '(:live :waiting :terminal :stopped))
                    (gen-integer 0 20000)         ; heartbeat
                    (gen-choice '(nil 0 3000 9000 19000)) ; cancel requested
                    (gen-list (gen-integer 0 20000) 5)
                    (gen-integer 0 30000)         ; due
                    (gen-integer 0 40000)         ; now
                    (gen-choice '(t nil)))        ; inhibited
         (lambda (input)
           (destructuring-bind (phase heartbeat cancel times due now inhibited) input
             (let ((answer (supervision-step
                            (list :phase phase :thread-alive? t :reported? t
                                  :last-heartbeat-ms heartbeat :stall-threshold-ms 1000
                                  :cancel-requested-ms cancel :restart-times times
                                  :restart-due-ms due)
                            now :restart-max 3 :window-seconds 30 :cancel-wait-ms 4000
                            :jitter 0 :replacement-inhibited? inhibited)))
               ;; A waiting worker has no thread alive by construction.
               (or (eq phase :waiting)
                   (not (member (first answer) '(:start-generation :schedule-restart)))))))
         :cases 400)))

(define-test no-replacement-is-started-once-inhibited
  (true (check-property
         "no replacement when inhibited"
         (gen-tuple (gen-choice '(:live :waiting :terminal :stopped))
                    (gen-choice '(t nil))
                    (gen-choice '(nil 0 3000))
                    (gen-list (gen-integer 0 20000) 5)
                    (gen-integer 0 30000)
                    (gen-integer 0 40000))
         (lambda (input)
           (destructuring-bind (phase alive cancel times due now) input
             (let ((answer (supervision-step
                            (list :phase phase :thread-alive? alive :reported? t
                                  :last-heartbeat-ms 0 :stall-threshold-ms 1000
                                  :cancel-requested-ms cancel :restart-times times
                                  :restart-due-ms due)
                            now :restart-max 3 :window-seconds 30 :cancel-wait-ms 4000
                            :jitter 0 :replacement-inhibited? t)))
               (not (member (first answer) '(:start-generation :schedule-restart))))))
         :cases 400)))

(define-test a-terminal-or-stopped-observation-always-answers-none
  (true (check-property
         "terminal and stopped answer none"
         (gen-tuple (gen-choice '(:terminal :stopped))
                    (gen-choice '(t nil)) (gen-choice '(t nil))
                    (gen-integer 0 20000)
                    (gen-choice '(nil 0 3000))
                    (gen-list (gen-integer 0 20000) 5)
                    (gen-integer 0 30000) (gen-integer 0 40000)
                    (gen-choice '(t nil)))
         (lambda (input)
           (destructuring-bind (phase alive reported heartbeat cancel times due now inhibited)
               input
             (equal '(:none)
                    (supervision-step
                     (list :phase phase :thread-alive? alive :reported? reported
                           :last-heartbeat-ms heartbeat :stall-threshold-ms 1000
                           :cancel-requested-ms cancel :restart-times times
                           :restart-due-ms due)
                     now :restart-max 3 :window-seconds 30 :cancel-wait-ms 4000
                     :jitter 0 :replacement-inhibited? inhibited))))
         :cases 400)))

(define-test supervision-step-is-pure
  (let ((observation (observation :thread-alive? nil :restart-times '(5 6))))
    (is equal (step-for observation 777) (step-for observation 777))
    (is equal '(:none :live) (list (first (step-for (observation) 10)) :live))
    (is equal '(5 6) (getf observation :restart-times))))

;;; The behaviour test of the verification plan, on a fake clock.

(defun %simulate (&key restart-max window-ms lifetime-ms stall-threshold-ms cancel-wait-ms
                    (generations 200))
  "Drive SUPERVISION-STEP alone for one worker whose every generation ends
LIFETIME-MS after its start, or, when STALL-THRESHOLD-MS is given, stalls at
once and ends as the cancel wait runs out. Return :TERMINAL with the number of
restarts started, or :SURVIVED with it, after GENERATIONS generations."
  (let ((window-seconds (ceiling window-ms 1000)))
    (labels ((cycle (start restarts-started times n)
               (let* ((observation-time
                        (if stall-threshold-ms
                            (+ start stall-threshold-ms 1)
                            (+ start lifetime-ms)))
                      (stalled-at observation-time)
                      (ended (if stall-threshold-ms
                                 (+ stalled-at cancel-wait-ms)
                                 observation-time)))
                 (when stall-threshold-ms
                   ;; The stall is found, then the cancellation outlasts nothing.
                   (let ((answer (supervision-step
                                  (list :phase :live :thread-alive? t :reported? t
                                        :last-heartbeat-ms start
                                        :stall-threshold-ms stall-threshold-ms
                                        :cancel-requested-ms nil
                                        :restart-times times :restart-due-ms 0)
                                  stalled-at :restart-max restart-max
                                  :window-seconds window-seconds
                                  :cancel-wait-ms cancel-wait-ms :jitter 0.9999999
                                  :replacement-inhibited? nil)))
                     (unless (equal answer '(:request-cancel))
                       (return-from %simulate (list :unexpected answer)))))
                 (let ((answer (supervision-step
                                (list :phase :live :thread-alive? nil :reported? t
                                      :last-heartbeat-ms start
                                      :stall-threshold-ms (or stall-threshold-ms 1000)
                                      :cancel-requested-ms (and stall-threshold-ms stalled-at)
                                      :restart-times times :restart-due-ms 0)
                                ended :restart-max restart-max
                                :window-seconds window-seconds
                                :cancel-wait-ms (or cancel-wait-ms 1000) :jitter 0.9999999
                                :replacement-inhibited? nil)))
                   (cond ((eq (first answer) :terminal)
                          (list :terminal restarts-started))
                         ((>= n generations) (list :survived restarts-started))
                         (t (cycle (second answer) (1+ restarts-started)
                                   (cons (second answer) times) (1+ n))))))))
      (cycle 0 0 '() 1))))

(define-test a-worker-that-stalls-on-every-start-exhausts-the-smallest-window
  (dolist (case '((1 5000 1000) (2 5000 1000) (3 360000 10000) (5 360000 10000)
                  (5 1000 60000) (7 20000 1000) (10 3000 3000) (100 360000 60000)))
    (destructuring-bind (restart-max threshold-ms wait-ms) case
      (let* ((window-ms (* 1000 (1+ (* restart-max
                                       (+ (ceiling threshold-ms 1000)
                                          (ceiling wait-ms 1000)
                                          60)))))
             (result (%simulate :restart-max restart-max :window-ms window-ms
                                :stall-threshold-ms threshold-ms :cancel-wait-ms wait-ms)))
        (is equal (list :terminal restart-max) result
            "restart-max ~D threshold ~D wait ~D: ~S" restart-max threshold-ms wait-ms result)))))

(define-test the-same-restarts-spread-beyond-the-window-do-not-exhaust-it
  (dolist (case '((1 100000) (3 100000) (5 3600000) (10 700000)))
    (destructuring-bind (restart-max window-ms) case
      ;; Each generation lives long enough that restart-max failures span
      ;; more than the window; it is never exhausted.
      (let ((result (%simulate :restart-max restart-max :window-ms window-ms
                               :lifetime-ms (ceiling window-ms restart-max)
                               :generations (* 6 restart-max))))
        (is eq :survived (first result)
            "restart-max ~D window ~D: ~S" restart-max window-ms result))
      ;; And short lives, which fit the window, exhaust it.
      (let ((result (%simulate :restart-max restart-max :window-ms window-ms
                               :lifetime-ms 1000
                               :generations (* 6 restart-max))))
        (is equal (list :terminal restart-max) result
            "short lives, restart-max ~D window ~D: ~S" restart-max window-ms result)))))
