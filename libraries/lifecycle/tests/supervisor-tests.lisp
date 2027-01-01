(in-package #:konbini.lib.lifecycle.tests)

;;;; The supervisor (ADR 0007, "Workers and supervision"), with real threads
;;;; held at semaphores and a clock the test moves.

;;; Support

(defstruct (test-clock (:constructor make-test-clock ()))
  "A clock the test moves. Mutable on purpose; guarded by a mutex."
  (lock (sb-thread:make-mutex :name "test clock") :read-only t)
  (ms 0 :type integer))

(defun clock-ms (clock)
  (sb-thread:with-mutex ((test-clock-lock clock)) (test-clock-ms clock)))

(defun clock-set! (clock ms)
  (sb-thread:with-mutex ((test-clock-lock clock)) (setf (test-clock-ms clock) ms))
  (values))

(defun clock-function (clock)
  (lambda () (clock-ms clock)))

(defun real-ms ()
  (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun real-context (ms &key (stop-requested? (constantly nil)))
  (make-operation-context :deadline-ms (+ (real-ms) ms) :clock #'real-ms
                          :stop-requested? stop-requested?))

(defstruct (recorder (:constructor make-recorder ()))
  "A list that threads add to. Mutable on purpose; guarded by a mutex."
  (lock (sb-thread:make-mutex :name "recorder") :read-only t)
  (items '()))

(defun record! (recorder item)
  (sb-thread:with-mutex ((recorder-lock recorder))
    (setf (recorder-items recorder) (append (recorder-items recorder) (list item))))
  (values))

(defun recorded (recorder)
  (sb-thread:with-mutex ((recorder-lock recorder))
    (copy-list (recorder-items recorder))))

(defun wait-until (predicate &optional (seconds 10))
  "True once PREDICATE is, polling for at most SECONDS."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (serapeum:nlet poll ()
      (cond ((funcall predicate) t)
            ((> (get-internal-real-time) deadline) nil)
            (t (sleep 0.005) (poll))))))

(defun event-recorder-function (recorder)
  (lambda (event name critical?) (record! recorder (list event name critical?))))

(defun make-test-supervisor (declarations clock events
                             &key (restart-max 5) (window-seconds 3600) (cancel-wait-ms 5000)
                               (jitter 0) autonomous? on-event)
  (make-supervisor declarations :clock (clock-function clock) :restart-max restart-max
                                :restart-window-seconds window-seconds
                                :cancel-wait-ms cancel-wait-ms
                                :jitter (constantly jitter)
                                :on-event (or on-event (event-recorder-function events))
                                :autonomous? autonomous?))

(defun declare-worker (name body &key (critical? t) (stall-threshold-ms 1000))
  (make-worker-declaration :name name :critical? critical?
                           :stall-threshold-ms stall-threshold-ms :function body))

(defun observation-of (supervisor name)
  (find name (supervisor-observations supervisor) :key #'worker-observation-name
                                                  :test #'string=))

(defun await-dead (supervisor name)
  (wait-until (lambda () (not (worker-observation-thread-alive? (observation-of supervisor name))))))

(defun finish! (supervisor &rest gates)
  "Release GATES, drain and stop SUPERVISOR; every thread must end."
  (dolist (gate gates) (sb-thread:signal-semaphore gate 10))
  (drain-supervisor! supervisor)
  (is equal '() (stop-supervisor! supervisor (real-context 10000))
      "a worker thread outlived the test"))

(defun cooperative-body (&optional recorder (state :idle))
  "Report, then heartbeat every few milliseconds until cancelled."
  (lambda (context)
    (when recorder (record! recorder context))
    (worker-report! context state)
    (serapeum:nlet turn ()
      (unless (worker-cancelled? context)
        (worker-heartbeat! context)
        (sleep 0.005)
        (turn)))))

(defun silent-body (&optional recorder)
  "Report, then wait for cancellation without a heartbeat."
  (lambda (context)
    (when recorder (record! recorder context))
    (worker-report! context :idle)
    (serapeum:nlet turn ()
      (unless (worker-cancelled? context)
        (sleep 0.005)
        (turn)))))

(defun mute-body ()
  "Never report; wait for cancellation."
  (lambda (context)
    (serapeum:nlet turn ()
      (unless (worker-cancelled? context)
        (sleep 0.005)
        (turn)))))

(defun late-body (gate)
  "Wait for GATE, then report and wait for cancellation."
  (lambda (context)
    (sb-thread:wait-on-semaphore gate :timeout 10)
    (funcall (cooperative-body) context)))

(defun deaf-body (gate &optional recorder)
  "Report, then ignore cancellation until GATE is signalled."
  (lambda (context)
    (when recorder (record! recorder context))
    (worker-report! context :idle)
    (sb-thread:wait-on-semaphore gate :timeout 10)))

(defun failing-body (&optional recorder gate)
  "Report, wait for GATE if given, then signal an ERROR."
  (lambda (context)
    (when recorder (record! recorder context))
    (worker-report! context :idle)
    (when gate (sb-thread:wait-on-semaphore gate :timeout 10))
    (error 'simple-error :format-control "boom" :format-arguments '())))

(defun events-of (recorder) (recorded recorder))

;;; The initial-report rule

(define-test a-start-waits-for-the-initial-report-of-a-critical-worker
  ;; The package's first watched failure, the FL-SHB-SCH-01 pattern: a start
  ;; that returns before its readiness-critical worker's initial report.
  (let* ((gate (sb-thread:make-semaphore))
         (supervisor
           (make-supervisor
            (list (make-worker-declaration
                   :name "fetcher" :critical? t :stall-threshold-ms 1000
                   :function (lambda (context)
                               (sb-thread:wait-on-semaphore gate :timeout 10)
                               (worker-report! context :idle)
                               (sb-thread:wait-on-semaphore gate :timeout 10))))
            :clock (constantly 0) :restart-max 5 :restart-window-seconds 3600
            :cancel-wait-ms 10000 :jitter (constantly 0)
            :on-event (lambda (event name critical?) (declare (ignore event name critical?)))
            :autonomous? nil))
         (returned? nil)
         (starter (sb-thread:make-thread
                   (lambda ()
                     (start-supervisor! supervisor
                                        (make-operation-context :deadline-ms 1000
                                                                :clock (constantly 0)))
                     (setf returned? t)
                     :joined))))
    (sleep 0.3)
    (false returned? "the start returned before the worker's initial report")
    (sb-thread:signal-semaphore gate)
    (is eq :joined (sb-thread:join-thread starter :timeout 10 :default :timeout)
        "the start did not return after the report")
    (true returned?)
    (sb-thread:signal-semaphore gate)
    (is equal '() (stop-supervisor! supervisor
                                    (make-operation-context :deadline-ms 1000
                                                            :clock (constantly 0))))))

(define-test a-start-does-not-wait-for-a-noncritical-worker
  (let* ((clock (make-test-clock))
         (gate (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor
                      (list (declare-worker "quick" (cooperative-body))
                            (declare-worker "slow" (late-body gate) :critical? nil))
                      clock (make-recorder))))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (is eq :starting (worker-observation-state (observation-of supervisor "slow"))
               "the noncritical worker has not reported, and the start returned")
           (is eq :idle (worker-observation-state (observation-of supervisor "quick"))))
      (finish! supervisor gate))))

(define-test a-critical-worker-that-errors-before-its-report-fails-the-start
  (let* ((clock (make-test-clock))
         (supervisor (make-test-supervisor
                      (list (declare-worker "fine" (cooperative-body))
                            (declare-worker "doomed"
                                            (lambda (context)
                                              (declare (ignore context))
                                              (error 'simple-error :format-control "early"
                                                                   :format-arguments '())))
                            (declare-worker "later" (cooperative-body)))
                      clock (make-recorder))))
    (unwind-protect
         (is equal "doomed"
             (handler-case (progn (start-supervisor! supervisor (real-context 10000)) :returned)
               (worker-initial-report-failed (condition)
                 (worker-initial-report-failed-worker condition))))
      (finish! supervisor))))

(define-test a-critical-worker-that-returns-before-its-report-fails-the-start
  (let* ((clock (make-test-clock))
         (supervisor (make-test-supervisor
                      (list (declare-worker "quitter" (lambda (context) (declare (ignore context)) nil)))
                      clock (make-recorder))))
    (unwind-protect
         (fail (start-supervisor! supervisor (real-context 10000)) 'worker-initial-report-failed)
      (finish! supervisor))))

(define-test the-deadline-propagates-while-a-start-waits
  (let* ((clock (make-test-clock))
         (supervisor (make-test-supervisor
                      (list (declare-worker "mute" (mute-body) :stall-threshold-ms 100000))
                      clock (make-recorder))))
    (unwind-protect
         (fail (start-supervisor! supervisor (real-context 300)) 'operation-deadline-exceeded)
      (finish! supervisor))))

(define-test the-shutdown-request-propagates-while-a-start-waits
  (let* ((clock (make-test-clock))
         (supervisor (make-test-supervisor
                      (list (declare-worker "mute" (mute-body) :stall-threshold-ms 100000))
                      clock (make-recorder)))
         (checks 0))
    (unwind-protect
         (fail (start-supervisor!
                supervisor
                (real-context 10000 :stop-requested? (lambda () (> (incf checks) 3))))
               'operation-aborted)
      (finish! supervisor))))

(define-test a-second-start-is-an-invalid-transition
  (let* ((clock (make-test-clock))
         (supervisor (make-test-supervisor (list (declare-worker "w" (cooperative-body)))
                                           clock (make-recorder))))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (is eq :supervisor
               (handler-case (progn (start-supervisor! supervisor (real-context 10000)) nil)
                 (invalid-lifecycle-transition (condition)
                   (invalid-lifecycle-transition-machine condition)))))
      (finish! supervisor))))

(define-test the-supervisor-refuses-wrong-arguments
  (let ((clock (make-test-clock)))
    (fail (make-test-supervisor (list (declare-worker "w" (cooperative-body))
                                      (declare-worker "w" (cooperative-body)))
                                clock (make-recorder))
          'type-error)
    (fail (make-supervisor '() :clock 5 :restart-max 5 :restart-window-seconds 100
                               :cancel-wait-ms 1000 :jitter (constantly 0)
                               :on-event (lambda (a b c) (declare (ignore a b c))))
          'type-error)
    (fail (make-supervisor '(:not-a-declaration) :clock (clock-function clock) :restart-max 5
                                                 :restart-window-seconds 100
                                                 :cancel-wait-ms 1000 :jitter (constantly 0)
                                                 :on-event (lambda (a b c) (declare (ignore a b c))))
          'type-error)
    (fail (make-worker-declaration :name "" :critical? t :stall-threshold-ms 1
                                   :function #'identity)
          'type-error)
    (fail (make-worker-declaration :name "w" :critical? t :stall-threshold-ms 0
                                   :function #'identity)
          'type-error)))

(define-test a-tick-before-the-start-does-nothing
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (supervisor (make-test-supervisor (list (declare-worker "w" (cooperative-body)))
                                           clock events)))
    (supervisor-tick! supervisor)
    (drain-supervisor! supervisor)
    (drain-supervisor! supervisor)
    (is equal '() (events-of events))
    (is equal '() (stop-supervisor! supervisor (real-context 1000)))
    (let ((observation (observation-of supervisor "w")))
      (is = 0 (worker-observation-generation observation))
      (is eq :starting (worker-observation-state observation)))))

;;; Failure, backoff and restart

(define-test an-error-ends-the-generation-and-the-next-tick-schedules-the-restart
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (contexts (make-recorder))
         (good (cooperative-body contexts))
         (supervisor (make-test-supervisor
                      (list (declare-worker
                             "w" (lambda (context)
                                   (if (= 1 (worker-context-generation context))
                                       (funcall (failing-body contexts) context)
                                       (funcall good context)))))
                      clock events)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (true (await-dead supervisor "w"))
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "w" t)) (events-of events))
           (let ((observation (observation-of supervisor "w")))
             (is eq :failed (worker-observation-state observation))
             (is eq :error (worker-observation-reason observation))
             (is = 1 (worker-observation-generation observation))
             (is = 0 (worker-observation-restarts observation)))
           (clock-set! clock 999)
           (supervisor-tick! supervisor)
           (is = 1 (worker-observation-generation (observation-of supervisor "w"))
               "no generation starts before the backoff is due")
           (is = 1 (length (recorded contexts)))
           (clock-set! clock 1000)
           (supervisor-tick! supervisor)
           (let ((observation (observation-of supervisor "w")))
             (is = 2 (worker-observation-generation observation))
             (is = 1 (worker-observation-restarts observation)))
           (true (wait-until (lambda () (= 2 (length (recorded contexts))))))
           (is equal '((:worker-failure "w" t)) (events-of events)
               "a restart is not an event")
           (destructuring-bind (old new) (recorded contexts)
             (is = 1 (worker-context-generation old))
             (is = 2 (worker-context-generation new))
             (false (eq old new))
             (drain-supervisor! supervisor)
             (true (worker-cancelled? new))
             (false (worker-cancelled? old) "the restart and the drain left the old cell alone")))
      (finish! supervisor))))

(define-test a-body-that-returns-without-cancellation-is-a-failure
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (supervisor (make-test-supervisor
                      (list (declare-worker "w" (lambda (context)
                                                  (worker-report! context :idle))))
                      clock events)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (true (await-dead supervisor "w"))
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "w" t)) (events-of events))
           (is eq :exited (worker-observation-reason (observation-of supervisor "w")))
           (is eq :failed (worker-observation-state (observation-of supervisor "w"))))
      (finish! supervisor))))

(define-test the-restart-budget-ends-in-a-terminal-condition-for-good
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (contexts (make-recorder))
         (supervisor (make-test-supervisor (list (declare-worker "w" (failing-body contexts)))
                                           clock events :restart-max 2)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (dotimes (cycle 2)
             (true (await-dead supervisor "w"))
             (supervisor-tick! supervisor)
             (clock-set! clock (* 5000 (1+ cycle)))
             (supervisor-tick! supervisor))
           (is = 3 (worker-observation-generation (observation-of supervisor "w")))
           (true (await-dead supervisor "w"))
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "w" t) (:worker-failure "w" t) (:worker-failure "w" t)
                       (:worker-terminal "w" t))
               (events-of events))
           (let ((observation (observation-of supervisor "w")))
             (is eq :terminal (worker-observation-state observation))
             (is eq :restart-budget-exhausted (worker-observation-reason observation)))
           (dotimes (n 6)
             (clock-set! clock (* 10000000 (+ 2 n)))
             (supervisor-tick! supervisor))
           (is = 3 (worker-observation-generation (observation-of supervisor "w")))
           (is = 3 (length (recorded contexts)) "nothing started again")
           (is = 4 (length (events-of events)) "and nothing was reported again"))
      (finish! supervisor))))

(define-test the-same-restarts-spread-beyond-the-window-do-not-exhaust-the-budget
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (supervisor (make-test-supervisor (list (declare-worker "w" (failing-body)))
                                           clock events :restart-max 2 :window-seconds 100)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (dotimes (cycle 6)
             (true (await-dead supervisor "w"))
             (supervisor-tick! supervisor)
             (clock-set! clock (+ (clock-ms clock) 200000))
             (supervisor-tick! supervisor))
           (is = 7 (worker-observation-generation (observation-of supervisor "w")))
           (is equal '() (remove :worker-failure (events-of events) :key #'first)
               "failures only: never a terminal condition"))
      (finish! supervisor))))

;;; The reason of a cancellation

(define-test the-first-reason-of-a-cancellation-stands
  ;; ADR 0007, "Drain and leased work": a worker releases its lease at a drain and not after a stall, so
  ;; one that was cancelled for a stall and is then drained must be able to tell. Beside it stands a
  ;; worker that a drain alone has cancelled, whose reason a second drain does not change.
  ;; WATCHED: the last reason stored in the place of the first; :DRAIN given by both callers
  (let* ((clock (make-test-clock))
         (stalled (make-recorder))
         (drained (make-recorder))
         (gate (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor
                      (list (declare-worker "s" (deaf-body gate stalled))
                            (declare-worker "d" (cooperative-body drained)))
                      clock (make-recorder) :cancel-wait-ms 5000)))
    (flet ((reasons ()
             (mapcar (lambda (recorder) (worker-cancellation (first (recorded recorder))))
                     (list stalled drained))))
      (unwind-protect
           (progn
             (start-supervisor! supervisor (real-context 10000))
             (is equal '(nil nil) (reasons))
             (false (worker-cancelled? (first (recorded stalled))))
             (clock-set! clock 1001)
             ;; the cooperative worker's next heartbeat is at the new time
             (true (wait-until (lambda ()
                                 (eq :idle (worker-observation-state
                                            (observation-of supervisor "d"))))))
             (supervisor-tick! supervisor)
             (is equal '(:stall nil) (reasons))
             (drain-supervisor! supervisor)
             (is equal '(:stall :drain) (reasons))
             (drain-supervisor! supervisor)
             (is equal '(:stall :drain) (reasons))
             ;; a boolean still, whatever the reason
             (is eq t (worker-cancelled? (first (recorded stalled))))
             (is eq t (worker-cancelled? (first (recorded drained)))))
        (sb-thread:signal-semaphore gate 1000)
        (finish! supervisor)))))

;;; Stalls

(define-test a-silent-worker-is-cancelled-and-restarted-once-its-heartbeat-is-stale
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (contexts (make-recorder))
         (supervisor (make-test-supervisor
                      (list (declare-worker "s" (silent-body contexts)))
                      clock events)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (clock-set! clock 1000)
           (supervisor-tick! supervisor)
           (is equal '() (events-of events) "exactly at the threshold it is not stalled")
           (is eq :idle (worker-observation-state (observation-of supervisor "s")))
           (clock-set! clock 1001)
           (is eq :stalled (worker-observation-state (observation-of supervisor "s")))
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "s" t)) (events-of events))
           (true (wait-until (lambda () (worker-cancelled? (first (recorded contexts))))))
           (true (await-dead supervisor "s"))
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "s" t)) (events-of events) "one failure for a stall")
           (let ((observation (observation-of supervisor "s")))
             (is eq :failed (worker-observation-state observation))
             (is eq :stalled (worker-observation-reason observation)))
           (clock-set! clock 2001)
           (supervisor-tick! supervisor)
           (let ((observation (observation-of supervisor "s")))
             (is = 2 (worker-observation-generation observation))
             (is = 1 (worker-observation-restarts observation))))
      (finish! supervisor))))

(define-test a-stalled-thread-that-outlasts-the-cancel-wait-is-terminal-and-never-replaced
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (contexts (make-recorder))
         (gate (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor
                      (list (declare-worker "s" (deaf-body gate contexts)))
                      clock events :cancel-wait-ms 5000)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (clock-set! clock 1001)
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "s" t)) (events-of events))
           (true (worker-cancelled? (first (recorded contexts))))
           (clock-set! clock (+ 1001 4999))
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "s" t)) (events-of events) "still within the wait")
           (clock-set! clock (+ 1001 5000))
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "s" t) (:worker-terminal "s" t)) (events-of events))
           (let ((observation (observation-of supervisor "s")))
             (is eq :terminal (worker-observation-state observation))
             (is eq :stall-outlasted-cancel-wait (worker-observation-reason observation))
             (true (worker-observation-thread-alive? observation)))
           (dotimes (n 3)
             (clock-set! clock (* 1000000 (1+ n)))
             (supervisor-tick! supervisor))
           (is = 2 (length (events-of events)) "the terminal condition is reported once")
           (sb-thread:signal-semaphore gate)
           (true (await-dead supervisor "s"))
           (clock-set! clock 99000000)
           (supervisor-tick! supervisor)
           (supervisor-tick! supervisor)
           (is = 2 (length (events-of events)))
           (is = 1 (length (recorded contexts)) "no replacement, even after the thread ended")
           (is eq :terminal (worker-observation-state (observation-of supervisor "s"))))
      (finish! supervisor gate))))

(define-test a-noncritical-terminal-condition-is-reported-as-noncritical
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (gate (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor
                      (list (declare-worker "n" (deaf-body gate) :critical? nil))
                      clock events :cancel-wait-ms 1000)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (clock-set! clock 1001)
           (supervisor-tick! supervisor)
           (clock-set! clock 2001)
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "n" nil) (:worker-terminal "n" nil)) (events-of events))
           (let ((health (supervisor-health supervisor)))
             (true (health-ready? health))
             (true (health-degraded? health))
             (is equal '(:noncritical-worker-unhealthy) (health-reasons health))))
      (finish! supervisor gate))))

(define-test an-idle-worker-that-keeps-its-heartbeat-is-never-stalled
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (supervisor (make-test-supervisor
                      (list (declare-worker "idle" (cooperative-body)))
                      clock events)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (dotimes (n 40)
             (clock-set! clock (* 900 (1+ n)))
             (true (wait-until (lambda ()
                                 (eql 0 (worker-observation-heartbeat-age-ms
                                         (observation-of supervisor "idle"))))))
             (supervisor-tick! supervisor))
           (is equal '() (events-of events))
           (let ((observation (observation-of supervisor "idle")))
             (is eq :idle (worker-observation-state observation))
             (is eq nil (worker-observation-progress-age-ms observation)
                 "it never made progress, and was never stalled")
             (is = 1 (worker-observation-generation observation))))
      (finish! supervisor))))

(define-test progress-and-heartbeat-ages-are-told-apart
  (let* ((clock (make-test-clock))
         (progress-gate (sb-thread:make-semaphore))
         (heartbeat-gate (sb-thread:make-semaphore))
         (done (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor
                      (list (declare-worker
                             "p" (lambda (context)
                                   (worker-report! context :running)
                                   (sb-thread:wait-on-semaphore progress-gate :timeout 10)
                                   (worker-progress! context)
                                   (sb-thread:wait-on-semaphore heartbeat-gate :timeout 10)
                                   (worker-heartbeat! context)
                                   (sb-thread:wait-on-semaphore done :timeout 10))
                             :stall-threshold-ms 100000))
                      clock (make-recorder))))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (clock-set! clock 300)
           (let ((observation (observation-of supervisor "p")))
             (is eq :running (worker-observation-state observation))
             (is = 300 (worker-observation-heartbeat-age-ms observation) "the report is a heartbeat")
             (is eq nil (worker-observation-progress-age-ms observation)))
           (sb-thread:signal-semaphore progress-gate)
           (true (wait-until (lambda ()
                               (eql 300 (worker-observation-progress-age-ms
                                         (observation-of supervisor "p")))
                               ;; progress at 300 means age 0 now
                               (eql 0 (worker-observation-progress-age-ms
                                       (observation-of supervisor "p"))))))
           (is = 0 (worker-observation-heartbeat-age-ms (observation-of supervisor "p"))
               "progress is also a heartbeat")
           (clock-set! clock 550)
           (is = 250 (worker-observation-progress-age-ms (observation-of supervisor "p")))
           (is = 250 (worker-observation-heartbeat-age-ms (observation-of supervisor "p")))
           (sb-thread:signal-semaphore heartbeat-gate)
           (true (wait-until (lambda ()
                               (eql 0 (worker-observation-heartbeat-age-ms
                                       (observation-of supervisor "p"))))))
           (is = 250 (worker-observation-progress-age-ms (observation-of supervisor "p"))
               "a heartbeat is not progress"))
      (finish! supervisor progress-gate heartbeat-gate done))))

;;; Observations and health

(define-test observations-and-health-follow-a-critical-and-a-noncritical-worker
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (crit-gate (sb-thread:make-semaphore))
         (non-gate (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor
                      (list (declare-worker "c" (failing-body nil crit-gate)
                                            :stall-threshold-ms 100000)
                            (declare-worker "n" (failing-body nil non-gate) :critical? nil
                                                :stall-threshold-ms 100000))
                      clock events :restart-max 1)))
    (unwind-protect
         (progn
           ;; Before the start.
           (let ((observations (supervisor-observations supervisor))
                 (health (supervisor-health supervisor)))
             (is equal '("c" "n") (mapcar #'worker-observation-name observations))
             (is equal '(t nil) (mapcar #'worker-observation-critical? observations))
             (is equal '(:starting :starting) (mapcar #'worker-observation-state observations))
             (is equal '(0 0) (mapcar #'worker-observation-generation observations))
             (is equal '(nil nil) (mapcar #'worker-observation-thread-alive? observations))
             (false (health-ready? health))
             (true (health-degraded? health))
             (is equal '(:critical-worker-unhealthy :noncritical-worker-unhealthy)
                 (health-reasons health)))
           (start-supervisor! supervisor (real-context 10000))
           (true (wait-until (lambda ()
                               (eq :idle (worker-observation-state (observation-of supervisor "n"))))))
           (let ((health (supervisor-health supervisor)))
             (true (health-ready? health))
             (false (health-degraded? health))
             (is equal '() (health-reasons health)))
           ;; The noncritical worker fails: degraded, still ready.
           (sb-thread:signal-semaphore non-gate)
           (true (await-dead supervisor "n"))
           (supervisor-tick! supervisor)
           (let ((health (supervisor-health supervisor)))
             (true (health-ready? health))
             (true (health-degraded? health))
             (is equal '(:noncritical-worker-unhealthy) (health-reasons health)))
           ;; The critical worker fails: not ready.
           (sb-thread:signal-semaphore crit-gate)
           (true (await-dead supervisor "c"))
           (supervisor-tick! supervisor)
           (let ((health (supervisor-health supervisor)))
             (false (health-ready? health))
             (is equal '(:critical-worker-unhealthy :noncritical-worker-unhealthy)
                 (health-reasons health)))
           (is eq :failed (worker-observation-state (observation-of supervisor "c")))
           ;; Both restart, fail again, and run out of budget: terminal.
           (clock-set! clock 5000)
           (supervisor-tick! supervisor)
           (true (await-dead supervisor "c"))
           (true (await-dead supervisor "n"))
           (supervisor-tick! supervisor)
           (is equal '(:terminal :terminal)
               (mapcar #'worker-observation-state (supervisor-observations supervisor)))
           (is equal '(:restart-budget-exhausted :restart-budget-exhausted)
               (mapcar #'worker-observation-reason (supervisor-observations supervisor)))
           (is equal '((:worker-failure "n" nil) (:worker-failure "c" t))
               (subseq (events-of events) 0 2) "in the order they happened"))
      (finish! supervisor crit-gate non-gate))))

(define-test a-running-state-is-reported-as-reported
  (let* ((clock (make-test-clock))
         (supervisor (make-test-supervisor
                      (list (declare-worker "r" (cooperative-body nil :running)))
                      clock (make-recorder))))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (is eq :running (worker-observation-state (observation-of supervisor "r")))
           (true (health-ready? (supervisor-health supervisor))))
      (finish! supervisor))))

;;; Drain and stop

(define-test the-events-of-one-tick-come-in-declaration-order
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (supervisor (make-test-supervisor
                      (list (declare-worker "first" (failing-body))
                            (declare-worker "second" (failing-body) :critical? nil)
                            (declare-worker "third" (failing-body)))
                      clock events)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (dolist (name '("first" "second" "third"))
             (true (await-dead supervisor name)))
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "first" t) (:worker-failure "second" nil)
                       (:worker-failure "third" t))
               (events-of events)))
      (finish! supervisor))))

(define-test a-drain-cancels-every-live-generation-and-reports-nothing
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (contexts (make-recorder))
         (supervisor (make-test-supervisor
                      (list (declare-worker "a" (cooperative-body contexts))
                            (declare-worker "b" (cooperative-body contexts)))
                      clock events)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (is = 2 (length (recorded contexts)))
           (drain-supervisor! supervisor)
           (true (every #'worker-cancelled? (recorded contexts)))
           (true (await-dead supervisor "a"))
           (true (await-dead supervisor "b"))
           (clock-set! clock 100000)
           (supervisor-tick! supervisor)
           (is equal '() (events-of events))
           (is equal '(:stopped :stopped)
               (mapcar #'worker-observation-state (supervisor-observations supervisor)))
           (drain-supervisor! supervisor))
      (finish! supervisor))))

(define-test a-pending-restart-never-starts-after-a-drain
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (contexts (make-recorder))
         (supervisor (make-test-supervisor (list (declare-worker "w" (failing-body contexts)))
                                           clock events)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (true (await-dead supervisor "w"))
           (supervisor-tick! supervisor)
           (is = 1 (length (events-of events)))
           (drain-supervisor! supervisor)
           (clock-set! clock 100000)
           (supervisor-tick! supervisor)
           (supervisor-tick! supervisor)
           (is = 1 (length (recorded contexts)) "no replacement after the drain")
           (is = 1 (worker-observation-generation (observation-of supervisor "w")))
           (is eq :stopped (worker-observation-state (observation-of supervisor "w")))
           (is = 1 (length (events-of events))))
      (finish! supervisor))))

(define-test a-generation-that-fails-after-a-drain-is-stopped-not-failed
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (gate (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor (list (declare-worker "w" (failing-body nil gate)))
                                           clock events)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (drain-supervisor! supervisor)
           (sb-thread:signal-semaphore gate)
           (true (await-dead supervisor "w"))
           (supervisor-tick! supervisor)
           (is equal '() (events-of events))
           (is eq :stopped (worker-observation-state (observation-of supervisor "w"))))
      (finish! supervisor gate))))

(define-test a-stop-returns-nothing-when-every-thread-ends-in-time
  (let* ((clock (make-test-clock))
         (supervisor (make-test-supervisor
                      (list (declare-worker "a" (cooperative-body))
                            (declare-worker "b" (cooperative-body)))
                      clock (make-recorder))))
    (start-supervisor! supervisor (real-context 10000))
    (is equal '() (stop-supervisor! supervisor (real-context 10000)))
    (is equal '() (stop-supervisor! supervisor (real-context 10000)) "more than once")))

(define-test a-stop-names-the-workers-still-alive-at-the-deadline-and-touches-nothing
  (let* ((clock (make-test-clock))
         (gate (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor
                      (list (declare-worker "polite" (cooperative-body))
                            (declare-worker "stubborn" (deaf-body gate))
                            (declare-worker "also-stubborn" (deaf-body gate)))
                      clock (make-recorder))))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (is equal '("stubborn" "also-stubborn")
               (stop-supervisor! supervisor (real-context 300)))
           (true (worker-observation-thread-alive? (observation-of supervisor "stubborn"))
                 "nothing was interrupted or destroyed")
           (sb-thread:signal-semaphore gate 2)
           (true (await-dead supervisor "stubborn"))
           (true (await-dead supervisor "also-stubborn"))
           (is equal '() (stop-supervisor! supervisor (real-context 10000))))
      (finish! supervisor gate))))

(define-test a-stop-does-not-look-at-the-shutdown-request
  (let* ((clock (make-test-clock))
         (supervisor (make-test-supervisor (list (declare-worker "a" (cooperative-body)))
                                           clock (make-recorder))))
    (start-supervisor! supervisor (real-context 10000))
    (is equal '() (stop-supervisor! supervisor
                                    (real-context 10000 :stop-requested? (constantly t))))))

(define-test a-stop-before-a-start-is-safe
  (let* ((clock (make-test-clock))
         (supervisor (make-test-supervisor (list (declare-worker "a" (cooperative-body)))
                                           clock (make-recorder))))
    (is equal '() (stop-supervisor! supervisor (real-context 1000)))
    (is equal '() (stop-supervisor! supervisor (real-context 1000)))))

(define-test a-start-after-a-drain-starts-nothing
  (let* ((clock (make-test-clock))
         (contexts (make-recorder))
         (supervisor (make-test-supervisor
                      (list (declare-worker "a" (cooperative-body contexts)))
                      clock (make-recorder))))
    (drain-supervisor! supervisor)
    (start-supervisor! supervisor (real-context 1000))
    (sleep 0.1)
    (is equal '() (recorded contexts))
    (is equal '() (stop-supervisor! supervisor (real-context 1000)))))

;;; Locking and concurrency

(define-test an-event-handler-runs-outside-the-lock
  (let* ((clock (make-test-clock))
         (seen '())
         (supervisor nil))
    (setf supervisor
          (make-test-supervisor
           (list (declare-worker "w" (failing-body)))
           clock nil
           :on-event (lambda (event name critical?)
                       (declare (ignore event name critical?))
                       (push (supervisor-health supervisor) seen)
                       (push (supervisor-observations supervisor) seen))))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (true (await-dead supervisor "w"))
           (supervisor-tick! supervisor)
           (is = 2 (length seen) "the handler could read the supervisor back"))
      (finish! supervisor))))

(define-test two-ticking-threads-report-each-event-once
  (dotimes (round 200)
    (let* ((clock (make-test-clock))
           (events (make-recorder))
           (barrier (sb-thread:make-semaphore))
           (supervisor (make-test-supervisor (list (declare-worker "w" (failing-body)))
                                             clock events)))
      (start-supervisor! supervisor (real-context 10000))
      (unless (await-dead supervisor "w")
        (fail-test-round round))
      (let ((tickers (loop-free-tickers supervisor barrier)))
        (sb-thread:signal-semaphore barrier 2)
        (dolist (ticker tickers)
          (is eq :ticked (sb-thread:join-thread ticker :timeout 10 :default :timeout))))
      (is equal '((:worker-failure "w" t)) (events-of events)
          "round ~D: the event was not reported exactly once" round)
      (finish! supervisor))))

(defun fail-test-round (round)
  (is eq :dead :alive "round ~D: the worker did not end" round))

(defun loop-free-tickers (supervisor barrier)
  (list (sb-thread:make-thread
         (lambda ()
           (sb-thread:wait-on-semaphore barrier :timeout 10)
           (supervisor-tick! supervisor)
           :ticked)
         :name "test ticker 1")
        (sb-thread:make-thread
         (lambda ()
           (sb-thread:wait-on-semaphore barrier :timeout 10)
           (supervisor-tick! supervisor)
           :ticked)
         :name "test ticker 2")))

;;; The boundary handles ERROR only. TEST-SERIOUS-CONDITION is defined in
;;; ledger-tests.lisp, which this system loads first.

(define-test the-boundary-lets-a-non-error-serious-condition-through
  (let* ((generation (konbini.lib.lifecycle::%make-generation
                      :name "w" :number 1 :clock (constantly 0)
                      :wakeup (sb-thread:make-semaphore)))
         (reached? nil))
    (handler-case
        (konbini.lib.lifecycle::%run-worker-body!
         generation (lambda (context)
                      (declare (ignore context))
                      (error 'test-serious-condition)))
      (test-serious-condition () (setf reached? t)))
    (true reached? "the condition did not reach the test's handler")
    (true (konbini.lib.lifecycle::%generation-ended generation)
          "the end was recorded though the body unwound")))

(define-test the-boundary-handles-an-error-and-records-the-end
  (let ((generation (konbini.lib.lifecycle::%make-generation
                     :name "w" :number 1 :clock (constantly 0)
                     :wakeup (sb-thread:make-semaphore))))
    (konbini.lib.lifecycle::%run-worker-body!
     generation (lambda (context)
                  (declare (ignore context))
                  (error 'simple-error :format-control "x" :format-arguments '())))
    (is eq :error (konbini.lib.lifecycle::%generation-ended generation))))

;;; Autonomous mode, on real time

(define-test an-autonomous-supervisor-restarts-an-ended-generation-and-stops-its-ticker
  (let* ((threads-before (sb-thread:list-all-threads))
         (events (make-recorder))
         (good (cooperative-body))
         (supervisor
           (make-supervisor
            (list (declare-worker "auto" (lambda (context)
                                           (if (= 1 (worker-context-generation context))
                                               (funcall (failing-body) context)
                                               (funcall good context)))
                                  :stall-threshold-ms 500))
            :clock #'real-ms :restart-max 5 :restart-window-seconds 3600
            :cancel-wait-ms 5000 :jitter (constantly 0)
            :on-event (event-recorder-function events) :autonomous? t)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (true (wait-until (lambda ()
                               (<= 2 (worker-observation-generation
                                      (observation-of supervisor "auto")))))
                 "the ticking thread did not restart the worker")
           (is eq :worker-failure (first (first (events-of events)))))
      (finish! supervisor))
    (true (wait-until (lambda ()
                        (null (set-difference (sb-thread:list-all-threads) threads-before))))
          "a thread of the test outlived it")))

;;; After the review of 2026-12-22

(define-test a-worker-slow-to-heed-a-drain-is-not-watched-and-reports-nothing
  ;; An ordinary slow drain is not a stall: no failure, no terminal condition.
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (gate (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor (list (declare-worker "w" (deaf-body gate)))
                                           clock events)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (drain-supervisor! supervisor)
           (clock-set! clock 100000)
           (supervisor-tick! supervisor)
           (clock-set! clock 200000)
           (supervisor-tick! supervisor)
           (supervisor-tick! supervisor)
           (is equal '() (events-of events))
           (true (worker-observation-thread-alive? (observation-of supervisor "w"))))
      (finish! supervisor gate))))

(define-test the-restart-budget-is-one-for-each-worker
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (gate (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor
                      (list (declare-worker "a" (failing-body))
                            (declare-worker "b" (failing-body nil gate)))
                      clock events :restart-max 1)))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           ;; a uses its one restart and reaches its terminal condition
           (true (await-dead supervisor "a"))
           (supervisor-tick! supervisor)
           (clock-set! clock 10000)
           (supervisor-tick! supervisor)
           (true (wait-until (lambda () (= 2 (worker-observation-generation
                                              (observation-of supervisor "a"))))))
           (true (await-dead supervisor "a"))
           (supervisor-tick! supervisor)
           (is eq :terminal (worker-observation-state (observation-of supervisor "a")))
           ;; b has its own budget: its first failure is restarted
           (sb-thread:signal-semaphore gate)
           (true (await-dead supervisor "b"))
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure "b" t))
               (remove "a" (events-of events) :key #'second :test #'string=))
           (clock-set! clock 20000)
           (supervisor-tick! supervisor)
           (true (wait-until (lambda () (= 2 (worker-observation-generation
                                              (observation-of supervisor "b")))))))
      (finish! supervisor gate))))

;;; The reason an event carries (Phase 3, CD-25)

(defun reason-recorder-function (recorder)
  (lambda (event name critical?)
    (declare (ignore name critical?))
    (record! recorder (list event *worker-event-reason*))))

(define-test a-failure-and-a-terminal-condition-carry-their-reasons
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (supervisor (make-test-supervisor
                      (list (declare-worker "a" (failing-body) :critical? nil))
                      clock events :restart-max 1
                      :on-event (reason-recorder-function events))))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (true (await-dead supervisor "a"))
           (supervisor-tick! supervisor)
           (clock-set! clock 10000)
           (supervisor-tick! supervisor)
           (true (wait-until (lambda () (= 2 (worker-observation-generation
                                              (observation-of supervisor "a"))))))
           (true (await-dead supervisor "a"))
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure :error)
                       (:worker-failure :error)
                       (:worker-terminal :restart-budget-exhausted))
               (recorded events))
           (is eq nil *worker-event-reason*))
      (finish! supervisor))))

(define-test a-stall-and-its-outlasted-cancel-carry-their-reasons
  (let* ((clock (make-test-clock))
         (events (make-recorder))
         (gate (sb-thread:make-semaphore))
         (supervisor (make-test-supervisor
                      (list (declare-worker "a" (deaf-body gate) :critical? nil))
                      clock events :cancel-wait-ms 5000
                      :on-event (reason-recorder-function events))))
    (unwind-protect
         (progn
           (start-supervisor! supervisor (real-context 10000))
           (true (wait-until (lambda () (eq :idle (worker-observation-state
                                                   (observation-of supervisor "a"))))))
           (clock-set! clock 2000)
           (supervisor-tick! supervisor)
           (clock-set! clock 8000)
           (supervisor-tick! supervisor)
           (is equal '((:worker-failure :stalled)
                       (:worker-terminal :stall-outlasted-cancel-wait))
               (recorded events)))
      (finish! supervisor gate))))
