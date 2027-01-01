(in-package #:konbini.service.koseki.tests)

;;;; The maintenance worker in a started service. Its clocks, its gate and its log are arguments of the
;;;; service, and a test waits for a state (AWAIT!), never for a time. The helpers are prefixed
;;;; WORKER-.

(defun worker-completions (recorder)
  "How many runs have ended, by the events that RECORDER has."
  (count "maintenance_completed" (recorded-events recorder) :key #'event-code :test #'string=))

(defun worker-call-counting-heartbeats (function)
  "Call FUNCTION with a function of no arguments: how many heartbeats every worker has made since."
  (let ((heartbeats 0))
    (sb-int:encapsulate 'konbini.lib.lifecycle:worker-heartbeat! 'worker-counted
                        (lambda (heartbeat context)
                          (incf heartbeats)
                          (funcall heartbeat context)))
    (unwind-protect (funcall function (lambda () heartbeats))
      (sb-int:unencapsulate 'konbini.lib.lifecycle:worker-heartbeat! 'worker-counted))))

(define-test nothing-runs-before-the-gate-opens-and-one-run-does-after
  ;; ADR 0014 AC 54, "once when Koseki starts"; the gate is the application's.
  ;; WATCHED: the gate read once
  (with-database (path)
    (let* ((recorder (make-log-recorder))
           (open? nil)
           (asked 0)
           (service (service-of (slice-for path)
                                :log-event (recorder-function recorder)
                                :claims-open? (lambda () (incf asked) open?))))
      (worker-call-counting-heartbeats
       (lambda (heartbeats)
         (with-started-service (started ledger service)
           ;; each look is a heartbeat and then the question: at a third heartbeat without one,
           ;; the worker does not ask
           (await! "a question or a third heartbeat"
                   (lambda () (or (plusp asked) (< 2 (funcall heartbeats)))))
           (true (plusp asked) "the worker never asked for the gate")
           (is = 0 (worker-completions recorder))
           (setf open? t)
           (when (plusp asked)
             (true (await-or-nil! (lambda () (plusp (worker-completions recorder))))
                   "no run ended after the gate opened")))))
      (is = 1 (worker-completions recorder)))))

(define-test a-stopped-service-has-no-worker-left-and-its-connection-is-closed
  ;; ADR 0007, SVC-09 and SVC-16. WATCHED: the connection not closed. That a wait is
  ;; cut is for A-DRAIN-IN-A-WAIT-IS-SEEN-AT-THE-NEXT-SLICE, whose waits are its own
  (with-database (path)
    ;; the first lock of the path stays open
    (with-started-service (service ledger path))
    (let ((descriptors (open-descriptors)))
      (with-started-service (service ledger path)
        ;; two of the pool, the probe and the worker's own, with the log and its index
        (true (< descriptors (open-descriptors))))
      (is = descriptors (open-descriptors)))))

(define-test a-worker-that-does-not-end-keeps-its-handle
  ;; ADR 0007: no connection is closed beneath a live worker. The worker is held at its heartbeat, so
  ;; nothing here is a matter of time. WATCHED: the refusal left out of the release
  (with-database (path)
    (let ((service (service-at path))
          (ledger (make-handle-ledger))
          (go-on (sb-thread:make-semaphore)))
      (sb-int:encapsulate 'konbini.lib.lifecycle:worker-heartbeat! 'worker-held
                          (lambda (heartbeat context)
                            (sb-thread:wait-on-semaphore go-on)
                            (funcall heartbeat context)))
      (unwind-protect
           (progn
             (start! service (open-context) ledger)
             (release-handles! ledger)
             (is equal '(:worker) (ledger-held-kinds ledger)))
        (sb-int:unencapsulate 'konbini.lib.lifecycle:worker-heartbeat! 'worker-held)
        (sb-thread:signal-semaphore go-on 1000)
        (stop-and-release! service ledger))
      (is equal '() (ledger-held-kinds ledger)))))

(define-test the-supervisor-is-of-one-worker-that-is-not-critical
  (is equal '(300) (koseki-stall-thresholds-seconds))
  (with-path (path)
    (is equal '(("maintenance" nil))
        (mapcar (lambda (observation)
                  (list (konbini.lib.lifecycle:worker-observation-name observation)
                        (konbini.lib.lifecycle:worker-observation-critical? observation)))
                (konbini.lib.lifecycle:supervisor-observations
                 (make-maintenance-supervisor (service-at path)))))))

;;; A worker whose time is the test's

(defstruct (worker-world (:copier nil))
  "What a test of the worker holds: the SERVICE, a CONNECTION of the test's own, the RECORDER of the
log, the monotonic clock NOW and the gate OPEN?, which the test sets, the NAPS of the worker in
milliseconds, the latest first, and its HEARTBEATS and FAILURES so far."
  service connection path recorder
  (now 0) (open? t) (naps '()) (heartbeats 0) (failures 0))

(defun worker-call-encapsulated (name type wrapper function)
  "Call FUNCTION while WRAPPER stands around the function NAME."
  (sb-int:encapsulate name type wrapper)
  (unwind-protect (funcall function)
    (sb-int:unencapsulate name type)))

(defun worker-call-with-world (function &key (open? t) (on-nap (constantly nil)) before slice
                                      (supervised? t))
  "Call FUNCTION with the WORKER-WORLD of a started service. BEFORE is called with a connection to
the new database first, and ON-NAP with the world in the place of every sleep of the worker, which
then lasts a millisecond. A test that lets hours pass at once gives NIL for SUPERVISED?: the
supervisor reads the same clock, and would find a worker without a heartbeat for hours, unless the
worker came first."
  (with-database (path)
    (with-connection (connection path)
      (when before (funcall before connection))
      (let* ((recorder (make-log-recorder))
             (world (make-worker-world :connection connection :path path :recorder recorder
                                       :open? open?)))
        (setf (worker-world-service world)
              (service-of (apply #'slice-for path slice)
                          :log-event (recorder-function recorder)
                          :clock (lambda () (worker-world-now world))
                          :claims-open? (lambda () (worker-world-open? world))
                          :report-worker-event (lambda (&rest event)
                                                 (when (eq :worker-failure (first event))
                                                   (incf (worker-world-failures world))))))
        (worker-call-encapsulated
         'konbini.service.koseki::%maintenance-nap! 'worker-nap
         (lambda (next milliseconds)
           (declare (ignore next))
           (push milliseconds (worker-world-naps world))
           (funcall on-nap world)
           (sleep 0.001))
         (lambda ()
           (worker-call-encapsulated
            'konbini.lib.lifecycle:worker-heartbeat! 'worker-beat
            (lambda (next context)
              (incf (worker-world-heartbeats world))
              (funcall next context))
            (lambda ()
              (worker-call-encapsulated
               'konbini.lib.lifecycle:supervisor-tick! 'worker-tick
               (lambda (next supervisor)
                 (when supervised? (funcall next supervisor)))
               (lambda ()
                 (with-started-service (service ledger (worker-world-service world))
                   (funcall function world))))))))))))

(defun worker-runs (world) (worker-completions (worker-world-recorder world)))

(defun worker-await-runs! (world count)
  (await! (format nil "run ~D" count) (lambda () (<= count (worker-runs world)))))

(defun worker-await-looks! (world)
  "Wait until the worker of WORLD has looked twice more, so once from its first step to its last."
  (let ((from (worker-world-heartbeats world)))
    (await! "two more looks" (lambda () (< (+ from 2) (worker-world-heartbeats world))))))

(defun worker-counts (world)
  "The fields of the last run's event, in alphabetical order of their names."
  (sort (copy-alist (event-fields (find "maintenance_completed"
                                        (log-recorder-events (worker-world-recorder world))
                                        :key #'event-code :test #'string=)))
        #'string< :key #'car))

(defun worker-add-events! (connection count)
  "COUNT events that are long past the retention, from identifier 1000 on."
  (with-write-transaction (connection)
    (dotimes (number count) (maintenance-event! connection (+ 1000 number) 5))))

(defun worker-events-left (world)
  (query-value (worker-world-connection world) "SELECT count(*) FROM audit_events"))

(define-test a-run-follows-an-interval-after-the-start-of-the-last-one
  ;; ADR 0014 AC 54; the state model, "measured from the start of the previous run". The first run
  ;; takes ten minutes of the clock. WATCHED: measured from the end; the interval taken
  ;; in minutes
  (let ((hour 3600000)
        (the-world nil))
    (worker-call-encapsulated
     'run-maintenance-batch! 'worker-slow
     (lambda (next &rest arguments)
       (when (zerop (worker-world-now the-world))
         (setf (worker-world-now the-world) 600000))
       (apply next arguments))
     (lambda ()
       (worker-call-with-world
        (lambda (world)
          (setf the-world world
                (worker-world-open? world) t)
          (worker-await-runs! world 1)
          (setf (worker-world-now world) (1- (* 3 hour)))
          (worker-await-looks! world)
          (is = 1 (worker-runs world))
          (setf (worker-world-now world) (* 3 hour))
          (worker-await-runs! world 2)
          (worker-await-looks! world)
          (is = 2 (worker-runs world))
          (setf (worker-world-now world) (* 6 hour))
          (worker-await-runs! world 3)
          (worker-await-looks! world)
          (is = 3 (worker-runs world)))
        :open? nil
        :supervised? nil
        :slice '(:settings (("maintenance.interval-hours" . 3))))))))

(define-test the-worker-sleeps-in-slices-and-looks-every-30-seconds
  ;; the owner's answer 20A; ADR 0014, "a heartbeat ... while it waits between two runs".
  ;; WATCHED: one uncut sleep; the wait not bounded
  (worker-call-with-world
   (lambda (world)
     (worker-await-runs! world 1)
     (worker-await-looks! world)
     (let* ((heartbeats (worker-world-heartbeats world))
            (naps (length (worker-world-naps world))))
       (worker-await-looks! world)
       ;; each wait between two looks is of 300 slices
       (true (<= (- (length (worker-world-naps world)) naps)
                 (* 300 (1+ (- (worker-world-heartbeats world) heartbeats))))))
     (is equal '(100) (remove-duplicates (worker-world-naps world))))))

(define-test a-drain-in-a-wait-is-seen-at-the-next-slice
  ;; ADR 0007, "a look at the cancellation at every bounded wait". The drain comes in the fifth slice
  ;; of a wait, on the worker's own thread: no time is measured. Then a closed gate's wait.
  ;; WATCHED: the cancellation not looked at in a wait
  (dolist (open? '(t nil))
    (let ((drained-at nil))
      (worker-call-with-world
       (lambda (world)
         (await! "the drain" (lambda () drained-at))
         (stop-in-time! (worker-world-service world))
         (is = drained-at (length (worker-world-naps world)))
         (is = (if open? 1 0) (worker-runs world)))
       :open? open?
       :on-nap (lambda (world)
                 (when (= 5 (length (worker-world-naps world)))
                   (drain-service! (worker-world-service world))
                   (setf drained-at 5)))))))

(define-test a-backlog-goes-in-short-transactions-with-the-lock-free-between-them
  ;; the state model, "It never holds the write lock across batches"; the owner's answer 20A.
  ;; WATCHED: one transaction for a run; no progress after a batch
  (let ((batches '())
        (written 0))
    (worker-call-encapsulated
     'run-maintenance-batch! 'worker-batch
     (lambda (next connection step &rest arguments)
       (let ((count (apply next connection step arguments)))
         (push (list step count) batches)
         count))
     (lambda ()
       (worker-call-with-world
        (lambda (world)
          (is = 1002 (worker-events-left world))
          (worker-call-encapsulated
           'konbini.lib.lifecycle:worker-progress! 'worker-between
           (lambda (next context)
             ;; another writer, after each batch; a lock that is held would refuse it
             (with-connection (other (worker-world-path world))
               (execute! other "UPDATE accounts SET revision = revision + 1"))
             (incf written)
             (funcall next context))
           (lambda ()
             (setf (worker-world-open? world) t)
             (worker-await-runs! world 1)))
          (is equal '((:audit-events 500) (:audit-events 500) (:audit-events 1)
                      (:expired-sessions 0) (:expired-api-tokens 0) (:setup-tokens 0) (:sessions 0)
                      (:api-tokens 0) (:idempotency-records 0))
              (reverse batches))
          (is = 9 written)
          (is = 1 (worker-events-left world))
          (is equal '(("api_tokens_removed" . 0) ("api_tokens_revoked" . 0)
                      ("audit_events_removed" . 1001) ("idempotency_records_removed" . 0)
                      ("sessions_removed" . 0) ("sessions_revoked" . 0)
                      ("setup_tokens_removed" . 0))
              (worker-counts world)))
        :open? nil
        :before (lambda (connection)
                  (store-account! connection)
                  (worker-add-events! connection 1001)
                  (maintenance-event! connection 1 +store-now+)))))))

(define-test each-count-of-a-run-is-under-its-own-name-and-no-event-is-appended
  ;; WATCHED: the retention, or the lifetimes, of the service not taken; an event appended. Two fields
  ;; exchanged are for THE-COUNT-OF-EACH-STEP-IS-IN-THE-FIELD-THAT-SAYS-WHAT-IT-DID
  (worker-call-with-world
   (lambda (world)
     (worker-await-runs! world 1)
     (is equal '(("api_tokens_removed" . 1) ("api_tokens_revoked" . 2) ("audit_events_removed" . 1)
                 ("idempotency_records_removed" . 1) ("sessions_removed" . 1)
                 ("sessions_revoked" . 1) ("setup_tokens_removed" . 1))
         (worker-counts world))
     ;; the start itself told of a key generation, which is no event of the run
     (is equal '(("account_changed"))
         (query-rows (worker-world-connection world)
                     "SELECT kind FROM audit_events WHERE kind <> 'verifier_key_changed'"))
     (let ((event (find "maintenance_completed" (recorded-events (worker-world-recorder world))
                        :key #'event-code :test #'string=)))
       (is eq :info (event-level event)))
     ;; the next run finds nothing, says so and writes nothing
     (let ((contents (file-contents (worker-world-path world))))
       (setf (worker-world-now world) 86400000)
       (worker-await-runs! world 2)
       (is equal '(0) (remove-duplicates (mapcar #'cdr (worker-counts world))))
       (is equalp contents (file-contents (worker-world-path world)))))
   :supervised? nil
   ;; those of MAINTENANCE-WORLD!
   :slice (list :settings (list (cons "audit.retention-days" 30)
                                (cons "session.absolute-ttl-seconds"
                                      (floor +sessions-absolute-ms+ 1000))
                                (cons "session.idle-ttl-seconds" (floor +sessions-idle-ms+ 1000))))
   :before (lambda (connection) (maintenance-world! connection +store-now+))))

(define-test a-run-reads-the-wall-clock-once-for-all-its-batches
  ;; so that a run ends. WATCHED: read for each batch
  (with-database (path)
    (let* ((times '())
           (now +store-now+)
           (recorder (make-log-recorder)))
      (worker-call-encapsulated
       'run-maintenance-batch! 'worker-times
       (lambda (next connection step &rest arguments)
         (push (getf arguments :now) times)
         (apply next connection step arguments))
       (lambda ()
         (with-started-service (service ledger (service-of (slice-for path)
                                                           :log-event (recorder-function recorder)
                                                           :claims-open? (constantly t)
                                                           :wall-clock (lambda () (incf now))))
           (await! "a run" (lambda () (plusp (worker-completions recorder)))))))
      (is = 7 (length times))
      (is = 1 (length (remove-duplicates times))))))

;; of a mutant that lived: two fields exchanged, which had one count
(define-test the-count-of-each-step-is-in-the-field-that-says-what-it-did
  ;; the steps change 1 row, 2 rows and so on, in their order. WATCHED: two fields exchanged
  (worker-call-encapsulated
   'run-maintenance-batch! 'worker-numbered
   (lambda (next connection step &rest arguments)
     (declare (ignore next connection arguments))
     (1+ (position step +maintenance-steps+)))
   (lambda ()
     (worker-call-with-world
      (lambda (world)
        (worker-await-runs! world 1)
        (is equal '(("api_tokens_removed" . 6) ("api_tokens_revoked" . 3)
                    ("audit_events_removed" . 1) ("idempotency_records_removed" . 7)
                    ("sessions_removed" . 5) ("sessions_revoked" . 2) ("setup_tokens_removed" . 4))
            (worker-counts world)))))))

;; of a mutant that lived: the gate asked only before each batch
(define-test a-run-that-waited-for-the-gate-begins-when-it-opens
  ;; the gate is asked before a run, whose time is then that of its first batch and not of the wait.
  ;; WATCHED: the gate not asked before a run
  (with-database (path)
    (let ((times '())
          (now +store-now+)
          (looks 0)
          (open? nil)
          (recorder (make-log-recorder)))
      (worker-call-encapsulated
       'run-maintenance-batch! 'worker-first-time
       (lambda (next connection step &rest arguments)
         (push (getf arguments :now) times)
         (apply next connection step arguments))
       (lambda ()
         (worker-call-encapsulated
          'konbini.lib.lifecycle:worker-heartbeat! 'worker-waiting
          (lambda (next context)
            (incf looks)
            (funcall next context))
          (lambda ()
            (with-started-service (service ledger (service-of (slice-for path)
                                                              :log-event (recorder-function recorder)
                                                              :claims-open? (lambda () open?)
                                                              :wall-clock (lambda () now)))
              (await! "two looks" (lambda () (<= 2 looks)))
              (setf now (+ +store-now+ 5000)
                    open? t)
              (await! "a run" (lambda () (plusp (worker-completions recorder)))))))))
      (is equal (list (+ +store-now+ 5000)) (remove-duplicates times)))))

(define-test a-gate-that-closes-in-a-run-pauses-it-and-a-drain-ends-it
  ;; ADR 0014, "When the application starts to drain it starts no further batch". The gate closes in
  ;; the first batch, or in the fourth, which is of the third step. WATCHED: the gate asked once for a
  ;; run; the cancellation not asked between two batches; the run begun again from its first step
  (dolist (row '((:open 1 101) (:open 4 0) (:drain 1 101)))
    (destructuring-bind (then closing left) row
      (let ((batches 0)
            (the-world nil))
        (worker-call-encapsulated
         'run-maintenance-batch! 'worker-closing
         (lambda (next &rest arguments)
           (when (= closing (incf batches))
             (setf (worker-world-open? the-world) nil))
           (apply next arguments))
         (lambda ()
           (worker-call-with-world
            (lambda (world)
              (setf the-world world
                    (worker-world-open? world) t)
              (await! "the batch" (lambda () (<= closing batches)))
              (worker-await-looks! world)
              (is = closing batches)
              (is = left (worker-events-left world))
              (ecase then
                (:open
                 (setf (worker-world-open? world) t)
                 (worker-await-runs! world 1)
                 (is = 8 batches)
                 (is = 0 (worker-events-left world))
                 (is = 601 (cdr (assoc "audit_events_removed" (worker-counts world)
                                       :test #'string=))))
                (:drain
                 (drain-service! (worker-world-service world))
                 (stop-in-time! (worker-world-service world))
                 (is = 1 batches)
                 (is = 0 (worker-runs world))
                 (is = 0 (worker-world-failures world)))))
            :open? nil
            :before (lambda (connection) (worker-add-events! connection 601)))))))))

(define-test a-drain-inside-a-batch-lets-it-commit-and-starts-no-other
  ;; the state model, "it starts no further batch. Drain does not wait for the batch in progress".
  ;; The gate stays open: the cancellation alone ends the run.
  ;; WATCHED: the cancellation asked only between two runs
  (let ((batches 0)
        (the-world nil))
    (worker-call-encapsulated
     'run-maintenance-batch! 'worker-draining
     (lambda (next &rest arguments)
       (incf batches)
       (drain-service! (worker-world-service the-world))
       (apply next arguments))
     (lambda ()
       (worker-call-with-world
        (lambda (world)
          (setf the-world world
                (worker-world-open? world) t)
          (await! "a batch" (lambda () (plusp batches)))
          (stop-in-time! (worker-world-service world))
          (is = 1 batches)
          (is = 101 (worker-events-left world))
          (is = 0 (worker-runs world)))
        :open? nil
        :before (lambda (connection) (worker-add-events! connection 601)))))))

(define-test a-busy-database-delays-a-batch-and-fails-nothing
  ;; the owner's answer 14A. The transaction is refused three times, as after a wait of 5 s for
  ;; another writer. WATCHED: DATABASE-BUSY leaves the worker; the step skipped; no wait
  (let ((refused 0)
        (naps '())
        (the-world nil))
    (worker-call-encapsulated
     'konbini.lib.sqlite:call-with-write-transaction 'worker-busy
     (lambda (next connection function)
       (cond ((and the-world (not (eq connection (worker-world-connection the-world)))
                   (< refused 3))
              (incf refused)
              (push (length (worker-world-naps the-world)) naps)
              (error 'database-busy))
             (t (funcall next connection function))))
     (lambda ()
       (worker-call-with-world
        (lambda (world)
          (setf the-world world
                (worker-world-open? world) t)
          (worker-await-runs! world 1)
          (is = 3 refused)
          ;; a second between two tries
          (is equal '(10 10) (mapcar #'- naps (rest naps)))
          (is = 0 (worker-world-failures world))
          (is = 0 (worker-events-left world))
          (is = 3 (cdr (assoc "audit_events_removed" (worker-counts world) :test #'string=))))
        :open? nil
        :before (lambda (connection) (worker-add-events! connection 3)))))))

(define-test a-batch-that-fails-ends-the-generation-and-the-next-one-begins-a-run
  ;; ADR 0007 AC 5. The second batch fails: the first stays, the connection is closed, and nothing
  ;; runs before the backoff has passed on the supervisor's clock. WATCHED: every error
  ;; handled in the loop, which would try again at once and for ever
  (let ((batches 0)
        (opened '()))
    (worker-call-encapsulated
     'konbini.lib.sqlite:open-connection! 'worker-opened
     (lambda (next path role)
       (let ((connection (funcall next path role)))
         (when (search "maintenance" (sb-thread:thread-name sb-thread:*current-thread*))
           (push connection opened))
         connection))
     (lambda ()
       (worker-call-encapsulated
        'run-maintenance-batch! 'worker-failing
        (lambda (next &rest arguments)
          (when (= 2 (incf batches))
            (error 'database-statement-failed))
          (apply next arguments))
        (lambda ()
          (worker-call-with-world
           (lambda (world)
             (setf (worker-world-open? world) t)
             (await! "the failure" (lambda () (plusp (worker-world-failures world))))
             (is = 2 batches)
             (is = 101 (worker-events-left world))
             (is = 1 (length opened))
             (false (konbini.lib.sqlite:connection-open? (first opened)))
             (let ((health (service-health (worker-world-service world))))
               (true (health-ready? health))
               (true (health-degraded? health)))
             ;; the backoff
             (setf (worker-world-now world) 60000)
             (worker-await-runs! world 1)
             (is = 2 (length opened))
             (is = 0 (worker-events-left world))
             (await! "a healthy worker"
                     (lambda () (not (health-degraded?
                                      (service-health (worker-world-service world)))))))
           :open? nil
           :before (lambda (connection) (worker-add-events! connection 601)))))))))

(define-test a-worker-stuck-in-a-batch-is-degraded-after-300-seconds-and-the-service-ready
  ;; ADR 0007 AC 47. WATCHED: the worker critical
  (let ((entered (sb-thread:make-semaphore))
        (go-on (sb-thread:make-semaphore)))
    (worker-call-encapsulated
     'run-maintenance-batch! 'worker-stuck
     (lambda (next &rest arguments)
       (sb-thread:signal-semaphore entered)
       (sb-thread:wait-on-semaphore go-on)
       (apply next arguments))
     (lambda ()
       (worker-call-with-world
        (lambda (world)
          (unwind-protect
               (flet ((health ()
                        (let ((health (service-health (worker-world-service world))))
                          (list (health-ready? health) (health-degraded? health)))))
                 (setf (worker-world-open? world) t)
                 (true (sb-thread:wait-on-semaphore entered :timeout 60))
                 (setf (worker-world-now world) 300000)
                 (is equal '(t nil) (health))
                 (setf (worker-world-now world) 300001)
                 (is equal '(t t) (health)))
            (sb-thread:signal-semaphore go-on 1000)))
        :open? nil)))))

(define-test every-look-gives-the-recovery-of-leases-its-turn-with-the-gate-closed-too
  ;; the place that WP37 fills: the state model, "on every iteration of its loop ... does not depend on
  ;; a claim gate". WATCHED: the call behind the gate
  (let ((looks 0)
        (connections '()))
    (worker-call-encapsulated
     'konbini.service.koseki::%maintenance-look! 'worker-look
     (lambda (next service connection)
       (incf looks)
       (pushnew connection connections)
       (funcall next service connection))
     (lambda ()
       (worker-call-with-world
        (lambda (world)
          (worker-await-looks! world)
          (true (<= 2 looks))
          (let ((closed looks))
            (setf (worker-world-open? world) t)
            (worker-await-runs! world 1)
            (worker-await-looks! world)
            (true (< closed looks)))
          (is = 1 (length connections))
          (false (eq (first connections) (worker-world-connection world))))
        :open? nil)))))

;;; What the supervisor is made with, and a replacement

(defun worker-observation (service)
  (first (konbini.lib.lifecycle:supervisor-observations
          (konbini.service.koseki::%supervisor service))))

(defun worker-state (service)
  (konbini.lib.lifecycle:worker-observation-state (worker-observation service)))

(defun worker-tick! (service)
  "One pass of the supervisor of SERVICE, on this thread, at its clock now."
  (konbini.lib.lifecycle:supervisor-tick! (konbini.service.koseki::%supervisor service)))

(defun worker-await-state! (service state generation)
  (await! (format nil "generation ~D ~(~A~)" generation state)
          (lambda ()
            (let ((observation (worker-observation service)))
              (and (eq state (konbini.lib.lifecycle:worker-observation-state observation))
                   (= generation
                      (konbini.lib.lifecycle:worker-observation-generation observation)))))))

(define-test a-stalled-worker-is-given-the-configured-wait-to-end
  ;; application.worker.cancel-wait-ms. WATCHED: a fixed number in the place of the setting
  (with-database (path)
    (let ((now 0)
          (entered (sb-thread:make-semaphore))
          (go-on (sb-thread:make-semaphore)))
      (worker-call-encapsulated
       'run-maintenance-batch! 'worker-held-batch
       (lambda (next &rest arguments)
         (sb-thread:signal-semaphore entered)
         (sb-thread:wait-on-semaphore go-on)
         (apply next arguments))
       (lambda ()
         (with-started-service (service ledger (service-of
                                                (slice-for path)
                                                :clock (lambda () now)
                                                :claims-open? (constantly t)
                                                :worker-settings '(:restart-max 5
                                                                   :restart-window-seconds 3600
                                                                   :cancel-wait-ms 7000)))
           (unwind-protect
                (progn
                  (true (sb-thread:wait-on-semaphore entered :timeout 60))
                  (setf now 300001)
                  (worker-tick! service)
                  (is eq :stalled (worker-state service))
                  (setf now (+ 300001 6999))
                  (worker-tick! service)
                  (is eq :stalled (worker-state service))
                  (setf now (+ 300001 7000))
                  (worker-tick! service)
                  (is eq :terminal (worker-state service)))
             (sb-thread:signal-semaphore go-on 1000))))))))

(define-test a-failing-worker-is-restarted-as-often-as-configured
  ;; application.worker.restart-max. WATCHED: a fixed number in the place of the setting
  (with-database (path)
    (let ((now 0)
          (open? nil))
      (worker-call-encapsulated
       'run-maintenance-batch! 'worker-ever-failing
       (lambda (next &rest arguments)
         (declare (ignore next arguments))
         (error 'database-statement-failed))
       (lambda ()
         (with-started-service (service ledger (service-of
                                                (slice-for path)
                                                :clock (lambda () now)
                                                :claims-open? (lambda () open?)
                                                :worker-settings '(:restart-max 2
                                                                   :restart-window-seconds 3600
                                                                   :cancel-wait-ms 10000)))
           (setf open? t)
           (dolist (generation '(1 2))
             (worker-await-state! service :failed generation)
             ;; the restart is scheduled, then due
             (worker-tick! service)
             (incf now 60000)
             (worker-tick! service))
           (await! "the third failure"
                   (lambda ()
                     (and (= 3 (konbini.lib.lifecycle:worker-observation-generation
                                (worker-observation service)))
                          (member (worker-state service) '(:failed :terminal)))))
           (worker-tick! service)
           (is eq :terminal (worker-state service))
           (is eq :restart-budget-exhausted
               (konbini.lib.lifecycle:worker-observation-reason (worker-observation service)))))))))

(define-test a-worker-reports-only-once-its-connection-is-open
  ;; ADR 0007, the initial-report rule. The open is held, and then fails. WATCHED: the report made
  ;; before the connection is opened
  (with-database (path)
    (let ((service (service-at path))
          (ledger (make-handle-ledger))
          (entered (sb-thread:make-semaphore))
          (go-on (sb-thread:make-semaphore)))
      (worker-call-encapsulated
       'konbini.lib.sqlite:open-connection! 'worker-unopened
       (lambda (next path role)
         (cond ((search "maintenance" (sb-thread:thread-name sb-thread:*current-thread*))
                (sb-thread:signal-semaphore entered)
                (sb-thread:wait-on-semaphore go-on)
                (error 'database-statement-failed))
               (t (funcall next path role))))
       (lambda ()
         (unwind-protect
              (progn
                (call-with-opening #'open-and-fake
                                   (lambda () (start-service! service (open-context) ledger)))
                (true (sb-thread:wait-on-semaphore entered :timeout 60))
                (is eq :starting (worker-state service))
                (true (health-degraded? (service-health service)))
                (sb-thread:signal-semaphore go-on)
                (worker-await-state! service :failed 1))
           (sb-thread:signal-semaphore go-on 1000)
           (stop-and-release! service ledger)))))))

(define-test the-replacement-of-a-stalled-worker-starts-a-new-run
  ;; the state model, "after a stall, the replacement starts a new run": from the first step, at its
  ;; own time. WATCHED: the replacement goes on at the step where the old run stood
  (with-database (path)
    (let ((now 0)
          (time +store-now+)
          (batches '())
          (recorder (make-log-recorder))
          (entered (sb-thread:make-semaphore))
          (go-on (sb-thread:make-semaphore))
          (held? nil))
      (worker-call-encapsulated
       'run-maintenance-batch! 'worker-stalling
       (lambda (next connection step &rest arguments)
         (push (list step (getf arguments :now)) batches)
         (when (and (eq step :expired-api-tokens) (not held?))
           (setf held? t)
           (sb-thread:signal-semaphore entered)
           (sb-thread:wait-on-semaphore go-on))
         (apply next connection step arguments))
       (lambda ()
         (with-started-service (service ledger (service-of
                                                (slice-for path)
                                                :log-event (recorder-function recorder)
                                                :clock (lambda () now)
                                                :wall-clock (lambda () time)
                                                :claims-open? (constantly t)))
           (unwind-protect
                (progn
                  (true (sb-thread:wait-on-semaphore entered :timeout 60))
                  (setf now 300001)
                  (worker-tick! service)
                  (is eq :stalled (worker-state service))
                  (setf batches '()
                        time (+ +store-now+ 5000))
                  (sb-thread:signal-semaphore go-on)
                  (await! "the end of the stalled thread" (lambda () (null (worker-threads))))
                  (is = 0 (worker-completions recorder))
                  (worker-tick! service)
                  (incf now 60000)
                  (worker-tick! service)
                  (await! "the new run" (lambda () (plusp (worker-completions recorder))))
                  (is equal (mapcar (lambda (step) (list step (+ +store-now+ 5000)))
                                    +maintenance-steps+)
                      (reverse batches)))
             (sb-thread:signal-semaphore go-on 1000))))))))

;;; Beside requests

(defparameter *worker-artifacts*
  ;; the name; its identifier's hundreds; what is left of its life, in milliseconds, or :REVOKED for one
  ;; that was revoked longer ago than the retention; what a request is told; its row after the run
  '((:last-moment 100 1 :pass :good)
    (:expired 200 0 :refuse :revoked)
    (:long-revoked 300 :revoked :refuse :gone))
  "The three sessions, and the three API tokens, of a round of the test below.")

(defun worker-add-artifacts! (connection round)
  "A session and an API token for each of *WORKER-ARTIFACTS*, in the ROUND of the test below. Both are
due for a new time of use, so a request that passes writes too."
  (let ((keys (store-keys))
        (revoked-at (- +store-now+ (* 31 +maintenance-day-ms+))))
    (dolist (artifact *worker-artifacts*)
      (destructuring-bind (name hundreds left &rest expected) artifact
        (declare (ignore name expected))
        (flet ((id (kind) (invariant-uuid (+ kind hundreds round))))
          (apply #'store-session! connection keys (store-credential (id 1000))
                 (if (eq :revoked left)
                     (list :issued-at (- revoked-at 5) :revoked-at revoked-at)
                     (list :issued-at (- (+ +store-now+ left) +sessions-absolute-ms+)
                           :last-used-at (- +store-now+ 70000))))
          (apply #'store-api-token! connection keys
                 (store-token-credential :api-token (id 2000))
                 :issued-at 1 :last-used-at 2
                 (if (eq :revoked left)
                     (list :revoked-at revoked-at)
                     (list :expires-at (+ +store-now+ left)))))))))

(defun worker-request (path kind id)
  "What a request with the credential ID of KIND, :SESSION or :API-TOKEN, is told, on a connection of its
own."
  (with-connection (connection path)
    (values
     (ecase kind
       (:session (authenticate-session! connection (store-credential id)
                                        :keys (store-keys) :now +store-now+
                                        :absolute-ms +sessions-absolute-ms+
                                        :idle-ms +sessions-idle-ms+ :csrf-passes? t))
       (:api-token (authenticate-api-token! connection (store-token-credential :api-token id)
                                            :keys (store-keys) :now +store-now+))))))

(defun worker-row (connection kind id)
  "What the row of the credential ID of KIND is: :GOOD, :REVOKED or :GONE."
  (let ((row (first (query-rows connection
                                (format nil "SELECT revoked_at_ms FROM ~A WHERE id = ?"
                                        (ecase kind (:session "sessions") (:api-token "api_tokens")))
                                id))))
    (cond ((null row) :gone)
          ((first row) :revoked)
          (t :good))))

(define-test a-run-beside-requests-ends-what-has-expired-and-refuses-nobody-else
  ;; ADR 0014 AC 54; the state model, "makes no credential effective". A run and six requests are let
  ;; go together, five times: a session and an API token in the last millisecond of their life, at its
  ;; end, and revoked longer ago than the retention. What each request is told and what each row is
  ;; afterwards are the same in every order of the seven, so nothing here is a matter of time.
  ;; WATCHED: a session, or a token, ended a millisecond too soon; a session removed that is not
  ;; revoked; a session that passes at its end
  (worker-call-with-world
   (lambda (world)
     (worker-await-runs! world 1)
     (dotimes (round 5)
       (worker-add-artifacts! (worker-world-connection world) round)
       (let* ((ready (sb-thread:make-semaphore))
              (go-on (sb-thread:make-semaphore))
              (cases (alexandria:mappend
                      (lambda (artifact)
                        (destructuring-bind (name hundreds left told row) artifact
                          (declare (ignore left))
                          (list (list name :session (invariant-uuid (+ 1000 hundreds round))
                                      told row)
                                (list name :api-token (invariant-uuid (+ 2000 hundreds round))
                                      told row))))
                      *worker-artifacts*))
              (threads (mapcar (lambda (case)
                                 (destructuring-bind (name kind id told row) case
                                   (declare (ignore name told row))
                                   (sb-thread:make-thread
                                    (lambda ()
                                      (sb-thread:signal-semaphore ready)
                                      (sb-thread:wait-on-semaphore go-on)
                                      (worker-request (worker-world-path world) kind id)))))
                               cases)))
         (sb-thread:wait-on-semaphore ready :n (length threads))
         ;; the next run is due with this, and the requests go
         (incf (worker-world-now world) 86400000)
         (sb-thread:signal-semaphore go-on (length threads))
         (let ((told (mapcar #'sb-thread:join-thread threads)))
           (worker-await-runs! world (+ 2 round))
           (is equal (mapcar #'fourth cases) told)
           (is equal (mapcar #'fifth cases)
               (mapcar (lambda (case)
                         (worker-row (worker-world-connection world) (second case) (third case)))
                       cases))
           ;; and after the run a request is told the same
           (is equal told
               (mapcar (lambda (case)
                         (worker-request (worker-world-path world) (second case) (third case)))
                       cases))))))
   :supervised? nil
   :slice (list :settings (list (cons "audit.retention-days" 30)
                                (cons "session.absolute-ttl-seconds"
                                      (floor +sessions-absolute-ms+ 1000))
                                (cons "session.idle-ttl-seconds" (floor +sessions-idle-ms+ 1000))))
   :before #'store-account!))
