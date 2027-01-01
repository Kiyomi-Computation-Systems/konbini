(in-package #:konbini.service.koseki.tests)

;;;; Exit criteria of Phase 3 that no earlier test held: the workers under a supervisor (WP41).
;;;; Each worker runs alone under a real supervisor with the declaration that Koseki makes for it. The
;;;; clock is the test's and only the worker's own thread moves it, so every age is exact. The world is the
;;;; CARRY-WORLD of deletion-worker-tests.lisp; the helpers of this file are prefixed EXIT-WORKER-.

(defun exit-worker-declaration (service name)
  "What Koseki declares for the worker NAME of SERVICE: its body and its real stall threshold."
  (find name
        (mapcar #'konbini.lib.lifecycle::%slot-declaration
                (konbini.lib.lifecycle::supervisor-slots (make-koseki-supervisor service)))
        :key #'konbini.lib.lifecycle:worker-declaration-name :test #'string=))

(defun exit-worker-start! (world name &optional slice)
  "Start the worker NAME of a service of WORLD with the settings SLICE. Nothing ticks but the test."
  (let ((service (carry-service world :slice slice)))
    (setf (carry-world-service world) service
          (carry-world-supervisor world)
          (konbini.lib.lifecycle:make-supervisor
           (list (exit-worker-declaration service name))
           :clock (lambda () (carry-world-now world))
           :restart-max 5 :restart-window-seconds 86400 :cancel-wait-ms 10000
           :jitter (constantly 0)
           :on-event (lambda (event name critical?)
                       (declare (ignore name critical?))
                       (when (eq :worker-failure event) (incf (carry-world-failures world))))
           :autonomous? nil))
    (konbini.lib.lifecycle:start-supervisor! (carry-world-supervisor world) (open-context))))

(defun exit-worker-advance! (world milliseconds)
  "Let MILLISECONDS pass on both clocks of WORLD."
  (incf (carry-world-now world) milliseconds)
  (incf (carry-world-time world) milliseconds))

(defun exit-worker-judgements (world silent function)
  "Call FUNCTION with a function of no arguments, by which the supervisor of WORLD looks at its one worker,
then end the worker. What the supervisor said at each look, in order: (STATE . HEARTBEAT-AGE-MS). It also
looks just before each heartbeat and each progress, when the last one is oldest. SILENT, the name of
one of those two functions or NIL, is then not called: a worker that does not give it."
  (let ((judgements '()))
    (labels ((look! ()
               (carry-tick! world)
               (let ((observation (first (konbini.lib.lifecycle:supervisor-observations
                                          (carry-world-supervisor world)))))
                 (push (cons (konbini.lib.lifecycle:worker-observation-state observation)
                             (konbini.lib.lifecycle:worker-observation-heartbeat-age-ms observation))
                       judgements)))
             (looking (name function)
               (worker-call-encapsulated name 'exit-worker-look
                                         (lambda (next context)
                                           (look!)
                                           (unless (eq silent name) (funcall next context)))
                                         function)))
      (looking 'konbini.lib.lifecycle:worker-heartbeat!
               (lambda ()
                 (looking 'konbini.lib.lifecycle:worker-progress!
                          (lambda ()
                            (funcall function #'look!)
                            (carry-stop! world))))))
    (reverse judgements)))

(defun exit-worker-stalled? (judgements)
  "True when the supervisor called the worker stalled at one look of JUDGEMENTS at least."
  (and (find :stalled judgements :key #'car) t))

(defun exit-worker-oldest (judgements)
  "The greatest age of a heartbeat at a look of JUDGEMENTS."
  (reduce #'max judgements :key #'cdr))

;;; The deletion worker

(defun exit-worker-carry (lease-seconds silent)
  "Let the deletion worker carry Hana's deletion out with a lease of LEASE-SECONDS, until it is completed or
the worker has ended. Every call of a participant lasts half the lease, its deadline, and the
supervisor looks ten times during it; every write transaction of the worker waits for the lock as long as a
connection may; a nap lasts what it says. The first call is answered :NOT-RUNNING, after which nothing is
written and no progress is made; the second call then ends more than a lease after the claim. A lease of an
earlier process, of another operation, expires between the claim and the first call, so that the iteration
of that call recovers it too.

Four values: the judgements; the failures that the supervisor reported; the state of the deletion; and how
many recoveries had been told at the claim and at the first call, a list."
  (let ((half-ms (* 500 lease-seconds))
        (slice (list (cons "deletion.lease-seconds" lease-seconds)))
        (calls 0)
        (told '())
        (answer nil))
    (with-carry-world (world :start? nil
                             :before (lambda (connection)
                                       (store-account! connection :subject +store-other-subject+
                                                                  :login-name "ren"
                                                                  :state "deletion-pending")
                                       (deletion-add! connection :id +store-event-id+
                                                                 :subject +store-other-subject+)
                                       (deletion-lease! connection :id +store-event-id+
                                                                   :generation "generation-0"
                                                                   :expires-at (1+ +store-now+))))
      (flet ((recoveries () (length (carry-events world "deletion_recovered"))))
        (let* ((confirm (carry-world-port world))
               (judgements
                 (exit-worker-judgements
                  world silent
                  (lambda (look!)
                    (setf (carry-world-port world)
                          (lambda (&rest arguments)
                            (when (= 1 (incf calls)) (push (recoveries) told))
                            (dotimes (tenth 10)
                              (exit-worker-advance! world (/ half-ms 10))
                              (funcall look!))
                            (if (= 1 calls) :not-running (apply confirm arguments)))
                          (carry-world-on-nap world)
                          (lambda ()
                            (exit-worker-advance! world konbini.service.koseki::+deletion-slice-ms+)))
                    (worker-call-encapsulated
                     'konbini.lib.sqlite:call-with-write-transaction 'exit-worker-lock
                     (lambda (next &rest arguments)
                       (when (search "worker deletion"
                                     (sb-thread:thread-name sb-thread:*current-thread*))
                         (exit-worker-advance! world konbini.lib.sqlite::+busy-timeout-ms+))
                       (apply next arguments))
                     (lambda ()
                       (worker-call-encapsulated
                        'claim-deletion! 'exit-worker-claim
                        (lambda (next &rest arguments)
                          (when (endp told) (push (recoveries) told))
                          (apply next arguments))
                        (lambda ()
                          (exit-worker-start! world "deletion" slice)
                          (await! "the completion, or the end of the worker"
                                  (lambda ()
                                    (or (equal "completed" (carry-state world))
                                        (null (worker-threads '("deletion"))))))))))))))
          (setf answer (list judgements (carry-world-failures world) (carry-state world)
                             (reverse told))))))
    (values-list answer)))

(define-test a-deletion-worker-in-its-longest-iteration-is-not-stalled
  ;; ADR 0007 AC 31; the state model, "Heartbeat and stall": a recovery, a call as long as its deadline and
  ;; the transactions, at the shortest lease and at the longest. Without its heartbeats the same worker is
  ;; stalled, though it still reports its progress.
  ;; WATCHED: the threshold of the maintenance worker in the place of the lease's; the heartbeats of the
  ;; loop and after a call left out
  (dolist (lease-seconds '(60 3600))
    (multiple-value-bind (judgements failures state told) (exit-worker-carry lease-seconds nil)
      (false (exit-worker-stalled? judgements) "a lease of ~D s" lease-seconds)
      (is = 0 failures)
      (is equal "completed" state)
      (is equal '(0 1) told "the recovery is in the iteration of the first call")
      ;; the longest stretch was looked at: one transaction of the recovery and the call
      (is = (+ konbini.lib.sqlite::+busy-timeout-ms+ (* 500 lease-seconds))
          (exit-worker-oldest judgements)))
    (multiple-value-bind (judgements failures state)
        (exit-worker-carry lease-seconds 'konbini.lib.lifecycle:worker-heartbeat!)
      (true (exit-worker-stalled? judgements) "without heartbeats, a lease of ~D s" lease-seconds)
      (is = 1 failures)
      ;; its lease had run out by then, and the look at which it leaves recovers it
      (is equal "retry" state))))

;;; The maintenance worker

(defun exit-worker-maintain (silent)
  "Let the maintenance worker make a run over 1001 old events, until the run or the worker has ended. Each
batch lasts half the stall limit. Three values: the judgements, the failures that the supervisor reported,
and how many batches there were."
  (let ((batch-ms (* 500 +maintenance-stall-seconds+))
        (batches 0)
        (answer nil))
    (with-carry-world (world :start? nil :deletion? nil
                             :before (lambda (connection) (worker-add-events! connection 1001)))
      (let ((judgements
              (exit-worker-judgements
               world silent
               (lambda (look!)
                 (worker-call-encapsulated
                  'run-maintenance-batch! 'exit-worker-batch
                  (lambda (next &rest arguments)
                    (multiple-value-prog1 (apply next arguments)
                      (incf batches)
                      (exit-worker-advance! world batch-ms)
                      (funcall look!)))
                  (lambda ()
                    (exit-worker-start! world "maintenance")
                    (await! "the end of the run, or of the worker"
                            (lambda ()
                              (or (plusp (worker-completions (carry-world-recorder world)))
                                  (null (worker-threads '("maintenance"))))))))))))
        (setf answer (list judgements (carry-world-failures world) batches))))
    (values-list answer)))

(define-test a-maintenance-run-of-many-batches-that-outlasts-the-stall-limit-is-not-stalled
  ;; ADR 0007 AC 36, "Koseki's maintenance worker in a run of many batches is not stalled": nine batches
  ;; of 150 s against a limit of 300 s. Without the progress after each batch the same run is stalled
  ;; in its third, and goes no further. WATCHED: no progress after a batch
  (let ((batch-ms (* 500 +maintenance-stall-seconds+)))
    (multiple-value-bind (judgements failures batches) (exit-worker-maintain nil)
      (false (exit-worker-stalled? judgements))
      (is = 0 failures)
      (is = 9 batches)
      (true (< (* 1000 +maintenance-stall-seconds+) (* batches batch-ms)))
      (is = batch-ms (exit-worker-oldest judgements)))
    (multiple-value-bind (judgements failures batches)
        (exit-worker-maintain 'konbini.lib.lifecycle:worker-progress!)
      (true (exit-worker-stalled? judgements) "without progress")
      (is = 1 failures)
      (is = 3 batches))))
