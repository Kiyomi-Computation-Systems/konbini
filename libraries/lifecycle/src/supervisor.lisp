;;;; The worker supervisor of ADR 0007, "Workers and supervision": shell
;;;; code. Each service owns one supervisor for its worker set (the Phase 1
;;;; plan, decision 14). It starts worker threads, watches their heartbeats
;;;; and their ends, restarts them under the budget, and reports to its
;;;; owner. It never destroys or interrupts a thread.

(in-package #:konbini.lib.lifecycle)

(define-condition worker-initial-report-failed (error)
  ((worker :initarg :worker :reader worker-initial-report-failed-worker
           :documentation "The worker's name."))
  (:report (lambda (condition stream)
             (format stream "The readiness-critical worker ~A failed before its first report."
                     (worker-initial-report-failed-worker condition))))
  (:documentation "START-SUPERVISOR! found that a readiness-critical
worker's initial report is a failure: its generation ended before it
reported (SVC-06)."))

;;; The reason of the event being delivered. It is a dynamic binding and not a
;;; fourth argument of ON-EVENT, so that a function of three arguments, and a
;;; service that hands the application's report function straight to its
;;; supervisor, need not change.

(defvar *worker-event-reason* nil
  "While a supervisor calls its ON-EVENT, on the calling thread: why, as one of
the keywords a WORKER-OBSERVATION's REASON holds, :ERROR, :EXITED, :STALLED,
:RESTART-BUDGET-EXHAUSTED or :STALL-OUTLASTED-CANCEL-WAIT. Each is safe to
log; nothing of a worker's condition is kept. NIL at every other time.")

(defstruct (worker-declaration (:constructor %make-worker-declaration) (:copier nil))
  "What a service declares for one worker: NAME, a string safe to print;
CRITICAL?, whether it is readiness-critical; STALL-THRESHOLD-MS; and
FUNCTION, the worker's body, a function of one argument, the WORKER-CONTEXT
of the generation that runs it."
  (name "" :read-only t :type string)
  (critical? nil :read-only t :type boolean)
  (stall-threshold-ms 1 :read-only t :type (integer 1))
  (function #'identity :read-only t :type function))

(defun make-worker-declaration (&key name critical? stall-threshold-ms function)
  "A WORKER-DECLARATION; a NAME that is not a non-empty string, a CRITICAL?
that is not a boolean, a STALL-THRESHOLD-MS that is not a positive integer
or a FUNCTION that is not a function is a TYPE-ERROR.

The body runs on a thread of its own, inside a boundary that handles ERROR
only. It opens what it needs, its dedicated connection included, under
UNWIND-PROTECT, calls WORKER-REPORT! once it is ready to take work, then
loops: WORKER-HEARTBEAT! on every iteration, WORKER-PROGRESS! after a
durable unit of work, and a look at WORKER-CANCELLED? between units and at
every bounded wait. It returns when it finds itself cancelled. An ERROR that
leaves it ends the generation with a failure; so does a return without
cancellation."
  (check-type name (and string (not (satisfies alexandria:emptyp))))
  (check-type critical? boolean)
  (check-type stall-threshold-ms (integer 1))
  (check-type function function)
  (%make-worker-declaration :name name :critical? critical?
                            :stall-threshold-ms stall-threshold-ms :function function))

;;; One generation of one worker: the record its thread and its supervisor
;;; share. The fields in the first group never change. The second group is
;;; written by the worker's own thread and read by the supervisor, under the
;;; generation's own lock. The third is the supervisor's, under its lock.

(defstruct (%generation (:constructor %allocate-generation) (:copier nil))
  (name "" :read-only t :type string)
  (number 1 :read-only t :type (integer 1))
  (clock #'identity :read-only t :type function)
  (wakeup nil :read-only t)
  (cell (list nil) :read-only t)
  (lock (sb-thread:make-mutex :name "worker generation") :read-only t)
  (start-ms 0 :read-only t :type integer)
  ;; Guarded by LOCK.
  (last-heartbeat-ms 0 :type integer)
  (heartbeat-recorded? nil :type boolean)
  (last-progress-ms nil :type (or null integer))
  (reported nil :type (member nil :idle :running))
  (ended nil :type (member nil :error :exited :cancelled :unwound))
  ;; Guarded by the supervisor's lock.
  (thread nil)
  (cancel-requested-ms nil :type (or null integer)))

(defun %make-generation (&key name number clock wakeup)
  "A fresh record for generation NUMBER of the worker NAME: it has not
reported, has no end, and has a cancellation cell of its own. WAKEUP is a
semaphore signalled at each report and at the end."
  (%allocate-generation :name name :number number :clock clock :wakeup wakeup
                        :start-ms (funcall clock)
                        :last-heartbeat-ms (funcall clock)))

(defstruct (worker-context (:constructor %make-worker-context) (:copier nil))
  "What one generation of a worker receives. It belongs to that generation
alone: a replacement gets a fresh one, with a fresh cancellation cell."
  (name "" :read-only t :type string)
  (generation 1 :read-only t :type (integer 1))
  (cell nil :read-only t)
  (record nil :read-only t))

(defun worker-cancellation (context)
  "Why the cancellation of this generation was first requested: NIL while it was not,
:DRAIN for a drain or a stop of the supervisor, :STALL for a missed heartbeat. The first
reason stands: a generation that was cancelled for a stall and is then drained answers
:STALL, so that its worker does not release a lease as at a drain (ADR 0007, \"Drain and
leased work\"). A later generation's start does not change it. Safe from any thread."
  (check-type context worker-context)
  (sb-thread:barrier (:read))
  (values (car (worker-context-cell context))))

(defun worker-cancelled? (context)
  "True once the cancellation of this generation was requested: by a drain,
a stop, or the supervisor after a stall. It never becomes false again, and
a later generation's start does not change it. Safe from any thread.
WORKER-CANCELLATION says which of them it was."
  (and (worker-cancellation context) t))

(defun %request-cancel! (cell reason)
  "Set the cancellation CELL to REASON, :DRAIN or :STALL, unless a reason stands there; it
never becomes NIL again. The caller holds the supervisor's lock, so of two requests one is
the first."
  (unless (car cell)
    (setf (car cell) reason))
  (sb-thread:barrier (:write))
  (values))

(defun worker-report! (context state)
  "Make the generation's report: STATE is :IDLE or :RUNNING, healthy either
way (ADR 0007, the initial-report rule). The first call is the initial
report. Also a heartbeat. Return no value."
  (check-type context worker-context)
  (check-type state (member :idle :running))
  (let* ((generation (worker-context-record context))
         (now (funcall (%generation-clock generation))))
    (sb-thread:with-mutex ((%generation-lock generation))
      (setf (%generation-reported generation) state
            (%generation-last-heartbeat-ms generation) now
            (%generation-heartbeat-recorded? generation) t))
    (sb-thread:signal-semaphore (%generation-wakeup generation)))
  (values))

(defun worker-heartbeat! (context)
  "Record that the generation's loop turned, at the supervisor's clock.
Return no value."
  (check-type context worker-context)
  (let* ((generation (worker-context-record context))
         (now (funcall (%generation-clock generation))))
    (sb-thread:with-mutex ((%generation-lock generation))
      (setf (%generation-last-heartbeat-ms generation) now
            (%generation-heartbeat-recorded? generation) t)))
  (values))

(defun worker-progress! (context)
  "Record that the generation finished a durable unit of work. Also a
heartbeat. Return no value."
  (check-type context worker-context)
  (let* ((generation (worker-context-record context))
         (now (funcall (%generation-clock generation))))
    (sb-thread:with-mutex ((%generation-lock generation))
      (setf (%generation-last-heartbeat-ms generation) now
            (%generation-heartbeat-recorded? generation) t
            (%generation-last-progress-ms generation) now)))
  (values))

(defstruct (worker-observation (:constructor %make-worker-observation) (:copier nil))
  "What a supervisor says of one worker when asked. STATE is :STARTING, a
generation's thread runs and has not reported; :IDLE or :RUNNING, its last
report; :STALLED, its heartbeat is older than its threshold; :FAILED, its
generation ended and a restart is pending; :TERMINAL, no restart will
happen in this process; :STOPPED, it ended after a cancellation that was not
for a stall. REASON is NIL or a keyword safe to print: :ERROR, :EXITED,
:STALLED, :RESTART-BUDGET-EXHAUSTED or :STALL-OUTLASTED-CANCEL-WAIT.
HEARTBEAT-AGE-MS and PROGRESS-AGE-MS are NIL before the first of each."
  (name "" :read-only t :type string)
  (critical? nil :read-only t :type boolean)
  (state :starting :read-only t :type keyword)
  (generation 0 :read-only t :type (integer 0))
  (restarts 0 :read-only t :type (integer 0))
  (reason nil :read-only t :type (or null keyword))
  (thread-alive? nil :read-only t :type boolean)
  (heartbeat-age-ms nil :read-only t :type (or null integer))
  (progress-age-ms nil :read-only t :type (or null integer)))

(defstruct (%slot (:constructor %make-slot (declaration)) (:copier nil))
  "One worker's place in a supervisor: mutable, guarded by the supervisor's
lock. PHASE is :UNSTARTED, :LIVE, :WAITING, :TERMINAL or :STOPPED (the phases
of SUPERVISION-STEP). REASON says why a :WAITING or :TERMINAL worker is."
  (declaration nil :read-only t)
  (phase :unstarted)
  (generation nil)
  (generation-count 0)
  (restart-times '())
  (restart-due-ms 0)
  (reason nil))

(defstruct (supervisor (:constructor %make-supervisor) (:copier nil)
                       (:predicate supervisor?))
  "One service's supervisor: mutable, locked shell state. STARTED?, DRAINING?
and TICKER change, under LOCK; the rest is fixed at construction."
  (lock (sb-thread:make-mutex :name "supervisor") :read-only t)
  (slots '() :read-only t :type list)
  (clock #'identity :read-only t :type function)
  (restart-max 1 :read-only t :type (integer 1))
  (window-seconds 1 :read-only t :type (integer 1))
  (cancel-wait-ms 1 :read-only t :type (integer 1))
  (jitter #'identity :read-only t :type function)
  (on-event #'identity :read-only t :type function)
  (autonomous? nil :read-only t :type boolean)
  (tick-seconds 1 :read-only t :type real)
  (wakeup (sb-thread:make-semaphore) :read-only t)
  (ticker-stop (sb-thread:make-semaphore) :read-only t)
  (started? nil :type boolean)
  (draining? nil :type boolean)
  (ticker nil))

(defun make-supervisor (declarations &key clock restart-max restart-window-seconds
                                       cancel-wait-ms jitter on-event (autonomous? t))
  "A supervisor for DECLARATIONS, a list of WORKER-DECLARATIONs with distinct
names. It starts nothing.

- CLOCK: a function of no arguments returning monotonic milliseconds.
- RESTART-MAX, RESTART-WINDOW-SECONDS, CANCEL-WAIT-MS: the application's
  values of the keys of those names (ADR 0007).
- JITTER: a function of no arguments returning a real in [0, 1).
- ON-EVENT: a function of three arguments, called on the thread that ran the
  tick, outside the supervisor's lock, once for each event, in order when
  one thread ticks (two threads ticking at once may deliver in either
  order):
  (:WORKER-FAILURE NAME CRITICAL?) when a generation ended without a
  cancellation, or a stall was found; then (:WORKER-TERMINAL NAME CRITICAL?)
  when the worker reached a terminal condition. A stall that ends in a
  terminal condition is one :WORKER-FAILURE, at the stall, then one
  :WORKER-TERMINAL. It must not call back into this supervisor's
  START-SUPERVISOR! or STOP-SUPERVISOR!. An ERROR it signals propagates.
  *WORKER-EVENT-REASON* is bound to the event's reason during the call.
- AUTONOMOUS?: when true, START-SUPERVISOR! also starts a thread that calls
  SUPERVISOR-TICK! every SUPERVISOR-TICK-MS of the declared thresholds, in
  real time. When false nothing ticks unless the caller does: tests.

A wrong type for any argument, or two declarations of one name, is a
TYPE-ERROR."
  (check-type declarations list)
  (dolist (declaration declarations)
    (check-type declaration worker-declaration))
  (let ((names (mapcar #'worker-declaration-name declarations)))
    (unless (= (length names) (length (remove-duplicates names :test #'string=)))
      (error 'type-error :datum names :expected-type '(distinct worker-names))))
  (check-type clock function)
  (check-type restart-max (integer 1))
  (check-type restart-window-seconds (integer 1))
  (check-type cancel-wait-ms (integer 1))
  (check-type jitter function)
  (check-type on-event function)
  (check-type autonomous? boolean)
  (%make-supervisor
   :slots (mapcar #'%make-slot declarations)
   :clock clock :restart-max restart-max :window-seconds restart-window-seconds
   :cancel-wait-ms cancel-wait-ms :jitter jitter :on-event on-event
   :autonomous? autonomous?
   :tick-seconds (/ (supervisor-tick-ms (mapcar #'worker-declaration-stall-threshold-ms
                                                declarations))
                    1000.0)))

(defun %run-worker-body! (generation function)
  "What a worker's thread runs: FUNCTION, called with the generation's
context, inside a boundary that handles ERROR only. However the body leaves,
by returning, by an ERROR or by anything else that unwinds, the end of the
generation is recorded, with its reason: :CANCELLED when its cancellation was
requested, else :EXITED for a return, :ERROR for an ERROR and :UNWOUND for
the rest. A condition that is not an ERROR is not handled here."
  (let ((context (%make-worker-context :name (%generation-name generation)
                                       :generation (%generation-number generation)
                                       :cell (%generation-cell generation)
                                       :record generation))
        (outcome :unwound))
    (unwind-protect
         (handler-case (progn (funcall function context)
                              (setf outcome :exited))
           (error () (setf outcome :error)))
      (let ((reason (if (worker-cancelled? context) :cancelled outcome)))
        (sb-thread:with-mutex ((%generation-lock generation))
          (setf (%generation-ended generation) reason))
        (sb-thread:signal-semaphore (%generation-wakeup generation)))))
  (values))

(defun %start-generation! (supervisor slot)
  "Start the next generation of the worker in SLOT on a thread of its own.
The caller holds the supervisor's lock."
  (let* ((declaration (%slot-declaration slot))
         (name (worker-declaration-name declaration))
         (number (1+ (%slot-generation-count slot)))
         (generation (%make-generation :name name :number number
                                       :clock (supervisor-clock supervisor)
                                       :wakeup (supervisor-wakeup supervisor)))
         (function (worker-declaration-function declaration)))
    (setf (%generation-thread generation)
          (sb-thread:make-thread (lambda () (%run-worker-body! generation function))
                                 :name (format nil "konbini worker ~A generation ~D"
                                               name number)))
    (setf (%slot-generation slot) generation
          (%slot-generation-count slot) number
          (%slot-phase slot) :live)
    generation))

(defun %generation-alive? (generation)
  (and generation
       (%generation-thread generation)
       (sb-thread:thread-alive-p (%generation-thread generation))
       t))

(defun %generation-snapshot (generation)
  "The fields a worker's thread writes, read together: the last heartbeat,
whether one was recorded, the last progress, the report and the end."
  (sb-thread:with-mutex ((%generation-lock generation))
    (list (%generation-last-heartbeat-ms generation)
          (%generation-heartbeat-recorded? generation)
          (%generation-last-progress-ms generation)
          (%generation-reported generation)
          (%generation-ended generation))))

(defun %failure-reason (ended)
  "The reason code of a generation that ENDED by itself."
  (if (eq ended :exited) :exited :error))

(defun start-supervisor! (supervisor context)
  "Start generation 1 of every worker, in declaration order, each on a
thread of its own, then wait until every readiness-critical worker has made
its initial report, and return no value (the initial-report rule). A
noncritical worker's report does not gate the return.

While it waits it calls CHECK-OPERATION! on CONTEXT at least every 50 ms of
real time, so OPERATION-ABORTED and OPERATION-DEADLINE-EXCEEDED propagate
(SVC-07). When a readiness-critical worker's generation ends before its
report, it signals WORKER-INITIAL-REPORT-FAILED (SVC-06). In every such
case the threads it started keep running until they are cancelled: the
caller follows with DRAIN-SUPERVISOR! and STOP-SUPERVISOR!.

A second call on one supervisor signals INVALID-LIFECYCLE-TRANSITION with
machine :SUPERVISOR; a supervisor is started once."
  (check-type supervisor supervisor)
  (check-type context operation-context)
  (let ((critical-generations
          (sb-thread:with-mutex ((supervisor-lock supervisor))
            (when (supervisor-started? supervisor)
              (error 'invalid-lifecycle-transition
                     :machine :supervisor :state :started :event :start-supervisor!))
            (setf (supervisor-started? supervisor) t)
            (cond ((supervisor-draining? supervisor)
                   ;; A drain came first: there is nothing to run.
                   (dolist (slot (supervisor-slots supervisor))
                     (setf (%slot-phase slot) :stopped))
                   '())
                  (t
                   (let ((started
                           (mapcar (lambda (slot)
                                     (let ((generation (%start-generation! supervisor slot)))
                                       (and (worker-declaration-critical?
                                             (%slot-declaration slot))
                                            (cons (worker-declaration-name
                                                   (%slot-declaration slot))
                                                  generation))))
                                   (supervisor-slots supervisor))))
                     (when (supervisor-autonomous? supervisor)
                       (setf (supervisor-ticker supervisor) (%start-ticker! supervisor)))
                     (remove nil started)))))))
    (%await-initial-reports! supervisor context critical-generations)))

(defun %start-ticker! (supervisor)
  "The thread of an autonomous supervisor: it ticks every tick period until
the supervisor's stop signal."
  (sb-thread:make-thread
   (lambda ()
     (loop
       (when (sb-thread:wait-on-semaphore (supervisor-ticker-stop supervisor)
                                          :timeout (supervisor-tick-seconds supervisor))
         (return))
       (supervisor-tick! supervisor)))
   :name "konbini supervisor ticker"))

(defun %await-initial-reports! (supervisor context pairs)
  "Wait until every generation in PAIRS, (NAME . GENERATION) of the critical
workers, has reported. Look at CONTEXT on every pass, at least every 50 ms."
  (serapeum:nlet wait ()
    (let ((pending (remove-if (lambda (pair)
                                (%generation-reported (cdr pair)))
                              pairs)))
      (unless (endp pending)
        (check-operation! context)
        (dolist (pair pending)
          (when (%generation-ended (cdr pair))
            (error 'worker-initial-report-failed :worker (car pair))))
        (sb-thread:wait-on-semaphore (supervisor-wakeup supervisor) :timeout 0.05)
        (wait))))
  (values))

(defun supervisor-tick! (supervisor)
  "One pass over the workers: for each, in declaration order, take a
SUPERVISION-STEP on what is seen now and carry it out. :REQUEST-CANCEL sets
that generation's cancellation cell. :START-GENERATION starts a new
generation, with a fresh context and cell, only when the previous thread is
dead. :TERMINAL and :STOP start nothing. Then ON-EVENT is called for what
happened, outside the lock. Two threads may call it at once: each event is
reported once. Return no value. Before START-SUPERVISOR! it does nothing."
  (check-type supervisor supervisor)
  (let ((events
          (sb-thread:with-mutex ((supervisor-lock supervisor))
            (if (supervisor-started? supervisor)
                (let ((now (funcall (supervisor-clock supervisor))))
                  (alexandria:mappend (lambda (slot) (%tick-slot! supervisor slot now))
                           (supervisor-slots supervisor)))
                '()))))
    (dolist (event events)
      (let ((*worker-event-reason* (first event)))
        (apply (supervisor-on-event supervisor) (rest event)))))
  (values))

(defun %tick-slot! (supervisor slot now)
  "Take one SUPERVISION-STEP for the worker in SLOT at NOW and carry it out.
Return the events it gives rise to, in order, each (REASON EVENT NAME
CRITICAL?). The caller holds the supervisor's lock."
  (let* ((declaration (%slot-declaration slot))
         (name (worker-declaration-name declaration))
         (critical? (worker-declaration-critical? declaration))
         (generation (%slot-generation slot))
         (phase (%slot-phase slot))
         (alive? (%generation-alive? generation))
         (draining? (supervisor-draining? supervisor)))
    (if (or (member phase '(:unstarted :terminal :stopped))
            ;; A drain asked the live thread to end; it is not watched now.
            (and draining? (eq phase :live) alive?))
        '()
        (let* ((snapshot (%generation-snapshot generation))
               (cancel-requested-ms (%generation-cancel-requested-ms generation))
               (answer (supervision-step
                        (list :phase phase
                              :thread-alive? alive?
                              :reported? (and (fourth snapshot) t)
                              :last-heartbeat-ms (first snapshot)
                              :stall-threshold-ms (worker-declaration-stall-threshold-ms
                                                   declaration)
                              :cancel-requested-ms cancel-requested-ms
                              :restart-times (%slot-restart-times slot)
                              :restart-due-ms (%slot-restart-due-ms slot))
                        now
                        :restart-max (supervisor-restart-max supervisor)
                        :window-seconds (supervisor-window-seconds supervisor)
                        :cancel-wait-ms (supervisor-cancel-wait-ms supervisor)
                        :jitter (if (and (eq phase :live) (not alive?))
                                    (funcall (supervisor-jitter supervisor))
                                    0)
                        :replacement-inhibited? draining?)))
          (ecase (first answer)
            (:none '())
            (:request-cancel
             (%request-cancel! (%generation-cell generation) :stall)
             (setf (%generation-cancel-requested-ms generation) now)
             (list (list :stalled :worker-failure name critical?)))
            (:start-generation
             (setf (%slot-restart-times slot) (cons now (%slot-restart-times slot)))
             (%start-generation! supervisor slot)
             '())
            (:schedule-restart
             (setf (%slot-phase slot) :waiting
                   (%slot-restart-due-ms slot) (second answer)
                   (%slot-reason slot) (if cancel-requested-ms
                                           :stalled
                                           (%failure-reason (fifth snapshot))))
             ;; A stall was reported when it was found.
             (if cancel-requested-ms
                 '()
                 (list (list (%slot-reason slot) :worker-failure name critical?))))
            (:terminal
             (setf (%slot-phase slot) :terminal
                   (%slot-reason slot) (second answer))
             (let ((terminal (list (second answer) :worker-terminal name critical?)))
               (if cancel-requested-ms
                   (list terminal)
                   (list (list (%failure-reason (fifth snapshot)) :worker-failure name critical?)
                         terminal))))
            (:stop
             (setf (%slot-phase slot) :stopped)
             '()))))))

(defun drain-supervisor! (supervisor)
  "Request the cancellation of every live generation and inhibit every
replacement from now on (SVC-09). It does not wait and returns no value. A
generation that ends after it is :STOPPED, not a failure, and no event is
reported for it. Safe before START-SUPERVISOR!, and more than once."
  (check-type supervisor supervisor)
  (sb-thread:with-mutex ((supervisor-lock supervisor))
    (setf (supervisor-draining? supervisor) t)
    (dolist (slot (supervisor-slots supervisor))
      (let ((generation (%slot-generation slot)))
        (when (%generation-alive? generation)
          (%request-cancel! (%generation-cell generation) :drain)))))
  (values))

(defun stop-supervisor! (supervisor context)
  "DRAIN-SUPERVISOR!, stop the ticking thread if there is one, and wait, at
most to CONTEXT's deadline on its clock (looked at at least every 50 ms of
real time), for every worker thread to end. Return the names of the workers
whose threads are still alive, in declaration order: empty when all ended.
No thread is interrupted or destroyed (SVC-16). It does not look at the
context's shutdown request. Safe before START-SUPERVISOR!, and more than
once."
  (check-type supervisor supervisor)
  (check-type context operation-context)
  (drain-supervisor! supervisor)
  (let ((ticker (sb-thread:with-mutex ((supervisor-lock supervisor))
                  (shiftf (supervisor-ticker supervisor) nil))))
    (when ticker
      (sb-thread:signal-semaphore (supervisor-ticker-stop supervisor))
      (sb-thread:join-thread ticker :default nil
                                    :timeout (max 0.05 (/ (operation-remaining-ms context)
                                                          1000.0)))))
  (serapeum:nlet wait ()
    (let ((alive (%alive-worker-names supervisor)))
      (cond ((endp alive) '())
            ((zerop (operation-remaining-ms context)) alive)
            (t (sb-thread:wait-on-semaphore (supervisor-wakeup supervisor) :timeout 0.05)
               (wait))))))

(defun %alive-worker-names (supervisor)
  "The names of the workers whose current thread is alive, in declaration
order."
  (sb-thread:with-mutex ((supervisor-lock supervisor))
    (mapcan (lambda (slot)
              (and (%generation-alive? (%slot-generation slot))
                   (list (worker-declaration-name (%slot-declaration slot)))))
            (supervisor-slots supervisor))))

(defun supervisor-observations (supervisor)
  "A fresh list of WORKER-OBSERVATIONs, one for each declared worker, in
declaration order, as of the supervisor's clock now. Before
START-SUPERVISOR! each is :STARTING with generation 0."
  (check-type supervisor supervisor)
  (sb-thread:with-mutex ((supervisor-lock supervisor))
    (let ((now (funcall (supervisor-clock supervisor))))
      (mapcar (lambda (slot) (%observe-slot supervisor slot now))
              (supervisor-slots supervisor)))))

(defun %observe-slot (supervisor slot now)
  "The WORKER-OBSERVATION of the worker in SLOT at NOW. The caller holds the
supervisor's lock."
  (let* ((declaration (%slot-declaration slot))
         (generation (%slot-generation slot))
         (alive? (%generation-alive? generation))
         (draining? (supervisor-draining? supervisor))
         (snapshot (if generation (%generation-snapshot generation) (list 0 nil nil nil nil)))
         (cancel-requested-ms (and generation (%generation-cancel-requested-ms generation))))
    (destructuring-bind (heartbeat-ms heartbeat? progress-ms reported ended) snapshot
      (multiple-value-bind (state reason)
          (ecase (%slot-phase slot)
            (:unstarted (values :starting nil))
            (:terminal (values :terminal (%slot-reason slot)))
            (:stopped (values :stopped nil))
            (:waiting (if draining?
                          (values :stopped nil)
                          (values :failed (%slot-reason slot))))
            (:live
             (cond (alive?
                    (cond ((or cancel-requested-ms
                               (heartbeat-stalled? heartbeat-ms now
                                                   (worker-declaration-stall-threshold-ms
                                                    declaration)))
                           (values :stalled :stalled))
                          ((null reported) (values :starting nil))
                          (t (values reported nil))))
                   (draining? (values :stopped nil))
                   (cancel-requested-ms (values :failed :stalled))
                   (t (values :failed (%failure-reason ended))))))
        (%make-worker-observation
         :name (worker-declaration-name declaration)
         :critical? (worker-declaration-critical? declaration)
         :state state
         :generation (if generation (%generation-number generation) 0)
         :restarts (length (%slot-restart-times slot))
         :reason reason
         :thread-alive? (and alive? t)
         :heartbeat-age-ms (and heartbeat? (- now heartbeat-ms))
         :progress-age-ms (and progress-ms (- now progress-ms)))))))

(defun supervisor-health (supervisor)
  "The HEALTH of the worker set now: READY? unless a readiness-critical
worker is not :IDLE or :RUNNING; DEGRADED? when a noncritical one is not.
REASONS holds :CRITICAL-WORKER-UNHEALTHY and :NONCRITICAL-WORKER-UNHEALTHY
as they apply."
  (let* ((observations (supervisor-observations supervisor))
         (unhealthy (remove-if (lambda (observation)
                                 (member (worker-observation-state observation)
                                         '(:idle :running)))
                               observations))
         (critical-unhealthy? (some #'worker-observation-critical? unhealthy))
         (noncritical-unhealthy? (notevery #'worker-observation-critical? unhealthy)))
    (make-health :ready? (not critical-unhealthy?)
                 :degraded? noncritical-unhealthy?
                 :reasons (append (and critical-unhealthy? '(:critical-worker-unhealthy))
                                  (and noncritical-unhealthy?
                                       '(:noncritical-worker-unhealthy))))))
