(in-package #:konbini.service.spine-store)

;;;; The store's worker, the note keeper (ADR 0007, "Workers and
;;;; supervision"): one supervised worker with a connection of its own, a
;;;; heartbeat on every iteration, a declared stall threshold, and faults a
;;;; test asks for with the test.worker-* keys.

(alexandria:define-constant +note-keeper-name+ "note-keeper" :test #'string=
  :documentation "The name of the store's worker.")

(alexandria:define-constant +note-keeper-stall-threshold-seconds+ 2
  :documentation "The stall threshold the store declares for its worker. One
iteration is one bounded read and a wait of 20 ms, far below it.")

(defun spine-store-stall-thresholds-seconds ()
  "The stall thresholds of the store's workers, in seconds, for its service
spec: one worker."
  (list +note-keeper-stall-threshold-seconds+))

(defun %worker-faulty? (store context)
  "True when this generation is one the test asked to be faulty: every
generation when test.worker-fault-generations is 0, else the first that
many."
  (let ((generations (%store-worker-fault-generations store)))
    (or (zerop generations)
        (<= (konbini.lib.lifecycle:worker-context-generation context) generations))))

(defun %exhaust-the-stack (depth)
  "Recurse without end and not in tail position: a STORAGE-CONDITION."
  (1+ (%exhaust-the-stack (1+ depth))))

(defun %exhaust-the-heap (kept)
  "Allocate large arrays and keep every one, without end: the heap is
exhausted. KEPT is the list so far."
  (%exhaust-the-heap (cons (make-array 10000000 :initial-element 0) kept)))

(defun %wait-for-cancellation (context)
  "Wait, without a heartbeat, until the generation is cancelled."
  (serapeum:nlet wait ()
    (unless (konbini.lib.lifecycle:worker-cancelled? context)
      (sleep 0.02)
      (wait))))

(defun %act-on-fault! (store context fault)
  "What a faulty generation does after its report for FAULT. It returns only
for the faults that end the generation by returning."
  (alexandria:eswitch (fault :test #'string=)
    ("error-after-report" (error 'spine-store-fault :step "worker"))
    ("exit" nil)
    ("stall" (%wait-for-cancellation context))
    ("stall-ignoring-cancel"
     ;; Stuck in a wait that does not look at the cancellation: only the
     ;; test's RELEASE-STUCK-WORKER! ends it.
     (sb-thread:wait-on-semaphore (%store-worker-release store)))
    ("storage" (%exhaust-the-stack 0))
    ("heap" (%exhaust-the-heap '()))))

(defun %keep-notes! (store context connection &key (until (constantly nil)))
  "The worker's loop: a heartbeat, one bounded read through its own
connection, progress when the count changed, a look at the cancellation,
and a short wait. It returns when the generation is cancelled, or when
UNTIL, a function of no arguments, answers true."
  (serapeum:nlet next ((seen nil))
    (konbini.lib.lifecycle:worker-heartbeat! context)
    (unless (or (konbini.lib.lifecycle:worker-cancelled? context) (funcall until))
      (let ((count (konbini.lib.sqlite:query-value connection "SELECT count(*) FROM notes")))
        (unless (eql count seen)
          (setf (%store-worker-seen-count store) count)
          (konbini.lib.lifecycle:worker-progress! context))
        (sleep 0.02)
        (next count)))))

(defun %note-keeper-body (store)
  "The body of the store's worker for STORE: a function of the generation's
context. It opens its own :WORKER connection and closes it however it
leaves."
  (lambda (context)
    (let ((fault (%store-worker-fault store))
          (faulty? (%worker-faulty? store context)))
      (when (and faulty? (string= fault "error-before-report"))
        (error 'spine-store-fault :step "worker"))
      (let ((connection (konbini.lib.sqlite:open-connection! (%store-path store) :worker)))
        (unwind-protect
             (progn
               (konbini.lib.lifecycle:worker-report! context :idle)
               (cond ((not (and faulty? (string/= fault "none")))
                      (%keep-notes! store context connection))
                     (t
                      ;; An unarmed fault waits, working, for ARM-WORKER-FAULT!.
                      (%keep-notes! store context connection
                                    :until (lambda () (%store-worker-fault-armed? store)))
                      ;; The fault that ignores the cancellation acts even
                      ;; when the cancellation came first: a stop that races
                      ;; the worker's start still finds it stuck.
                      (when (or (string= fault "stall-ignoring-cancel")
                                (not (konbini.lib.lifecycle:worker-cancelled? context)))
                        ;; Only the worker's thread writes the count, after
                        ;; its last heartbeat before the fault.
                        (incf (%store-worker-faults-reached store))
                        (%act-on-fault! store context fault)))))
          (konbini.lib.sqlite:close-connection! connection))))))

(defun spine-store-worker-event-function (store)
  "The function STORE gives its supervisor as ON-EVENT, of (EVENT NAME
CRITICAL?): the application's reporter, or, when test.report-fault is true,
a function that signals SPINE-STORE-FAULT with step \"report\" instead."
  (check-type store spine-store)
  (if (%store-report-fault? store)
      (lambda (event name critical?)
        (declare (ignore event name critical?))
        (error 'spine-store-fault :step "report"))
      (%store-report-worker-event store)))

(defun %make-store-supervisor (store)
  "A supervisor for STORE's one worker, from what the application gave the
store's constructor."
  (let ((settings (%store-worker-settings store)))
    (konbini.lib.lifecycle:make-supervisor
     (list (konbini.lib.lifecycle:make-worker-declaration
            :name +note-keeper-name+
            :critical? (%store-worker-critical? store)
            :stall-threshold-ms (* 1000 +note-keeper-stall-threshold-seconds+)
            :function (%note-keeper-body store)))
     :clock (%store-clock store)
     :restart-max (getf settings :restart-max)
     :restart-window-seconds (getf settings :restart-window-seconds)
     :cancel-wait-ms (getf settings :cancel-wait-ms)
     :jitter (%store-jitter store)
     :on-event (spine-store-worker-event-function store))))

(defun %release-worker! (store supervisor)
  "The release of the ledger's :WORKER handle: stop SUPERVISOR without
waiting, so that no replacement starts from now on and its ticking thread
ends, whether or not a drain and a stop came first (the ledger of a failed
start is released before either). The worker closes its own connection when
its thread ends, so there is nothing to close here: while a worker thread is
alive the release refuses (HANDLE-STILL-HELD), the store keeps its
supervisor, and no connection is closed beneath a live worker."
  (let ((alive (konbini.lib.lifecycle:stop-supervisor!
                supervisor
                ;; A deadline already passed: the stop only looks.
                (konbini.lib.lifecycle:make-operation-context
                 :deadline-ms 0 :clock (constantly 0)))))
    (when alive
      (error 'konbini.lib.lifecycle:handle-still-held))
    (setf (%store-supervisor store) nil)
    (values)))

(defun spine-store-worker-observations (store)
  "The observations of STORE's workers, as SUPERVISOR-OBSERVATIONS gives
them; empty when the store has no supervisor."
  (check-type store spine-store)
  (let ((supervisor (%store-supervisor store)))
    (if supervisor
        (konbini.lib.lifecycle:supervisor-observations supervisor)
        '())))

(defun spine-store-worker-seen-count (store)
  "The number of notes the worker last read through its own connection, or
NIL before its first read."
  (check-type store spine-store)
  (%store-worker-seen-count store))

(defun spine-store-worker-faults-reached (store)
  "The number of generations of STORE's worker that have begun to act on
their fault. A generation that has is past its last heartbeat before the
fault, so a test with its own clock waits for it before it moves the clock:
a heartbeat stamped after the move would hide a stall."
  (check-type store spine-store)
  (%store-worker-faults-reached store))

(defun arm-worker-fault! (store)
  "Arm STORE's worker fault: a faulty generation that was working acts on
it now, and so does every later faulty generation after its report. Return
no value."
  (check-type store spine-store)
  (setf (%store-worker-fault-armed? store) t)
  (values))

(defun release-stuck-worker! (store)
  "Let a generation stuck by the stall-ignoring-cancel fault go on, so its
thread can end. A test calls it before it finishes. Return no value."
  (check-type store spine-store)
  (sb-thread:signal-semaphore (%store-worker-release store) 100)
  (values))
