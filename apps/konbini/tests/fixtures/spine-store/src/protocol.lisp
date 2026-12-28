(in-package #:konbini.service.spine-store)

;;;; The lifecycle protocol (ADR 0007, "Lifecycle protocol and states").

(defun %require-current-history! (path registry)
  "Open a :VERIFIER connection on PATH, which never creates the file, require
the history to be current against REGISTRY, and close the connection on
every path."
  (let ((connection (konbini.lib.sqlite:open-connection! path :verifier)))
    (unwind-protect
         (let ((state (konbini.lib.sqlite:database-history-state
                       connection registry)))
           (unless (eq state :current)
             (error 'spine-store-history-not-current :state state)))
      (konbini.lib.sqlite:close-connection! connection))))

(defmethod konbini.lib.lifecycle:preflight-service! ((store spine-store) context)
  (konbini.lib.lifecycle:check-operation! context)
  (%fail-at! store "preflight")
  (%require-current-history! (%store-path store) (%store-registry store))
  (values))

(defun %release-pool! (store pool)
  "Close POOL and clear STORE's slot, then signal the fault of the release
step when it was asked for."
  (setf (spine-store-pool store) nil)
  (konbini.lib.sqlite:close-pool! pool)
  (%fail-at! store "release"))

(defun %release-probe! (store probe)
  "Close PROBE and clear STORE's slot."
  (setf (%store-probe store) nil)
  (konbini.lib.sqlite:close-readiness-probe! probe))

(defun close-left-handles! (store)
  "Release what STORE still holds after a stop that ran past its deadline,
which releases nothing: stop the supervisor and wait up to ten seconds for
its workers' threads to end, then close the pool and the readiness probe.
HANDLE-STILL-HELD when a worker's thread is still alive then; nothing is
closed beneath it. A test calls this once nothing keeps a worker from
ending. Return no value."
  (check-type store spine-store)
  (let ((supervisor (%store-supervisor store))
        (clock (%store-clock store)))
    (when supervisor
      (when (konbini.lib.lifecycle:stop-supervisor!
             supervisor
             (konbini.lib.lifecycle:make-operation-context
              :deadline-ms (+ (funcall clock) 10000) :clock clock))
        (error 'konbini.lib.lifecycle:handle-still-held))
      (setf (%store-supervisor store) nil)))
  (let ((pool (spine-store-pool store)))
    (when pool
      (setf (spine-store-pool store) nil)
      (konbini.lib.sqlite:close-pool! pool)))
  (let ((probe (%store-probe store)))
    (when probe
      (%release-probe! store probe)))
  (values))

(defun %hold! (store context)
  "Wait the store's hold-start time in slices of at most 10 ms, checking the
operation before each slice, so an abort or a deadline ends the wait."
  (serapeum:nlet wait ((remaining (%store-hold-start-ms store)))
    (when (plusp remaining)
      (konbini.lib.lifecycle:check-operation! context)
      (let ((slice (min 10 remaining)))
        (sleep (/ slice 1000))
        (wait (- remaining slice))))))

(defmethod konbini.lib.lifecycle:start-service! ((store spine-store) context ledger)
  (konbini.lib.lifecycle:check-operation! context)
  (let ((pool (konbini.lib.sqlite:make-pool! (%store-path store) (%store-pool-size store)
                                             (%store-checkout-timeout-ms store))))
    (setf (spine-store-pool store) pool)
    (konbini.lib.lifecycle:record-handle! ledger :request-pool
                                          (lambda () (%release-pool! store pool))))
  (%hold! store context)
  (konbini.lib.lifecycle:check-operation! context)
  (%fail-at! store "start")
  (let ((probe (konbini.lib.sqlite:open-readiness-probe! (%store-path store))))
    (setf (%store-probe store) probe)
    (konbini.lib.lifecycle:record-handle! ledger :readiness-probe
                                          (lambda () (%release-probe! store probe))))
  (konbini.lib.lifecycle:check-operation! context)
  ;; The worker last (SVC-04). The handle is recorded before the start, so a
  ;; start that fails after a thread began still leaves it to be released.
  (let ((supervisor (%make-store-supervisor store)))
    (setf (%store-supervisor store) supervisor)
    (konbini.lib.lifecycle:record-handle! ledger :worker
                                          (lambda () (%release-worker! store supervisor)))
    (konbini.lib.lifecycle:start-supervisor! supervisor context))
  (values))

(defmethod konbini.lib.lifecycle:service-health ((store spine-store) &optional context)
  (%store-health store
                 (if context
                     (konbini.lib.lifecycle:operation-remaining-ms context)
                     (%store-readiness-timeout-ms store))))

(defun %with-pool-losses (pool health)
  "HEALTH, degraded with the reason :POOL-SHRUNKEN besides when it is ready and
POOL has lost a connection, which it never replaces."
  (if (and (konbini.lib.lifecycle:health-ready? health)
           (plusp (konbini.lib.sqlite:pool-lost-count pool)))
      (konbini.lib.lifecycle:make-health
       :ready? t :degraded? t
       :reasons (append (konbini.lib.lifecycle:health-reasons health) '(:pool-shrunken)))
      health))

(defun %store-health (store budget-ms)
  "The HEALTH of STORE, decided within BUDGET-MS milliseconds, what is left of
the application's readiness budget, and within the store's own readiness
timeout, whichever is less (ADR 0007, \"Liveness, readiness, and
degradation\")."
  (let ((pool (spine-store-pool store))
        (probe (%store-probe store)))
    (cond ((string= (%store-fail-step store) "health")
           (konbini.lib.lifecycle:make-health :reasons '(:fault)))
          ((or (null pool) (null probe))
           (konbini.lib.lifecycle:make-health :reasons '(:not-started)))
          (t (let ((answer (konbini.lib.sqlite:check-database-readiness
                            pool probe budget-ms
                            (%store-readiness-timeout-ms store)))
                   (supervisor (%store-supervisor store)))
               (cond ((not (eq answer :ready))
                      (konbini.lib.lifecycle:make-health :reasons (list answer)))
                     ;; The database answers: the workers decide the rest, and a
                     ;; pool that has lost a connection adds to it.
                     (t (%with-pool-losses
                         pool
                         (if supervisor
                             (konbini.lib.lifecycle:supervisor-health supervisor)
                             (konbini.lib.lifecycle:make-health :ready? t))))))))))

(defmethod konbini.lib.lifecycle:drain-service! ((store spine-store))
  ;; The worker is cancelled before a fault a test asked for: a failed drain
  ;; must not leave a worker that nothing will ever cancel.
  (let ((supervisor (%store-supervisor store)))
    (when supervisor
      (konbini.lib.lifecycle:drain-supervisor! supervisor)))
  (%fail-at! store "drain")
  (setf (%store-draining? store) t)
  (values))

(defmethod konbini.lib.lifecycle:stop-service! ((store spine-store) context)
  ;; Wait for the worker, at most to the deadline, before a fault a test
  ;; asked for. A thread still alive then is left alone: the :WORKER handle
  ;; refuses its release.
  (let ((supervisor (%store-supervisor store)))
    (when supervisor
      (konbini.lib.lifecycle:stop-supervisor! supervisor context)))
  (%fail-at! store "stop")
  (values))
