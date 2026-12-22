(in-package #:konbini.service.spine-store)

;;;; The lifecycle protocol (ADR 0007, "Lifecycle protocol and states").

(defun %require-current-history! (path)
  "Open a :VERIFIER connection on PATH, which never creates the file, require
the history to be current against the registry, and close the connection on
every path."
  (let ((connection (konbini.lib.sqlite:open-connection! path :verifier)))
    (unwind-protect
         (let ((state (konbini.lib.sqlite:database-history-state
                       connection (spine-store-registry))))
           (unless (eq state :current)
             (error 'spine-store-history-not-current :state state)))
      (konbini.lib.sqlite:close-connection! connection))))

(defmethod konbini.lib.lifecycle:preflight-service! ((store spine-store) context)
  (konbini.lib.lifecycle:check-operation! context)
  (%fail-at! store "preflight")
  (%require-current-history! (%store-path store))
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
  (values))

(defmethod konbini.lib.lifecycle:service-health ((store spine-store))
  (%store-health store))

(defun %store-health (store)
  "The HEALTH of STORE."
  (let ((pool (spine-store-pool store))
        (probe (%store-probe store)))
    (cond ((string= (%store-fail-step store) "health")
           (konbini.lib.lifecycle:make-health :reasons '(:fault)))
          ((or (null pool) (null probe))
           (konbini.lib.lifecycle:make-health :reasons '(:not-started)))
          (t (let ((answer (konbini.lib.sqlite:check-database-readiness
                            pool probe (%store-readiness-timeout-ms store)
                            (%store-readiness-timeout-ms store))))
               (if (eq answer :ready)
                   (konbini.lib.lifecycle:make-health :ready? t)
                   (konbini.lib.lifecycle:make-health :reasons (list answer))))))))

(defmethod konbini.lib.lifecycle:drain-service! ((store spine-store))
  (%fail-at! store "drain")
  (setf (%store-draining? store) t)
  (values))

(defmethod konbini.lib.lifecycle:stop-service! ((store spine-store) context)
  (declare (ignore context))
  (%fail-at! store "stop")
  (values))
