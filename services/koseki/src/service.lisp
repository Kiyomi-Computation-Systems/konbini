(in-package #:konbini.service.koseki)

;;;; The service value and its lifecycle (ADR 0007). It has no worker yet.

(defclass koseki ()
  ((path :initarg :path :reader %path)
   (pool-size :initarg :pool-size :reader %pool-size)
   (checkout-timeout-ms :initarg :checkout-timeout-ms :reader %checkout-timeout-ms)
   (readiness-timeout-ms :initarg :readiness-timeout-ms :reader %readiness-timeout-ms)
   (pool :initform nil :reader koseki-pool :writer %set-pool!)
   (probe :initform nil :reader %probe :writer %set-probe!))
  (:documentation "The accounts service. The request pool and the readiness probe are set
while it is started and NIL otherwise."))

(defun %slice-value (slice key)
  "The value of KEY in SLICE, a list of (KEY . VALUE) pairs, which must hold it. The error
names the keys and no value."
  (let ((entry (assoc key slice :test #'string=)))
    (unless entry
      (error 'type-error :datum (mapcar #'car slice)
                         :expected-type `(cons (eql ,key) list)))
    (cdr entry)))

(defun make-koseki-service (&key name configuration &allow-other-keys)
  "The service named NAME from CONFIGURATION, the slice of its keys as the application makes
it: a list of (KEY . VALUE) pairs. It has no side effect: no file, connection or thread."
  (check-type name string)
  (check-type configuration list)
  (flet ((value (suffix)
           (%slice-value configuration (concatenate 'string name suffix))))
    (make-instance 'koseki
                   :path (value ".database.path")
                   :pool-size (value ".database.pool-size")
                   :checkout-timeout-ms (value ".database.checkout-timeout-ms")
                   :readiness-timeout-ms (value ".database.readiness-timeout-ms"))))

(defmethod preflight-service! ((service koseki) context)
  "Require a database at the current migration history. The connection is a :VERIFIER: it
creates nothing where the database is absent, and never changes the main file, since it moves
nothing out of the write-ahead log. It may leave an empty -wal and a -shm beside the file."
  (check-operation! context)
  (let ((connection (open-connection! (%path service) :verifier)))
    (unwind-protect
         (let ((state (database-history-state connection (koseki-registry))))
           (unless (eq :current state)
             (error 'koseki-history-not-current :state state)))
      (close-connection! connection)))
  (values))

(defmethod start-service! ((service koseki) context ledger)
  "Open the request pool, then the readiness probe."
  (check-operation! context)
  (let ((pool (make-pool! (%path service) (%pool-size service) (%checkout-timeout-ms service))))
    (%set-pool! pool service)
    (record-handle! ledger :request-pool
                    (lambda ()
                      (%set-pool! nil service)
                      (close-pool! pool))))
  (check-operation! context)
  (let ((probe (open-readiness-probe! (%path service))))
    (%set-probe! probe service)
    (record-handle! ledger :readiness-probe
                    (lambda ()
                      (%set-probe! nil service)
                      (close-readiness-probe! probe))))
  (values))

(defmethod service-health ((service koseki) &optional context)
  "Ready when the database answers within the budget. A pool never replaces a connection it
lost, so a service with one is degraded."
  (let ((pool (koseki-pool service))
        (probe (%probe service))
        (limit-ms (%readiness-timeout-ms service)))
    (if (and pool probe)
        (let ((answer (check-database-readiness
                       pool probe
                       (if context (operation-remaining-ms context) limit-ms)
                       limit-ms)))
          (cond ((not (eq :ready answer)) (make-health :reasons (list answer)))
                ((plusp (pool-lost-count pool))
                 (make-health :ready? t :degraded? t :reasons '(:pool-shrunken)))
                (t (make-health :ready? t))))
        (make-health :reasons '(:not-started)))))

(defmethod drain-service! ((service koseki))
  "Nothing: there is no worker and no claim gate."
  (values))

(defmethod stop-service! ((service koseki) context)
  "Nothing: there is no supervisor, and the caller releases the recorded handles."
  (declare (ignore context))
  (values))
