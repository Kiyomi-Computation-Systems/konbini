(in-package #:konbini.service.koseki)

;;;; The service value and its lifecycle (ADR 0007). It has no worker yet.

(defclass koseki ()
  ((name :initarg :name :reader %name)
   (configuration :initarg :configuration :reader %configuration)
   (clock :initarg :clock :reader %clock)
   (random-octets :initarg :random-octets :reader %random-octets)
   (pool :initform nil :reader koseki-pool :writer %set-pool!)
   (probe :initform nil :reader %probe :writer %set-probe!)
   (password-hasher :initform nil :reader koseki-password-hasher)
   (dummy-phc :initform nil :reader koseki-dummy-phc)
   (blocklist :initform nil :reader koseki-blocklist)
   (attempt-budget :initform nil :reader koseki-attempt-budget)
   (verifier-keys :initform nil :reader koseki-verifier-keys))
  (:documentation "The accounts service. Everything below the random source is set while it is
started and NIL otherwise. CONFIGURATION is its slice, whose secrets are handles."))

(defmethod describe-object ((service koseki) stream)
  "As PRINT-OBJECT: the default description would show the dummy hash."
  (format stream "~&~S~%" service))

(defun %setting (service suffix)
  "The value of the key of SERVICE that ends in SUFFIX. The key is not an optional one."
  (%slice-value (%configuration service) (concatenate 'string (%name service) "." suffix)))

(defun %needed-keys (name)
  "The keys that every slice of the service NAME holds: the four of its database, which the
application declares, and those of KOSEKI-DECLARATIONS that are not optional."
  (append (mapcar (lambda (suffix) (concatenate 'string name ".database." suffix))
                  '("path" "pool-size" "checkout-timeout-ms" "readiness-timeout-ms"))
          (mapcar #'declaration-key
                  (remove :optional (koseki-declarations name) :key #'declaration-default-kind))))

(defun make-koseki-service (&key name configuration clock random-octets &allow-other-keys)
  "The service named NAME from CONFIGURATION, the slice of its keys as the application makes
it: a list of (KEY . VALUE) pairs. CLOCK is the monotonic clock, a function that returns
milliseconds, and RANDOM-OCTETS the random source, a function of a count. It has no side effect:
no file, connection or thread, no foreign library and no secret revealed."
  (%require-unprinted name 'string)
  (%require-unprinted configuration 'list)
  (%require-unprinted clock 'function)
  (%require-unprinted random-octets 'function)
  (dolist (key (%needed-keys name))
    (%slice-value configuration key))
  (make-instance 'koseki :name name :configuration (copy-alist configuration)
                         :clock clock :random-octets random-octets))

(defmethod preflight-service! ((service koseki) context)
  "Require verifier keys that go together (KEY-04), then a database at the current migration
history. The connection is a :VERIFIER: it
creates nothing where the database is absent, and never changes the main file, since it moves
nothing out of the write-ahead log. It may leave an empty -wal and a -shm beside the file."
  (check-operation! context)
  (configured-verifier-keys (%name service) (%configuration service))
  (check-operation! context)
  (let ((connection (open-connection! (%setting service "database.path") :verifier)))
    (unwind-protect
         (let ((state (database-history-state connection (koseki-registry))))
           (unless (eq :current state)
             (error 'koseki-history-not-current :state state)))
      (close-connection! connection)))
  (values))

(defun %hold! (service ledger slot kind value)
  "Set SLOT of SERVICE to VALUE until the handle of KIND, recorded on LEDGER here, is released."
  (setf (slot-value service slot) value)
  (record-handle! ledger kind (lambda () (setf (slot-value service slot) nil))))

(defun %start-hashing! (service context ledger)
  "The steps of a start that need no database. Each thing they make is in memory, and nothing
closes libargon2: another service of the process may be inside it."
  (check-operation! context)
  (%hold! service ledger 'verifier-keys :verifier-keys
          (configured-verifier-keys (%name service) (%configuration service)))
  (check-operation! context)
  (let ((argon2 (open-argon2!)))
    (check-operation! context)
    ;; its file was read when the configuration was assembled: a missing or too large one refuses
    ;; that, by the name of the key
    (%hold! service ledger 'blocklist :blocklist
            (make-blocklist (%secret-of (%setting service "password-blocklist-ref"))))
    (check-operation! context)
    (%hold! service ledger 'password-hasher :password-hasher
            (make-password-hasher argon2 :random-octets (%random-octets service)
                                         :slots (%setting service "auth.max-concurrent-hashes")
                                         :wait-ms (%setting service "auth.hash-wait-ms"))))
  (check-operation! context)
  (%hold! service ledger 'dummy-phc :dummy-phc
          (with-hash-slot (slot (koseki-password-hasher service)) (make-dummy-phc slot)))
  (check-operation! context)
  (%hold! service ledger 'attempt-budget :attempt-budget
          (make-attempt-budget
           :clock (%clock service)
           :pair-limit (%setting service "auth.max-failures-per-login-and-client")
           :client-limit (%setting service "auth.max-failures-per-client")
           :window-ms (* 1000 (%setting service "auth.window-seconds"))
           :max-entries (%setting service "auth.max-tracked-keys"))))

(defmethod start-service! ((service koseki) context ledger)
  "Make what signs in and what checks a credential, then open the request pool, then the
readiness probe. The context is checked before each step."
  (%start-hashing! service context ledger)
  (check-operation! context)
  (let ((pool (make-pool! (%setting service "database.path")
                          (%setting service "database.pool-size")
                          (%setting service "database.checkout-timeout-ms"))))
    (%set-pool! pool service)
    (record-handle! ledger :request-pool
                    (lambda ()
                      (%set-pool! nil service)
                      (close-pool! pool))))
  (check-operation! context)
  (let ((probe (open-readiness-probe! (%setting service "database.path"))))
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
        (limit-ms (%setting service "database.readiness-timeout-ms")))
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
