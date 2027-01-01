(in-package #:konbini.service.koseki)

;;;; The service value and its lifecycle (ADR 0007). Its two workers are in maintenance-worker.lisp and
;;;; deletion-worker.lisp.

(defclass koseki ()
  ((name :initarg :name :reader %name)
   (configuration :initarg :configuration :reader %configuration)
   (clock :initarg :clock :reader %clock)
   (random-octets :initarg :random-octets :reader %random-octets)
   (wall-clock :initarg :wall-clock :reader %wall-clock)
   (log-event :initarg :log-event :reader %log-event)
   (worker-settings :initarg :worker-settings :reader %worker-settings)
   (jitter :initarg :jitter :reader %jitter)
   (report-worker-event :initarg :report-worker-event :reader %report-worker-event)
   (claims-open? :initarg :claims-open? :reader %claims-open?)
   (process-generation :initarg :process-generation :reader %process-generation)
   (deletion-participants :initarg :deletion-participants :reader service-deletion-participants)
   (purge-participant :initarg :purge-participant :reader %purge-participant)
   (pool :initform nil :reader koseki-pool :writer %set-pool!)
   (probe :initform nil :reader %probe :writer %set-probe!)
   (password-hasher :initform nil :reader koseki-password-hasher)
   (dummy-phc :initform nil :reader koseki-dummy-phc)
   (blocklist :initform nil :reader koseki-blocklist)
   (attempt-budget :initform nil :reader koseki-attempt-budget)
   (verifier-keys :initform nil :reader koseki-verifier-keys)
   (supervisor :initform nil :reader %supervisor :writer %set-supervisor!))
  (:documentation "The accounts service. Everything below the claim gate is set while it is
started and NIL otherwise. CONFIGURATION is its slice, whose secrets are handles. CLAIMS-OPEN? is the
application's claim gate, a function of no arguments: a worker begins a unit of work only while it
answers true (ADR 0007). DELETION-PARTICIPANTS are the identifiers of the running build's participants and
PURGE-PARTICIPANT the port to them."))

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

(defun %participant-list? (value)
  "True when VALUE is a proper list of strings, each below the next one."
  (and (alexandria:proper-list-p value)
       (every #'stringp value)
       (every #'string< value (rest value))))

(defun make-koseki-service (&key name configuration clock random-octets wall-clock log-event
                              worker-settings jitter report-worker-event claims-open?
                              process-generation deletion-participants purge-participant
                            &allow-other-keys)
  "The service named NAME from CONFIGURATION, the slice of its keys as the application makes
it: a list of (KEY . VALUE) pairs. CLOCK is the monotonic clock, a function that returns
milliseconds, RANDOM-OCTETS the random source, a function of a count, WALL-CLOCK a function that
returns Unix milliseconds, and LOG-EVENT a function of one event of konbini.lib.logging. WORKER-SETTINGS
is a property list of :RESTART-MAX, :RESTART-WINDOW-SECONDS, :CANCEL-WAIT-MS and :MAX-FREE-RECOVERIES,
JITTER and REPORT-WORKER-EVENT are what MAKE-SUPERVISOR takes as :JITTER and :ON-EVENT, and CLAIMS-OPEN? is
the application's claim gate. PROCESS-GENERATION is a text that no other process has had.

DELETION-PARTICIPANTS is a list of strings, ascending: the identifiers of the deletion participants that
are compiled into the running build, enabled or not. PURGE-PARTICIPANT is the port to them, a function that
is called as (funcall port PARTICIPANT :subject SUBJECT :operation OPERATION) from the deletion worker's
thread only and in no transaction of Koseki's. It signals no ERROR, and its values are one of

  :PURGED (SUBJECT . OPERATION)          the purge has committed
  :ALREADY-PURGED (SUBJECT . OPERATION)  a receipt was there; its operation may be an earlier one
  :ACKNOWLEDGED-NO-DATA                  there is no database file
  :UNAVAILABLE REASON                    the database cannot be used, or the purge failed
  :NOT-IN-BUILD                          the build has no such participant
  :NOT-RUNNING                           an enabled participant that is not running: nothing was called

Koseki knows a participant by its identifier and in no other way (ADR 0001).

The constructor has no side effect: no file, connection or thread, no foreign library and no secret
revealed."
  (%require-unprinted name 'string)
  (%require-unprinted configuration 'list)
  (%require-unprinted clock 'function)
  (%require-unprinted random-octets 'function)
  (%require-unprinted wall-clock 'function)
  (%require-unprinted log-event 'function)
  (%require-unprinted worker-settings 'cons)
  (%require-unprinted jitter 'function)
  (%require-unprinted report-worker-event 'function)
  (%require-unprinted claims-open? 'function)
  (%require-unprinted process-generation 'string)
  (%require-unprinted deletion-participants '(satisfies %participant-list?))
  (%require-unprinted purge-participant 'function)
  (dolist (key (%needed-keys name))
    (%slice-value configuration key))
  (make-instance 'koseki :name name :configuration (copy-alist configuration)
                         :clock clock :random-octets random-octets
                         :wall-clock wall-clock :log-event log-event
                         :worker-settings (copy-list worker-settings) :jitter jitter
                         :report-worker-event report-worker-event :claims-open? claims-open?
                         :process-generation process-generation
                         :deletion-participants (copy-list deletion-participants)
                         :purge-participant purge-participant))

(defun service-deletion-policy (service)
  "The DELETION-POLICY of the configuration of SERVICE: its three deletion.* keys and
application.worker.max-free-recoveries."
  (%require-unprinted service 'koseki)
  (deletion-policy (%setting service "deletion.lease-seconds")
                   (%setting service "deletion.retry-base-seconds")
                   (%setting service "deletion.max-attempts")
                   (getf (%worker-settings service) :max-free-recoveries)))

(defun service-now (service)
  "The time of SERVICE's wall clock in Unix milliseconds: what a row and a session's lifetime are
reckoned in."
  (%require-unprinted service 'koseki)
  (funcall (%wall-clock service)))

(defun service-identifier (service now)
  "A new UUIDv7 of SERVICE for the time NOW, one value of SERVICE-NOW."
  (%require-unprinted service 'koseki)
  (%require-unprinted now '(integer 0))
  (make-uuidv7 now (funcall (%random-octets service) +uuidv7-random-octet-count+)))

(defun new-credential (service kind now)
  "A new credential of KIND, as MAKE-CREDENTIAL takes it, with an identifier of SERVICE for the time
NOW. The octets of its secret are left in it alone. The caller wipes it."
  (let ((secret (funcall (%random-octets service) +credential-secret-octets+)))
    (unwind-protect (make-credential kind (service-identifier service now) secret)
      (fill secret 0))))

(defun log-service-event! (service level code &rest names-and-values)
  "Write the event CODE of LEVEL to SERVICE's log, with NAMES-AND-VALUES its fields. Never give it
a login name, a password or a credential. No value."
  (%require-unprinted service 'koseki)
  (funcall (%log-event service)
           (make-event (service-now service) level code (alexandria:plist-alist names-and-values)))
  (values))

(defun session-lifetimes (service)
  "Two values, the absolute and the idle lifetime of a session of SERVICE in milliseconds."
  (%require-unprinted service 'koseki)
  (values (* 1000 (%setting service "session.absolute-ttl-seconds"))
          (* 1000 (%setting service "session.idle-ttl-seconds"))))

(defun setup-token-lifetime (service)
  "The lifetime of a new setup token of SERVICE in milliseconds."
  (%require-unprinted service 'koseki)
  (* 1000 (%setting service "password-setup.ttl-seconds")))

(defun api-token-maximum (service)
  "The most live API tokens that one account of SERVICE may hold."
  (%require-unprinted service 'koseki)
  (%setting service "api-tokens.max-per-subject"))

(defmethod preflight-service! ((service koseki) context)
  "Require verifier keys that go together (KEY-04), then a database at the current migration
history, then that no live session or token depends on a generation that is accepted no more
\(%REQUIRE-NO-LOST-GENERATION!). The connection is a :VERIFIER: it
creates nothing where the database is absent, and never changes the main file, since it moves
nothing out of the write-ahead log. It may leave an empty -wal and a -shm beside the file."
  (check-operation! context)
  (let ((keys (%preflight-verifier-keys! service)))
    (check-operation! context)
    (let ((connection (open-connection! (%setting service "database.path") :verifier)))
      (unwind-protect
           (let ((state (database-history-state connection (koseki-registry))))
             (unless (eq :current state)
               (error 'koseki-history-not-current :state state))
             (%require-no-lost-generation! service connection keys))
        (close-connection! connection))))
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

(defun warn-without-administrator! (service connection)
  "One event, \"no_active_admin\" at :WARN with no field, when the database of SERVICE, which CONNECTION is
on, holds accounts or tombstones and no administrator who can sign in (ADR 0014, \"First administrator\").
The application calls it once in a start, after the reconciliation of deletions and not before, \"so that a
deletion re-admitted in step 1 of the same start is seen\" (ADR 0007). The start goes on: create-admin is
what mends it. No value."
  (%require-unprinted service 'koseki)
  (%require-unprinted connection 'connection)
  (when (eq :no-active-admin (active-administrator-check connection))
    (log-service-event! service :warn "no_active_admin"))
  (values))

(defun %release-worker! (service supervisor)
  "The release of the :WORKER handle: stop SUPERVISOR without waiting, so that no replacement starts
from now on, whether or not a drain and a stop came first. The worker closes its own connection when
its thread ends. While that thread is alive the release refuses, HANDLE-STILL-HELD, and SERVICE keeps
its supervisor: nothing is closed beneath a live worker."
  (when (stop-supervisor! supervisor (make-operation-context :deadline-ms 0 :clock (constantly 0)))
    (error 'handle-still-held))
  (%set-supervisor! nil service))

(defun %start-worker! (service context ledger)
  "Start the two workers under one supervisor, which has one handle. It is recorded before the
start, so a start that fails after a thread began still leaves it to be released."
  (let ((supervisor (make-koseki-supervisor service)))
    (%set-supervisor! supervisor service)
    (record-handle! ledger :worker (lambda () (%release-worker! service supervisor)))
    (start-supervisor! supervisor context)))

(defmethod start-service! ((service koseki) context ledger)
  "Make what signs in and what checks a credential, then open the request pool, record the accepted
key generations, then open the readiness probe, and start the workers last (SVC-04). The context is
checked before each step. That no administrator can sign in is WARN-WITHOUT-ADMINISTRATOR!'s to say, which
the application calls after the reconciliation."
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
  (record-accepted-generations! service (koseki-verifier-keys service))
  (check-operation! context)
  (let ((probe (open-readiness-probe! (%setting service "database.path"))))
    (%set-probe! probe service)
    (record-handle! ledger :readiness-probe
                    (lambda ()
                      (%set-probe! nil service)
                      (close-readiness-probe! probe))))
  (check-operation! context)
  (%start-worker! service context ledger)
  (values))

(defun %with-pool-losses (health pool)
  "HEALTH, degraded with the reason :POOL-SHRUNKEN besides when it is ready and POOL has lost a
connection, which it never replaces."
  (if (and (health-ready? health) (plusp (pool-lost-count pool)))
      (make-health :ready? t :degraded? t
                   :reasons (append (health-reasons health) '(:pool-shrunken)))
      health))

(defmethod service-health ((service koseki) &optional context)
  "Ready when the database answers within the budget. A service whose worker has not reported, is
stalled or has ended is degraded, and so is one whose pool lost a connection."
  (let ((pool (koseki-pool service))
        (probe (%probe service))
        (supervisor (%supervisor service))
        (limit-ms (%setting service "database.readiness-timeout-ms")))
    (if (and pool probe)
        (let ((answer (check-database-readiness
                       pool probe
                       (if context (operation-remaining-ms context) limit-ms)
                       limit-ms)))
          (if (eq :ready answer)
              (%with-pool-losses (if supervisor
                                     (supervisor-health supervisor)
                                     (make-health :ready? t))
                                 pool)
              (make-health :reasons (list answer))))
        (make-health :reasons '(:not-started)))))

(defmethod drain-service! ((service koseki))
  "Cancel the workers and let no other start. It does not wait."
  (when (%supervisor service)
    (drain-supervisor! (%supervisor service)))
  (values))

(defmethod stop-service! ((service koseki) context)
  "Wait for the workers, at most to CONTEXT's deadline. The caller releases the recorded handles; that
of a worker whose thread is still alive refuses."
  (when (%supervisor service)
    (stop-supervisor! (%supervisor service) context))
  (values))
