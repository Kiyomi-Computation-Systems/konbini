(in-package #:konbini.service.spine-store)

;;;; The store: its value, its registry and its declarations. Every mutable
;;;; thing is a slot of the instance; nothing here is global.

(defun spine-store-registry (&key (through 2))
  "The migration registry of the service spine-store, a fresh value each call:
0001-notes, which creates the table notes, and 0002-tags, which creates the
table tags. THROUGH, 1 or 2, is the number of migrations it holds: with 1 it
is the registry of an earlier build, which the tests of an upgrade and of a
rollback need (ADR 0005, \"Upgrade, rollback, and restore\")."
  (check-type through (integer 1 2))
  (let ((notes '("CREATE TABLE notes (id INTEGER PRIMARY KEY, body TEXT NOT NULL)"))
        (tags '("CREATE TABLE tags (id INTEGER PRIMARY KEY, label TEXT NOT NULL)")))
    (konbini.lib.sqlite:make-registry
     "spine-store"
     (subseq (list (konbini.lib.sqlite:make-migration
                    "0001-notes" notes
                    "f07e31700988a8f519bba319067b87a5e2700a8ab5a50b443939e3109f920dfb")
                   (konbini.lib.sqlite:make-migration
                    "0002-tags" tags
                    (konbini.lib.sqlite:compute-migration-digest "0002-tags" tags)))
             0 through))))

(defun spine-store-declarations (name)
  "The key declarations the store fixture owns besides the database keys,
owned by NAME and always applicable:

| Key | Type | Default |
| <name>.test.fail-step | none, preflight, start, health, drain, stop, release | none |
| <name>.test.hold-start-ms | integer 0 to 60000 | 0 |
| <name>.test.hold-connection-ms | integer 0 to 600000: how long HOLD-CONNECTION! holds, 0 for until released | 0 |
| <name>.test.worker-fault | none, error-before-report, error-after-report, exit, stall, stall-ignoring-cancel, storage, heap | none |
| <name>.test.worker-fault-generations | integer 0 to 100: how many generations are faulty, 0 for all | 0 |
| <name>.test.worker-critical | boolean: whether the worker is readiness-critical | true |
| <name>.test.worker-fault-armed | boolean: false makes the fault wait for ARM-WORKER-FAULT! | true |
| <name>.test.report-fault | boolean: true makes the function given to the supervisor as ON-EVENT signal SPINE-STORE-FAULT with step \"report\" instead of reporting | false |"
  (check-type name string)
  (flet ((declare-key (suffix type default)
           (konbini.lib.config:make-declaration
            (concatenate 'string name ".test." suffix)
            :owner name :type type :default default :applicable? (constantly t))))
    (list (declare-key "fail-step"
                       '(:enumeration "none" "preflight" "start" "health" "drain" "stop" "release")
                       "none")
          (declare-key "hold-start-ms" '(:integer 0 60000) 0)
          (declare-key "hold-connection-ms" '(:integer 0 600000) 0)
          (declare-key "worker-fault"
                       '(:enumeration "none" "error-before-report" "error-after-report" "exit"
                         "stall" "stall-ignoring-cancel" "storage" "heap")
                       "none")
          (declare-key "worker-fault-generations" '(:integer 0 100) 0)
          (declare-key "worker-critical" :boolean :true)
          (declare-key "worker-fault-armed" :boolean :true)
          (declare-key "report-fault" :boolean :false))))

(defclass spine-store ()
  ((name :initarg :name :reader spine-store-name)
   (process-generation :initarg :process-generation :reader spine-store-process-generation)
   (path :initarg :path :reader %store-path)
   (pool-size :initarg :pool-size :reader %store-pool-size)
   (checkout-timeout-ms :initarg :checkout-timeout-ms :reader %store-checkout-timeout-ms)
   (readiness-timeout-ms :initarg :readiness-timeout-ms :reader %store-readiness-timeout-ms)
   (fail-step :initarg :fail-step :reader %store-fail-step)
   (hold-start-ms :initarg :hold-start-ms :reader %store-hold-start-ms)
   (hold-connection-ms :initarg :hold-connection-ms :reader %store-hold-connection-ms)
   (hold-mutex :initform (sb-thread:make-mutex :name "store held connections")
               :reader %store-hold-mutex)
   (held-connections :initform 0 :accessor %store-held-connections)
   (connections-released? :initform nil :accessor %store-connections-released?)
   (worker-fault :initarg :worker-fault :reader %store-worker-fault)
   (worker-fault-generations :initarg :worker-fault-generations
                             :reader %store-worker-fault-generations)
   (worker-critical? :initarg :worker-critical? :reader %store-worker-critical?)
   (worker-fault-armed? :initarg :worker-fault-armed? :accessor %store-worker-fault-armed?)
   (worker-faults-reached :initform 0 :accessor %store-worker-faults-reached)
   (report-fault? :initarg :report-fault? :reader %store-report-fault?)
   (registry :initarg :registry :reader %store-registry)
   (clock :initarg :clock :reader %store-clock)
   (worker-settings :initarg :worker-settings :reader %store-worker-settings)
   (jitter :initarg :jitter :reader %store-jitter)
   (report-worker-event :initarg :report-worker-event :reader %store-report-worker-event)
   (worker-release :initform (sb-thread:make-semaphore :name "stuck worker")
                   :reader %store-worker-release)
   (worker-seen-count :initform nil :accessor %store-worker-seen-count)
   (supervisor :initform nil :accessor %store-supervisor)
   (pool :initform nil :accessor spine-store-pool)
   (probe :initform nil :accessor %store-probe)
   (draining? :initform nil :accessor %store-draining?))
  (:documentation "A store service value. The pool, the readiness probe and
the supervisor of its worker are slots of the instance, set while it is
started and NIL otherwise; a store shares nothing with another."))

(defmethod print-object ((store spine-store) stream)
  "Print the name and whether a pool is open."
  (print-unreadable-object (store stream :type t)
    (format stream "~A~:[~; started~]" (spine-store-name store) (spine-store-pool store))))

(defun %slice-value (slice name suffix)
  "The value of the key NAME.SUFFIX in SLICE, a list of (KEY . VALUE) pairs."
  (let ((key (concatenate 'string name suffix)))
    (let ((entry (assoc key slice :test #'string=)))
      (unless entry
        (error 'type-error :datum slice :expected-type `(cons (cons (eql ,key) t) list)))
      (cdr entry))))

(defun %monotonic-ms ()
  "Monotonic milliseconds: the clock of a store made without one."
  (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun make-spine-store (&key name configuration process-generation
                           (clock #'%monotonic-ms)
                           (worker-settings '(:restart-max 5 :restart-window-seconds 3600
                                              :cancel-wait-ms 10000))
                           (jitter (constantly 0))
                           (report-worker-event (constantly nil))
                           (registry (spine-store-registry))
                         &allow-other-keys)
  "A SPINE-STORE named NAME, a string, from CONFIGURATION, the slice of its
keys as CONFIG-SLICE returns it, in the process of PROCESS-GENERATION, a
string. CLOCK, WORKER-SETTINGS, JITTER and REPORT-WORKER-EVENT are what the
application gives every constructor for its workers (see
KONBINI.APP:MAKE-SERVICE-SPEC); the defaults serve a store made alone. It
REGISTRY is the migration registry the store requires its database to be
current against; the default is SPINE-STORE-REGISTRY, and a test of an
earlier build passes a shorter one. It
has no side effect: no file, connection or thread."
  (check-type name string)
  (check-type configuration list)
  (check-type process-generation string)
  (check-type clock function)
  (check-type worker-settings list)
  (check-type jitter function)
  (check-type report-worker-event function)
  (flet ((value (suffix) (%slice-value configuration name suffix)))
    (make-instance 'spine-store
                   :name name :process-generation process-generation
                   :registry registry
                   :path (value ".database.path")
                   :pool-size (value ".database.pool-size")
                   :checkout-timeout-ms (value ".database.checkout-timeout-ms")
                   :readiness-timeout-ms (value ".database.readiness-timeout-ms")
                   :fail-step (value ".test.fail-step")
                   :hold-start-ms (value ".test.hold-start-ms")
                   :hold-connection-ms (value ".test.hold-connection-ms")
                   :worker-fault (value ".test.worker-fault")
                   :worker-fault-generations (value ".test.worker-fault-generations")
                   :worker-critical? (eq :true (value ".test.worker-critical"))
                   :worker-fault-armed? (eq :true (value ".test.worker-fault-armed"))
                   ;; Absent means false: slices made before 11a lack the key.
                   :report-fault? (eq :true (let ((entry (assoc (concatenate 'string name
                                                                             ".test.report-fault")
                                                                configuration :test #'string=)))
                                              (if entry (cdr entry) :false)))
                   :clock clock :worker-settings (copy-list worker-settings)
                   :jitter jitter :report-worker-event report-worker-event)))

(defun %fail-at! (store step)
  "Signal SPINE-STORE-FAULT when STORE's fail-step is STEP."
  (when (string= (%store-fail-step store) step)
    (error 'spine-store-fault :step step))
  (values))

(defun %started-pool (store)
  "STORE's pool; SPINE-STORE-NOT-STARTED when there is none."
  (or (spine-store-pool store)
      (error 'spine-store-not-started)))

(defun add-note! (store body)
  "Insert the note BODY, a string, through STORE's pool. Signal
SPINE-STORE-NOT-STARTED without a pool and SPINE-STORE-DRAINING after
DRAIN-SERVICE!. Return no value."
  (check-type store spine-store)
  (check-type body string)
  (let ((pool (%started-pool store)))
    (when (%store-draining? store)
      (error 'spine-store-draining))
    (konbini.lib.sqlite:with-pooled-connection (connection pool)
      (konbini.lib.sqlite:with-write-transaction (connection)
        (konbini.lib.sqlite:execute! connection "INSERT INTO notes (body) VALUES (?)" body)))
    (values)))

(defun count-notes (store)
  "The number of notes, read through STORE's pool. Signal
SPINE-STORE-NOT-STARTED without a pool."
  (check-type store spine-store)
  (konbini.lib.sqlite:with-pooled-connection (connection (%started-pool store))
    (konbini.lib.sqlite:query-value connection "SELECT count(*) FROM notes")))

;;; A request that holds a connection of the request pool (Phase 1 plan, WP10)

(defun spine-store-held-connections (store)
  "The number of HOLD-CONNECTION! calls on STORE that hold a connection now."
  (check-type store spine-store)
  (sb-thread:with-mutex ((%store-hold-mutex store))
    (%store-held-connections store)))

(defun release-held-connections! (store)
  "Let every HOLD-CONNECTION! on STORE finish, those in progress and every
later one: a latch that stays open. Return no value."
  (check-type store spine-store)
  (sb-thread:with-mutex ((%store-hold-mutex store))
    (setf (%store-connections-released? store) t))
  (values))

(defun %count-held! (store delta)
  "Add DELTA to STORE's count of held connections."
  (sb-thread:with-mutex ((%store-hold-mutex store))
    (incf (%store-held-connections store) delta))
  (values))

(defun %hold-over? (store begun)
  "True when a hold of STORE that began at BEGUN, in internal real time, may
end: the latch is open, or the configured time has passed."
  (or (sb-thread:with-mutex ((%store-hold-mutex store))
        (%store-connections-released? store))
      (let ((limit-ms (%store-hold-connection-ms store)))
        (and (plusp limit-ms)
             (>= (* 1000 (- (get-internal-real-time) begun))
                 (* limit-ms internal-time-units-per-second))))))

(defun hold-connection! (store)
  "Check a connection out of STORE's request pool, as a request of a real
service does, and hold it: count the notes through it, wait, count them again
through the same connection, return it to the pool and return the second
count. The wait ends when RELEASE-HELD-CONNECTIONS! was called, before or
during it, or, when the store's test.hold-connection-ms is greater than 0,
when that many milliseconds of real time have passed; it looks every 10 ms.
The call counts in SPINE-STORE-HELD-CONNECTIONS from the checkout until the
connection is returned, also when it is unwound. It heeds no cancellation and
no drain: an admitted request finishes its work. The second count proves the
connection was not closed beneath the request. Signal SPINE-STORE-NOT-STARTED
without a pool, and what the pool signals when no connection comes free within
the checkout timeout."
  (check-type store spine-store)
  (konbini.lib.sqlite:with-pooled-connection (connection (%started-pool store))
    ;; The count is taken back in a cleanup that an interrupt cannot split
    ;; from the count itself.
    (let ((counted? nil))
      (unwind-protect
           (progn
             (sb-sys:without-interrupts
               (%count-held! store 1)
               (setf counted? t))
             (konbini.lib.sqlite:query-value connection "SELECT count(*) FROM notes")
             (let ((begun (get-internal-real-time)))
               (serapeum:nlet wait ()
                 (unless (%hold-over? store begun)
                   (sleep 0.01)
                   (wait))))
             (konbini.lib.sqlite:query-value connection "SELECT count(*) FROM notes"))
        (when counted?
          (%count-held! store -1))))))
