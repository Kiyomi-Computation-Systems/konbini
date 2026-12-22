(in-package #:konbini.service.spine-store)

;;;; The store: its value, its registry and its declarations. Every mutable
;;;; thing is a slot of the instance; nothing here is global.

(defun spine-store-registry ()
  "The migration registry of the service spine-store, a fresh value each call:
one migration, 0001-notes, that creates the table notes."
  (let ((statements '("CREATE TABLE notes (id INTEGER PRIMARY KEY, body TEXT NOT NULL)")))
    (konbini.lib.sqlite:make-registry
     "spine-store"
     (list (konbini.lib.sqlite:make-migration
            "0001-notes" statements
            "f07e31700988a8f519bba319067b87a5e2700a8ab5a50b443939e3109f920dfb")))))

(defun spine-store-declarations (name)
  "The key declarations the store fixture owns besides the database keys,
owned by NAME and always applicable:

| Key | Type | Default |
| <name>.test.fail-step | none, preflight, start, health, drain, stop, release | none |
| <name>.test.hold-start-ms | integer 0 to 60000 | 0 |"
  (check-type name string)
  (flet ((declare-key (suffix type default)
           (konbini.lib.config:make-declaration
            (concatenate 'string name ".test." suffix)
            :owner name :type type :default default :applicable? (constantly t))))
    (list (declare-key "fail-step"
                       '(:enumeration "none" "preflight" "start" "health" "drain" "stop" "release")
                       "none")
          (declare-key "hold-start-ms" '(:integer 0 60000) 0))))

(defclass spine-store ()
  ((name :initarg :name :reader spine-store-name)
   (process-generation :initarg :process-generation :reader spine-store-process-generation)
   (path :initarg :path :reader %store-path)
   (pool-size :initarg :pool-size :reader %store-pool-size)
   (checkout-timeout-ms :initarg :checkout-timeout-ms :reader %store-checkout-timeout-ms)
   (readiness-timeout-ms :initarg :readiness-timeout-ms :reader %store-readiness-timeout-ms)
   (fail-step :initarg :fail-step :reader %store-fail-step)
   (hold-start-ms :initarg :hold-start-ms :reader %store-hold-start-ms)
   (pool :initform nil :accessor spine-store-pool)
   (probe :initform nil :accessor %store-probe)
   (draining? :initform nil :accessor %store-draining?))
  (:documentation "A store service value. The pool and the readiness probe are
slots of the instance, set while it is started and NIL otherwise; a store
shares nothing with another."))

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

(defun make-spine-store (&key name configuration process-generation &allow-other-keys)
  "A SPINE-STORE named NAME, a string, from CONFIGURATION, the slice of its
keys as CONFIG-SLICE returns it, in the process of PROCESS-GENERATION, a
string. It has no side effect: no file, connection or thread."
  (check-type name string)
  (check-type configuration list)
  (check-type process-generation string)
  (flet ((value (suffix) (%slice-value configuration name suffix)))
    (make-instance 'spine-store
                   :name name :process-generation process-generation
                   :path (value ".database.path")
                   :pool-size (value ".database.pool-size")
                   :checkout-timeout-ms (value ".database.checkout-timeout-ms")
                   :readiness-timeout-ms (value ".database.readiness-timeout-ms")
                   :fail-step (value ".test.fail-step")
                   :hold-start-ms (value ".test.hold-start-ms"))))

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
