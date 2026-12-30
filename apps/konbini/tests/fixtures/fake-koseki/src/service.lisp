(in-package #:konbini.service.fake-koseki)

;;;; The service: its value, its registry, its lifecycle and its reads. Every
;;;; mutable thing is a slot of the instance. It has no worker.

(defun fake-koseki-registry ()
  "The migration registry of the service, a fresh value on each call:
0001-accounts, which creates the table accounts, and 0002-credentials, which
creates the table credentials (see FIND-CREDENTIAL)."
  (konbini.lib.sqlite:make-registry
   "fake-koseki"
   (list (konbini.lib.sqlite:make-migration
          "0001-accounts"
          '("CREATE TABLE accounts (id TEXT PRIMARY KEY)")
          "1fc8037d09a2df745c2a7280b2ab392864ac39383ffaa28613020e68cda4580d")
         (konbini.lib.sqlite:make-migration
          "0002-credentials"
          '("CREATE TABLE credentials (kind TEXT NOT NULL, secret TEXT NOT NULL, subject_id TEXT NOT NULL, admin INTEGER NOT NULL, csrf_token TEXT, PRIMARY KEY (kind, secret))")
          "1abcbaefc74880c8d9870437f56aaefda2901f1d911be41d3c7c74009246a06c"))))

(defun fake-koseki-declarations (name)
  "The key declarations the service owns besides the database keys, owned by
NAME: none."
  (check-type name string)
  '())

(defclass fake-koseki ()
  ((path :initarg :path :reader %path)
   (pool-size :initarg :pool-size :reader %pool-size)
   (checkout-timeout-ms :initarg :checkout-timeout-ms :reader %checkout-timeout-ms)
   (readiness-timeout-ms :initarg :readiness-timeout-ms :reader %readiness-timeout-ms)
   (wall-clock :initarg :wall-clock :reader %wall-clock)
   (log-event :initarg :log-event :reader %log-event)
   (pool :initform nil :accessor %pool)
   (probe :initform nil :accessor %probe)
   (attempts :initform (make-hash-table :test 'equal) :reader %attempts)
   (attempts-mutex :initform (sb-thread:make-mutex :name "sign-in attempts")
                   :reader %attempts-mutex))
  (:documentation "A service value. The pool and the readiness probe are set
while it is started and NIL otherwise. ATTEMPTS is the budget of budget.lisp."))

(defun %slice-value (slice name suffix)
  "The value of the key NAME.SUFFIX in SLICE, a list of (KEY . VALUE) pairs."
  (let* ((key (concatenate 'string name suffix))
         (entry (assoc key slice :test #'string=)))
    (unless entry
      (error 'type-error :datum slice :expected-type `(cons (cons (eql ,key) t) list)))
    (cdr entry)))

(defun make-fake-koseki (&key name configuration process-generation (wall-clock (constantly 0))
                           (log-event (constantly nil)) &allow-other-keys)
  "A service named NAME from CONFIGURATION, the slice of its keys as
CONFIG-SLICE returns it, WALL-CLOCK and LOG-EVENT, which only its operator command
uses. It has no side effect: no file, connection or thread."
  (check-type name string)
  (check-type configuration list)
  (check-type process-generation string)
  (check-type wall-clock function)
  (check-type log-event function)
  (flet ((value (suffix) (%slice-value configuration name suffix)))
    (make-instance 'fake-koseki
                   :wall-clock wall-clock :log-event log-event
                   :path (value ".database.path")
                   :pool-size (value ".database.pool-size")
                   :checkout-timeout-ms (value ".database.checkout-timeout-ms")
                   :readiness-timeout-ms (value ".database.readiness-timeout-ms"))))

;;; The lifecycle protocol (ADR 0007)

(defmethod konbini.lib.lifecycle:preflight-service! ((service fake-koseki) context)
  (konbini.lib.lifecycle:check-operation! context)
  (let ((connection (konbini.lib.sqlite:open-connection! (%path service) :verifier)))
    (unwind-protect
         (let ((state (konbini.lib.sqlite:database-history-state
                       connection (fake-koseki-registry))))
           (unless (eq state :current)
             (error 'fake-koseki-history-not-current :state state)))
      (konbini.lib.sqlite:close-connection! connection)))
  (values))

(defmethod konbini.lib.lifecycle:start-service! ((service fake-koseki) context ledger)
  (konbini.lib.lifecycle:check-operation! context)
  (let ((pool (konbini.lib.sqlite:make-pool! (%path service) (%pool-size service)
                                             (%checkout-timeout-ms service))))
    (setf (%pool service) pool)
    (konbini.lib.lifecycle:record-handle!
     ledger :request-pool
     (lambda ()
       (setf (%pool service) nil)
       (konbini.lib.sqlite:close-pool! pool))))
  (konbini.lib.lifecycle:check-operation! context)
  (let ((probe (konbini.lib.sqlite:open-readiness-probe! (%path service))))
    (setf (%probe service) probe)
    (konbini.lib.lifecycle:record-handle!
     ledger :readiness-probe
     (lambda ()
       (setf (%probe service) nil)
       (konbini.lib.sqlite:close-readiness-probe! probe))))
  (values))

(defmethod konbini.lib.lifecycle:service-health ((service fake-koseki) &optional context)
  (let ((pool (%pool service))
        (probe (%probe service)))
    (if (and pool probe)
        (let ((answer (konbini.lib.sqlite:check-database-readiness
                       pool probe
                       (if context
                           (konbini.lib.lifecycle:operation-remaining-ms context)
                           (%readiness-timeout-ms service))
                       (%readiness-timeout-ms service))))
          (cond ((not (eq answer :ready))
                 (konbini.lib.lifecycle:make-health :reasons (list answer)))
                ;; a pool never replaces a lost connection
                ((plusp (konbini.lib.sqlite:pool-lost-count pool))
                 (konbini.lib.lifecycle:make-health :ready? t :degraded? t
                                                    :reasons '(:pool-shrunken)))
                (t (konbini.lib.lifecycle:make-health :ready? t))))
        (konbini.lib.lifecycle:make-health :reasons '(:not-started)))))

(defmethod konbini.lib.lifecycle:drain-service! ((service fake-koseki))
  (values))

(defmethod konbini.lib.lifecycle:stop-service! ((service fake-koseki) context)
  (declare (ignore context))
  (values))

;;; The two reads

(defun account-count (service)
  "The number of accounts."
  (check-type service fake-koseki)
  (konbini.lib.sqlite:with-pooled-connection
      (connection (or (%pool service) (error 'fake-koseki-not-started)))
    (values (konbini.lib.sqlite:query-value connection "SELECT count(*) FROM accounts"))))

(defun find-credential (service kind secret)
  "The credential of KIND, :SESSION or :API-TOKEN, whose text is SECRET: a list
\(SUBJECT-ID ADMIN? CSRF-TOKEN), CSRF-TOKEN a string or NIL; or NIL when there is
none. A fixture keeps the text itself; the real service keeps a verifier of it
\(ADR 0004)."
  (check-type service fake-koseki)
  (check-type kind (member :session :api-token))
  (check-type secret string)
  (konbini.lib.sqlite:with-pooled-connection
      (connection (or (%pool service) (error 'fake-koseki-not-started)))
    (let ((row (first (konbini.lib.sqlite:query-rows
                       connection
                       "SELECT subject_id, admin, csrf_token FROM credentials WHERE kind = ? AND secret = ?"
                       (ecase kind (:session "session") (:api-token "api_token"))
                       secret))))
      (and row
           (destructuring-bind (subject-id admin csrf-token) row
             (list subject-id (= 1 admin) csrf-token))))))
