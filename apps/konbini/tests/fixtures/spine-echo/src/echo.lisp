(in-package #:konbini.service.spine-echo)

;;;; The echo: a service with no database. Its one handle is the started flag.

(defun spine-echo-declarations (name)
  "The one key declaration the echo fixture owns, owned by NAME and always
applicable: <name>.test.fail-step, one of none, preflight, start, health,
drain and stop, default none."
  (check-type name string)
  (list (konbini.lib.config:make-declaration
         (concatenate 'string name ".test.fail-step")
         :owner name
         :type '(:enumeration "none" "preflight" "start" "health" "drain" "stop")
         :default "none" :applicable? (constantly t))))

(defclass spine-echo ()
  ((name :initarg :name :reader spine-echo-name)
   (process-generation :initarg :process-generation :reader spine-echo-process-generation)
   (fail-step :initarg :fail-step :reader %echo-fail-step)
   (started? :initform nil :accessor spine-echo-started?))
  (:documentation "An echo service value. Whether it is started is a slot of
the instance; an echo shares nothing with another."))

(defmethod print-object ((echo spine-echo) stream)
  "Print the name and whether it is started."
  (print-unreadable-object (echo stream :type t)
    (format stream "~A~:[~; started~]" (spine-echo-name echo) (spine-echo-started? echo))))

(defun make-spine-echo (&key name configuration process-generation &allow-other-keys)
  "A SPINE-ECHO named NAME, a string, from CONFIGURATION, the slice of its
keys as CONFIG-SLICE returns it, in the process of PROCESS-GENERATION, a
string. It has no side effect."
  (check-type name string)
  (check-type configuration list)
  (check-type process-generation string)
  (let ((entry (assoc (concatenate 'string name ".test.fail-step") configuration
                      :test #'string=)))
    (unless entry
      (error 'type-error :datum configuration :expected-type 'cons))
    (make-instance 'spine-echo :name name :process-generation process-generation
                               :fail-step (cdr entry))))

(defun %fail-at! (echo step)
  "Signal SPINE-ECHO-FAULT when ECHO's fail-step is STEP."
  (when (string= (%echo-fail-step echo) step)
    (error 'spine-echo-fault :step step))
  (values))

(defmethod konbini.lib.lifecycle:preflight-service! ((echo spine-echo) context)
  (konbini.lib.lifecycle:check-operation! context)
  (%fail-at! echo "preflight")
  (values))

(defmethod konbini.lib.lifecycle:start-service! ((echo spine-echo) context ledger)
  (konbini.lib.lifecycle:check-operation! context)
  (%fail-at! echo "start")
  (setf (spine-echo-started? echo) t)
  (konbini.lib.lifecycle:record-handle! ledger :echo-state
                                        (lambda () (setf (spine-echo-started? echo) nil)))
  (values))

(defmethod konbini.lib.lifecycle:service-health ((echo spine-echo))
  (cond ((string= (%echo-fail-step echo) "health")
         (konbini.lib.lifecycle:make-health :reasons '(:fault)))
        ((spine-echo-started? echo) (konbini.lib.lifecycle:make-health :ready? t))
        (t (konbini.lib.lifecycle:make-health :reasons '(:not-started)))))

(defmethod konbini.lib.lifecycle:drain-service! ((echo spine-echo))
  (%fail-at! echo "drain")
  (values))

(defmethod konbini.lib.lifecycle:stop-service! ((echo spine-echo) context)
  (declare (ignore context))
  (%fail-at! echo "stop")
  (values))
