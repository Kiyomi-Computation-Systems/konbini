(in-package #:konbini.service.spine-echo)

;;;; The echo: a service with no database. Its one handle is the started flag.

(defun spine-echo-declarations (name)
  "The key declarations the echo fixture owns, owned by NAME and always
applicable:

| Key | Type | Default |
| <name>.test.fail-step | none, preflight, start, health, drain, stop | none |
| <name>.test.hold-ms | integer 0 to 600000: the longest a /hold request waits, in real milliseconds; 0 means no time limit | 0 |
| <name>.test.hold-heeds-cancel | boolean: whether a /hold request ends when the application asks request work to stop | true |"
  (check-type name string)
  (flet ((declare-key (suffix type default)
           (konbini.lib.config:make-declaration
            (concatenate 'string name ".test." suffix)
            :owner name :type type :default default :applicable? (constantly t))))
    (list (declare-key "fail-step"
                       '(:enumeration "none" "preflight" "start" "health" "drain" "stop")
                       "none")
          (declare-key "hold-ms" '(:integer 0 600000) 0)
          (declare-key "hold-heeds-cancel" :boolean :true))))

(defclass spine-echo ()
  ((name :initarg :name :reader spine-echo-name)
   (process-generation :initarg :process-generation :reader spine-echo-process-generation)
   (fail-step :initarg :fail-step :reader %echo-fail-step)
   (hold-ms :initarg :hold-ms :reader %echo-hold-ms)
   (hold-heeds-cancel? :initarg :hold-heeds-cancel? :reader %echo-hold-heeds-cancel?)
   (started? :initform nil :accessor spine-echo-started?)
   (hold-mutex :initform (sb-thread:make-mutex :name "echo hold") :reader %echo-hold-mutex)
   (held-count :initform 0 :accessor %echo-held-count)
   (latch-open? :initform nil :accessor %echo-latch-open?))
  (:documentation "An echo service value. Whether it is started, the count of
held requests and the release latch are slots of the instance, the last two
guarded by its hold mutex; an echo shares nothing with another."))

(defmethod print-object ((echo spine-echo) stream)
  "Print the name and whether it is started."
  (print-unreadable-object (echo stream :type t)
    (format stream "~A~:[~; started~]" (spine-echo-name echo) (spine-echo-started? echo))))

(defun make-spine-echo (&key name configuration process-generation &allow-other-keys)
  "A SPINE-ECHO named NAME, a string, from CONFIGURATION, the slice of its
keys as CONFIG-SLICE returns it, in the process of PROCESS-GENERATION, a
string. It has no side effect. The keys test.hold-ms and
test.hold-heeds-cancel default to 0 and :TRUE when CONFIGURATION lacks them."
  (check-type name string)
  (check-type configuration list)
  (check-type process-generation string)
  (let ((entry (assoc (concatenate 'string name ".test.fail-step") configuration
                      :test #'string=)))
    (unless entry
      (error 'type-error :datum configuration :expected-type 'cons))
    (flet ((value (suffix default)
             (let ((entry (assoc (concatenate 'string name ".test." suffix) configuration
                                 :test #'string=)))
               (if entry (cdr entry) default))))
      (make-instance 'spine-echo :name name :process-generation process-generation
                                 :fail-step (cdr entry)
                                 :hold-ms (value "hold-ms" 0)
                                 :hold-heeds-cancel? (eq :true (value "hold-heeds-cancel" :true))))))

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

(defmethod konbini.lib.lifecycle:service-health ((echo spine-echo) &optional context)
  (declare (ignore context))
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

;;; Held requests (the /hold route)

(defun spine-echo-held-count (echo)
  "The number of requests now held in HOLD-REQUEST! by ECHO."
  (check-type echo spine-echo)
  (sb-thread:with-mutex ((%echo-hold-mutex echo))
    (%echo-held-count echo)))

(defun release-held-requests! (echo)
  "Release every request held by ECHO and every one that comes later: the
latch stays open. Return no value."
  (check-type echo spine-echo)
  (sb-thread:with-mutex ((%echo-hold-mutex echo))
    (setf (%echo-latch-open? echo) t))
  (values))

(defun %latch-open? (echo)
  "Whether ECHO's latch is open."
  (sb-thread:with-mutex ((%echo-hold-mutex echo))
    (%echo-latch-open? echo)))

(defun %wait-for-release (echo cancelled?)
  "Wait, looking every 10 ms, for the first of: the latch of ECHO open
(:RELEASED); the hold time over, when test.hold-ms is above 0, in real time
from the call (:TIMED-OUT); CANCELLED? true, when test.hold-heeds-cancel is
true (:CANCELLED). Its own function so that the self-call is a tail call."
  (let ((start (get-internal-real-time)))
    (labels ((look ()
               (cond ((%latch-open? echo) :released)
                     ((and (plusp (%echo-hold-ms echo))
                           (>= (* 1000 (- (get-internal-real-time) start))
                               (* (%echo-hold-ms echo) internal-time-units-per-second)))
                      :timed-out)
                     ((and (%echo-hold-heeds-cancel? echo) (funcall cancelled?)) :cancelled)
                     (t (sleep 0.01) (look)))))
      (look))))

(defun hold-request! (echo cancelled?)
  "Hold the calling request in ECHO until it is released, its time is over or
it is cancelled, and return :RELEASED, :TIMED-OUT or :CANCELLED. CANCELLED? is
a function of no arguments, true once request work is asked to stop. The
request counts in SPINE-ECHO-HELD-COUNT from the call until it leaves, also
when it is unwound. With test.hold-heeds-cancel false it also defers every
interrupt until it leaves, as a thread inside a foreign call does."
  (check-type echo spine-echo)
  (check-type cancelled? function)
  (sb-sys:without-interrupts
    (sb-thread:with-mutex ((%echo-hold-mutex echo))
      (incf (%echo-held-count echo)))
    (unwind-protect (if (%echo-hold-heeds-cancel? echo)
                        (sb-sys:with-local-interrupts (%wait-for-release echo cancelled?))
                        ;; Deaf to an interrupt as well, as a thread inside a
                        ;; foreign call is: nothing can unwind it early.
                        (%wait-for-release echo cancelled?))
      (sb-thread:with-mutex ((%echo-hold-mutex echo))
        (decf (%echo-held-count echo))))))
