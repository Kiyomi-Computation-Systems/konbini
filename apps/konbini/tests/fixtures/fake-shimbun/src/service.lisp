(in-package #:konbini.service.fake-shimbun)

;;;; A service with no database and no worker. Its one handle is the started
;;;; flag.

(defun fake-shimbun-declarations (name)
  "The key declarations the service owns, owned by NAME: none."
  (check-type name string)
  '())

(defclass fake-shimbun ()
  ((started? :initform nil :accessor %started?))
  (:documentation "A service value: whether it is started."))

(defun make-fake-shimbun (&key name configuration process-generation &allow-other-keys)
  "A service named NAME. It takes no key of CONFIGURATION. It has no side
effect."
  (check-type name string)
  (check-type configuration list)
  (check-type process-generation string)
  (make-instance 'fake-shimbun))

(defmethod konbini.lib.lifecycle:preflight-service! ((service fake-shimbun) context)
  (konbini.lib.lifecycle:check-operation! context)
  (values))

(defmethod konbini.lib.lifecycle:start-service! ((service fake-shimbun) context ledger)
  (konbini.lib.lifecycle:check-operation! context)
  (setf (%started? service) t)
  (konbini.lib.lifecycle:record-handle! ledger :fake-state
                                        (lambda () (setf (%started? service) nil)))
  (values))

(defmethod konbini.lib.lifecycle:service-health ((service fake-shimbun) &optional context)
  (declare (ignore context))
  (if (%started? service)
      (konbini.lib.lifecycle:make-health :ready? t)
      (konbini.lib.lifecycle:make-health :reasons '(:not-started))))

(defmethod konbini.lib.lifecycle:drain-service! ((service fake-shimbun))
  (values))

(defmethod konbini.lib.lifecycle:stop-service! ((service fake-shimbun) context)
  (declare (ignore context))
  (values))
