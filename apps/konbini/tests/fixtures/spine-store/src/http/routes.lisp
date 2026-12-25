(in-package #:konbini.service.spine-store.http)

(defun %operation (id template handler-for)
  "The data of one unauthenticated, non-JSON GET operation of spine-store: its
public identifier \"spine-store.\" and ID, its TEMPLATE, and a handler factory
that gives the handler HANDLER-FOR makes for the store (a function of the
store) to the application."
  (list :method :get
        :template template
        :operation-id (concatenate 'string "spine-store." id)
        :kind :non-json
        :policy :spine-open
        :contract (concatenate 'string "spine-store/" id)
        :request (list :authentication :none)
        :handler-factory (lambda (store context)
                           (declare (ignore context))
                           (make-operation-stages :handler (funcall handler-for store)))))

(defun %hold-connection (store)
  "The handler of /hold-connection for STORE: it calls HOLD-CONNECTION! and
answers 200 with the count it returns as text. It handles nothing: a store
that cannot give a connection signals, and the application answers for it."
  (lambda (context request input)
    (declare (ignore context request input))
    (list 200 (list :content-type "text/plain")
          (format nil "~D" (konbini.service.spine-store:hold-connection! store)))))

(defun %arm-worker-fault (store)
  "The handler of /arm-worker-fault for STORE: it calls ARM-WORKER-FAULT! and
answers 200 with the text armed. A process test starts the executable with
test.worker-fault-armed false and arms the fault once the application runs, so
the fault cannot race the start."
  (lambda (context request input)
    (declare (ignore context request input))
    (konbini.service.spine-store:arm-worker-fault! store)
    (list 200 (list :content-type "text/plain") "armed")))

(defun spine-store-manifest ()
  "The route manifest of the store fixture, as plain data for the application
to read (a fresh list on each call): two unauthenticated GET operations of the
non-JSON kind, with the opaque policy :SPINE-OPEN and a contract reference
each.

- /hold-connection (\"spine-store.holdConnection\"): holds a connection of
  the request pool until released; see %HOLD-CONNECTION.
- /arm-worker-fault (\"spine-store.armWorkerFault\"): arms the worker fault; see
  %ARM-WORKER-FAULT.

The handler factory of each is called with the store, a SPINE-STORE, and the
context of the application, and answers the operation's stages."
  (list :operations
        (list (%operation "holdConnection" "/hold-connection" #'%hold-connection)
              (%operation "armWorkerFault" "/arm-worker-fault" #'%arm-worker-fault))))
