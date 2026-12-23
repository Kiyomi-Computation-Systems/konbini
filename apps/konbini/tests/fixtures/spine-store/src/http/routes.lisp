(in-package #:konbini.service.spine-store.http)

(defun make-spine-store-routes (store)
  "The routes of STORE, a SPINE-STORE, as a fresh list of (METHOD PATH
HANDLER), two relative routes.

- GET /hold-connection: its handler, a function of the request, calls
  HOLD-CONNECTION! on STORE and answers 200 with the count it returns as
  text. It handles nothing: a store that cannot give a connection signals,
  and the application answers for it.
- GET /arm-worker-fault: its handler calls ARM-WORKER-FAULT! on STORE and
  answers 200 with the text armed. A process test starts the executable with
  test.worker-fault-armed false and arms the fault once the application
  runs, so the fault cannot race the start."
  (list (list :get "/hold-connection"
              (lambda (request)
                (declare (ignore request))
                (list 200 (list :content-type "text/plain")
                      (format nil "~D" (konbini.service.spine-store:hold-connection! store)))))
        (list :get "/arm-worker-fault"
              (lambda (request)
                (declare (ignore request))
                (konbini.service.spine-store:arm-worker-fault! store)
                (list 200 (list :content-type "text/plain") "armed")))))
