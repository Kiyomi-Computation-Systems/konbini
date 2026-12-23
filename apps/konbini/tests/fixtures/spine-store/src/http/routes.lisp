(in-package #:konbini.service.spine-store.http)

(defun make-spine-store-routes (store)
  "The routes of STORE, a SPINE-STORE, as a fresh list of (METHOD PATH
HANDLER): one relative route, GET /hold-connection. Its handler, a function of
the request, calls HOLD-CONNECTION! on STORE and answers 200 with the count
it returns as text. It handles nothing: a store that cannot give a connection
signals, and the application answers for it."
  (list (list :get "/hold-connection"
              (lambda (request)
                (declare (ignore request))
                (list 200 (list :content-type "text/plain")
                      (format nil "~D" (konbini.service.spine-store:hold-connection! store)))))))
