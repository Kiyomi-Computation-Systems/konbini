(in-package #:konbini.service.fake-koseki.http)

;;;; The operations of the capability accounts.

(defun %status-stages (service context)
  (declare (ignore context))
  (make-operation-stages
   :handler (lambda (context request input)
              (declare (ignore context request input))
              (list 200 '()
                    (json-object-from-alist
                     (list (cons "account_count" (account-count service))))))))

(defun %session-stages (service context)
  "The session: the application's authentication has passed before the handler
runs, and a fake keeps no subject, so the answer is fixed."
  (declare (ignore service context))
  (make-operation-stages
   :handler (lambda (context request input)
              (declare (ignore context request input))
              (list 200 '() (json-object-from-alist (list (cons "authenticated" :true)))))))

(defun %operation (id template factory authentication)
  (list :method :get
        :template template
        :operation-id (concatenate 'string "accounts." id)
        :kind :normal
        :policy :fake-open
        :contract (concatenate 'string "accounts/" id)
        :request (list :authentication authentication)
        :handler-factory factory))

(defun fake-koseki-manifest ()
  "The route manifest of the capability accounts, as plain data for the
application to read (a fresh list on each call): two JSON operations.

- GET /status (\"accounts.getStatus\"), public: the number of accounts.
- GET /session (\"accounts.getSession\"), authenticated: the session.

The handler factory of each is called with the service and the context of the
application, and answers the operation's stages."
  (list :operations
        (list (%operation "getStatus" "/status" #'%status-stages :none)
              (%operation "getSession" "/session" #'%session-stages :required))))
