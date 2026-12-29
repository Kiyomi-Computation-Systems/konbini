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

(defun %audit-stages (service context)
  "The audit, for an administrator: the manifest's policy has been held to the
caller before the handler runs, and a fake keeps no audit, so the answer is
fixed."
  (declare (ignore service context))
  (make-operation-stages
   :handler (lambda (context request input)
              (declare (ignore context request input))
              (list 200 '() (json-object-from-alist (list (cons "entry_count" 0)))))))

(defun %operation (id template factory policy &rest request)
  (list :method :get
        :template template
        :operation-id (concatenate 'string "accounts." id)
        :kind :normal
        :policy policy
        :contract (concatenate 'string "accounts/" id)
        :request request
        :handler-factory factory))

(defun fake-koseki-manifest ()
  "The route manifest of the capability accounts, as plain data for the
application to read (a fresh list on each call): three JSON operations.

- GET /status (\"accounts.getStatus\"), public: the number of accounts.
- GET /session (\"accounts.getSession\"): the session, for a session principal
  only, never an API token.
- GET /audit (\"accounts.getAudit\"): the audit, for a principal of either kind
  that holds the permission :ADMIN.

The handler factory of each is called with the service and the context of the
application, and answers the operation's stages."
  (list :operations
        (list (%operation "getStatus" "/status" #'%status-stages :public
                          :authentication :none)
              (%operation "getSession" "/session" #'%session-stages '(:authentication)
                          :authentication :required :principal :session)
              (%operation "getAudit" "/audit" #'%audit-stages '(:permission :admin)
                          :authentication :required))))
