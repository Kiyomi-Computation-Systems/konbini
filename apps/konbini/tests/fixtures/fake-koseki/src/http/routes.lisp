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

;;; The two operations with a body (Phase 3 plan, WP7)

(defun %text-members (body names)
  "The values of the members NAMES of BODY, a transport value, in that order, when
it is an object of those members alone, each a string; else NIL."
  (and (json-object? body)
       (= (length names) (length (json-object-members body)))
       (let ((values (mapcar (lambda (name) (values (json-object-get body name))) names)))
         (and (every #'stringp values) values))))

(defun %invalid-body (detail)
  (values :refuse (make-refusal "validation_error"
                                :issues (list (make-validation-issue :body "invalid_body"
                                                                     detail)))))

(defun %state-stages (service context)
  "The state of a subject: the manifest's rules for a token have been held to the
request before it comes here. A fake keeps no subject: any If-Match will do, and
the answer is the state sent."
  (declare (ignore service context))
  (make-operation-stages
   :validate (lambda (context request body)
               (declare (ignore context request))
               (let ((state (first (%text-members body '("state")))))
                 (if (member state '("active" "disabled") :test #'equal)
                     (values :pass state)
                     (%invalid-body "The state is active or disabled."))))
   :handler (lambda (context request state)
              (declare (ignore context request))
              (list 200 '() (json-object-from-alist (list (cons "state" state)))))))

(defparameter *the-password* "open sesame"
  "The one password of every login name.")

(defun %sign-in-stages (service context)
  "The sign-in. Its budget counts the attempts of a login name from a client
address that are in progress or have failed. The ticket is a function that gives
the unit back, so that the handler never holds the address."
  (let ((clock (getf context :wall-clock)))
    (make-operation-stages
     :budget-admission
     (lambda (context request body client-address)
       (declare (ignore context request))
       (let ((name (and (json-object? body) (values (json-object-get body "login_name")))))
         (if (not (stringp name))
             (values :refuse (make-refusal "malformed_request"))
             (let* ((key (list name client-address))
                    (wait (reserve-attempt! service key (funcall clock))))
               (if wait
                   (values :refuse (make-refusal "rate_limited" :retry-after wait))
                   (values :pass (lambda () (refund-attempt! service key))))))))
     :budget-release #'funcall
     :validate (lambda (context request body)
                 (declare (ignore context request))
                 (let ((members (%text-members body '("login_name" "password"))))
                   (if members
                       (values :pass (second members))
                       (%invalid-body "A login name and a password are required."))))
     :handler (lambda (context request password refund)
                (declare (ignore context request))
                (cond ((string= password *the-password*)
                       (funcall refund)
                       (list 200 '() (json-object-from-alist
                                      (list (cons "authenticated" :true)))))
                      ;; a failure keeps its unit
                      (t (make-refusal "unauthorized")))))))

(defun %operation (method id template factory policy &rest request)
  (list :method method
        :template template
        :operation-id (concatenate 'string "accounts." id)
        :kind :normal
        :policy policy
        :contract (concatenate 'string "accounts/" id)
        :request request
        :handler-factory factory))

(defun fake-koseki-manifest ()
  "The route manifest of the capability accounts, as plain data for the
application to read (a fresh list on each call): five JSON operations.

- GET /status (\"accounts.getStatus\"), public: the number of accounts.
- GET /session (\"accounts.getSession\"): the session, for a session principal
  only, never an API token.
- GET /audit (\"accounts.getAudit\"): the audit, for a principal of either kind
  that holds the permission :ADMIN.
- PUT /subjects/{subject_id}/state (\"accounts.replaceState\"): needs If-Match; an
  API token may not name active, nor its own subject (ADR 0014).
- POST /sessions (\"accounts.createSession\"), public: the sign-in, with a budget.

The handler factory of each is called with the service and the context of the
application, and answers the operation's stages."
  (list :operations
        (list (%operation :get "getStatus" "/status" #'%status-stages :public
                          :authentication :none)
              (%operation :get "getSession" "/session" #'%session-stages '(:authentication)
                          :authentication :required :principal :session)
              (%operation :get "getAudit" "/audit" #'%audit-stages '(:permission :admin)
                          :authentication :required)
              (%operation :put "replaceState" "/subjects/{subject_id}/state" #'%state-stages
                          '(:authentication)
                          :authentication :required :validator :required :body :json
                          :token-refused-when '(((:member-equals "state" "active"))
                                                ((:own-subject "subject_id"))))
              (%operation :post "createSession" "/sessions" #'%sign-in-stages :public
                          :authentication :none :body :json :budget :after-parse))))
