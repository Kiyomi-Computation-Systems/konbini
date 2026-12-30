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
runs. The CSRF token is of the private value that FAKE-KOSEKI-AUTHENTICATOR
passed; there is none when another authenticator did."
  (declare (ignore service context))
  (make-operation-stages
   :private-value? t
   :handler (lambda (context request input private)
              (declare (ignore context request input))
              (let ((csrf-token (getf private :csrf-token)))
                (list 200 '()
                      (json-object-from-alist
                       (list* (cons "authenticated" :true)
                              (and csrf-token (list (cons "csrf_token" csrf-token))))))))))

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
  "The values of the members NAMES of BODY, a JSON object, in that order, when each is
there and a string; else NIL."
  (let ((values (mapcar (lambda (name) (values (json-object-get body name))) names)))
    (and (every #'stringp values) values)))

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
   :validate (make-body-validator
              '("state")
              (lambda (context request body)
                (declare (ignore context request))
                (let ((state (first (%text-members body '("state")))))
                  (if (member state '("active" "disabled") :test #'equal)
                      (values :pass state)
                      (%invalid-body "The state is active or disabled.")))))
   :handler (lambda (context request state)
              (declare (ignore context request))
              (list 200 '() (json-object-from-alist (list (cons "state" state)))))))

(defparameter *sole-administrator-id* "0190f5a1-7c3e-7b21-9d44-0000000000ad"
  "The one subject that is the last administrator.")

(defun %administrator-stages (service context)
  "The end of a subject's role of administrator (Phase 3 plan, WP8): a 204 with
the entity tag of the subject as it now is, or, for the last administrator, the
service's own problem last_admin, which the fragment declares with its extension
member administrator_id. A fake keeps no
subject: the tag is made of its identifier."
  (declare (ignore service context))
  (make-operation-stages
   :handler (lambda (context request input)
              (declare (ignore context input))
              (let ((id (cdr (assoc "subject_id" (getf request :path-parameters)
                                    :test #'string=))))
                (if (string= id *sole-administrator-id*)
                    (make-refusal "last_admin" :members (list (cons "administrator_id" id)))
                    (no-content-response :entity-tag (make-entity-tag "subject" id 2)))))))

(defun %subject-stages (service context)
  "The deletion of a subject, an administrative operation: a 204, or the problem
last_admin of the ordinary fragment for the last administrator."
  (declare (ignore service context))
  (make-operation-stages
   :handler (lambda (context request input)
              (declare (ignore context input))
              (let ((id (cdr (assoc "subject_id" (getf request :path-parameters)
                                    :test #'string=))))
                (if (string= id *sole-administrator-id*)
                    (make-refusal "last_admin" :members (list (cons "administrator_id" id)))
                    (no-content-response))))))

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
     :validate (make-body-validator
                '("login_name" "password")
                (lambda (context request body)
                  (declare (ignore context request))
                  (let ((members (%text-members body '("login_name" "password"))))
                    (if members
                        (values :pass (second members))
                        (%invalid-body "A login name and a password are required.")))))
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
application to read (a fresh list on each call): six JSON operations.

- GET /status (\"accounts.getStatus\"), public: the number of accounts.
- GET /session (\"accounts.getSession\"): the session, for a session principal
  only, never an API token.
- GET /audit (\"accounts.getAudit\"): the audit, for a principal of either kind
  that holds the permission :ADMIN.
- PUT /subjects/{subject_id}/state (\"accounts.replaceState\"): needs If-Match; an
  API token may not name active, nor its own subject (ADR 0014).
- POST /sessions (\"accounts.createSession\"), public: the sign-in, with a budget.
- DELETE /subjects/{subject_id}/administrator (\"accounts.removeAdministrator\"):
  a 204 with an entity tag, or the service's own 409 last_admin.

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
                          :authentication :none :body :json :budget :after-parse)
              (%operation :delete "removeAdministrator" "/subjects/{subject_id}/administrator"
                          #'%administrator-stages '(:authentication)
                          :authentication :required))))

(defun %administrative (operation)
  "OPERATION, of %OPERATION, as one of the administration group."
  (list* :kind :administration (alexandria:remove-from-plist operation :kind)))

(defun fake-koseki-administration-manifest ()
  "The administrative manifest of accounts, as FAKE-KOSEKI-MANIFEST answers its
own. Its templates are relative to the group, /api/v1/admin/accounts.

- GET /session (\"accounts.getAdministratorSession\"): the session of an
  administrator, for a session principal only.
- DELETE /subjects/{subject_id} (\"accounts.deleteSubject\"): 204, or the
  service's own 409 last_admin."
  (list :operations
        (mapcar #'%administrative
                (list (%operation :get "getAdministratorSession" "/session" #'%session-stages
                                  '(:permission :admin)
                                  :authentication :required :principal :session)
                      (%operation :delete "deleteSubject" "/subjects/{subject_id}"
                                  #'%subject-stages '(:permission :admin)
                                  :authentication :required)))))
