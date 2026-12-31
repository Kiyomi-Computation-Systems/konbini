(in-package #:konbini.service.koseki.http)

(defun %operation (method template name factory &key (kind :normal) (policy '(:authentication))
                                                  (request '()))
  "The data of the operation accounts.NAME, which authenticates unless REQUEST says otherwise.
REQUEST is the rest of its :REQUEST declaration."
  (list :method method
        :template template
        :operation-id (concatenate 'string "accounts." name)
        :kind kind
        :policy policy
        :contract (concatenate 'string "accounts/" name)
        :request (if (getf request :authentication)
                     request
                     (list* :authentication :required request))
        :handler-factory factory))

(defun koseki-manifest ()
  "The route manifest of the capability accounts, as plain data for the application to read
(a fresh list on each call): the sign-in, public, with a budget admitted right after the parse; the
caller's own sessions; the caller's own account and password. Which take a session alone is ADR
0014's table. None takes an Idempotency-Key: one that is sent is ignored."
  (list :operations
        (list (%operation :post "/sessions" "createSession" #'sign-in-stages
                          :policy :public
                          :request '(:authentication :none :body :json :budget :after-parse))
              (%operation :get "/sessions" "listSessions" #'list-sessions-stages
                          :request '(:query ("limit" "cursor")))
              (%operation :get "/sessions/current" "getCurrentSession" #'current-session-stages
                          :request '(:principal :session))
              (%operation :post "/sessions/current/rotation" "rotateSession" #'rotate-session-stages
                          :request '(:principal :session))
              (%operation :delete "/sessions/{session_id}" "deleteSession" #'delete-session-stages
                          :request '(:principal :session))
              (%operation :get "/me" "getOwnAccount" #'own-account-stages)
              (%operation :patch "/me" "updateOwnAccount" #'update-own-account-stages
                          :request '(:body :merge-patch :validator :required))
              (%operation :put "/me/password" "changePassword" #'change-password-stages
                          :request '(:principal :session :body :json :budget :after-validation)))))

(defun koseki-administration-manifest ()
  "The manifest of the group of accounts in the administration capability (ADR 0014,
\"Administration API\"), as KOSEKI-MANIFEST gives the other. Every operation needs the permission
:ADMIN. The rules of updateSubject are those of ADR 0014, \"Operations that require a session\": a
token may not grant admin to anyone, nor name its own subject's login name or permissions."
  (flet ((operation (method template name factory request)
           (%operation method template name factory
                       :kind :administration :policy '(:permission :admin) :request request)))
    (list :operations
          (list (operation :get "/subjects" "listSubjects" #'list-subjects-stages
                           '(:query ("limit" "cursor" "state" "login_name")))
                (operation :get "/subjects/{subject_id}" "getSubject" #'subject-stages '())
                (operation :patch "/subjects/{subject_id}" "updateSubject" #'update-subject-stages
                           '(:body :merge-patch :validator :required
                             :token-refused-when
                             (((:member-contains "permissions" "admin"))
                              ((:own-subject "subject_id") (:member-present "login_name"))
                              ((:own-subject "subject_id") (:member-present "permissions")))))))))
