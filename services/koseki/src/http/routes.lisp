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
caller's own sessions; the caller's own account, its password and its deletion; the redemption of a setup token,
public and budgeted as the sign-in is; the caller's own API tokens. Which take a session alone is
ADR 0014's table. An Idempotency-Key is taken where a token is made; every other operation ignores
one."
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
                          :request '(:principal :session :body :json :budget :after-validation))
              (%operation :post "/me/deletion" "deleteOwnAccount" #'delete-own-account-stages
                          :request '(:principal :session :body :json :budget :after-validation))
              (%operation :post "/password-setups/redemption" "redeemPasswordSetup"
                          #'redeem-password-setup-stages
                          :policy :public
                          :request '(:authentication :none :body :json :budget :after-parse))
              (%operation :get "/api-tokens" "listApiTokens" #'list-api-tokens-stages
                          :request '(:query ("limit" "cursor")))
              (%operation :post "/api-tokens" "createApiToken" #'create-api-token-stages
                          :request '(:principal :session :body :json :idempotency-key :accepted))
              (%operation :get "/api-tokens/{token_id}" "getApiToken" #'api-token-stages)
              (%operation :post "/api-tokens/{token_id}/rotation" "rotateApiToken"
                          #'rotate-api-token-stages
                          :request '(:principal :session :idempotency-key :accepted))
              (%operation :delete "/api-tokens/{token_id}" "deleteApiToken"
                          #'delete-api-token-stages
                          :request '(:principal :session)))))

(defun koseki-administration-manifest ()
  "The manifest of the group of accounts in the administration capability (ADR 0014,
\"Administration API\"), as KOSEKI-MANIFEST gives the other. Every operation needs the permission
:ADMIN. The rules for a token are those of ADR 0014, \"Operations that require a session\": it may
not grant admin to anyone, at the creation or later, nor name its own subject's login name or
permissions; it enables nobody and does not touch its own subject's state; it issues no setup token and
asks for no deletion, though it may resume one; and it revokes no session or token of its own subject."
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
                              ((:own-subject "subject_id") (:member-present "permissions")))))
                (operation :post "/subjects" "createSubject" #'create-subject-stages
                           '(:body :json :idempotency-key :accepted
                             :token-refused-when (((:member-contains "permissions" "admin")))))
                (operation :put "/subjects/{subject_id}/state" "replaceSubjectState"
                           #'replace-subject-state-stages
                           '(:body :json :validator :required
                             :token-refused-when (((:member-equals "state" "active"))
                                                  ((:own-subject "subject_id")))))
                (operation :post "/subjects/{subject_id}/password-setups" "createPasswordSetup"
                           #'create-password-setup-stages
                           '(:principal :session :idempotency-key :accepted))
                (operation :get "/subjects/{subject_id}/sessions" "listSubjectSessions"
                           #'list-subject-sessions-stages '(:query ("limit" "cursor")))
                (operation :delete "/subjects/{subject_id}/sessions/{session_id}"
                           "deleteSubjectSession" #'delete-subject-session-stages
                           '(:token-refused-when (((:own-subject "subject_id")))))
                (operation :get "/subjects/{subject_id}/api-tokens" "listSubjectApiTokens"
                           #'list-subject-api-tokens-stages '(:query ("limit" "cursor")))
                (operation :delete "/subjects/{subject_id}/api-tokens/{token_id}"
                           "deleteSubjectApiToken" #'delete-subject-api-token-stages
                           '(:token-refused-when (((:own-subject "subject_id")))))
                (operation :get "/audit-events" "listAuditEvents" #'list-audit-events-stages
                           '(:query ("limit" "cursor" "subject_id" "kind" "created_after"
                                     "created_before")))
                (operation :post "/subjects/{subject_id}/deletion" "requestDeletion"
                           #'request-deletion-stages
                           '(:principal :session :idempotency-key :accepted))
                (operation :get "/deletion-operations" "listDeletionOperations"
                           #'list-deletion-operations-stages '(:query ("limit" "cursor" "state")))
                (operation :get "/deletion-operations/{operation_id}" "getDeletionOperation"
                           #'deletion-operation-stages '())
                (operation :post "/deletion-operations/{operation_id}/resumption" "resumeDeletion"
                           #'resume-deletion-stages '(:idempotency-key :accepted))))))
