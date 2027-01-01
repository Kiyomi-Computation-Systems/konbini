(defpackage #:konbini.service.koseki.http
  (:documentation "The HTTP facet of konbini.service.koseki: the authenticator, the session cookie
and the operations of the capability accounts and of its group in the administration capability.
Loading this system registers nothing: the application reads the manifests and the fragments.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http
                #:collection-envelope #:created-response #:encode-cursor #:if-match?
                #:make-body-validator #:make-cursor-scope #:make-entity-tag #:make-operation-stages
                #:make-refusal #:make-validation-issue #:no-content-response #:outcome-refusal
                #:page-request-after #:page-request-limit #:read-page-request #:refusal?
                #:refusal-issues #:retrieval-response)
  (:import-from #:konbini.lib.idempotency
                #:make-keyed-request #:make-record-name #:make-stored-response
                #:stored-response-body #:stored-response-headers #:stored-response-status)
  (:import-from #:konbini.lib.identity #:context-subject-id)
  (:import-from #:konbini.lib.identity.constructor #:make-request-context)
  (:import-from #:konbini.lib.json
                #:format-wire-timestamp #:json-array? #:json-array-from-list
                #:json-object-from-alist #:json-object-get #:json-object-members #:json-object?
                #:parse-json #:parse-wire-timestamp #:wire-timestamp-malformed #:write-json)
  (:import-from #:konbini.lib.sqlite
                #:query-value #:with-pooled-connection #:with-write-transaction)
  (:import-from #:konbini.lib.uuidv7 #:uuidv7?)
  (:import-from #:konbini.service.koseki
                #:%require-unprinted #:koseki #:koseki-pool #:koseki-verifier-keys
                #:koseki-attempt-budget #:reserve-attempt! #:settle-attempt!
                #:make-password #:normalized-login-name #:hash-capacity-unavailable
                #:parse-credential #:credential-text #:wipe-credential!
                #:csrf-token #:csrf-token-matches?
                #:authenticate-session! #:remaining-session-seconds
                #:session-id #:session-subject #:session-permissions #:session-generation
                #:session-issued-at #:session-last-used-at
                #:service-now #:session-lifetimes #:log-service-event! #:sign-in!
                #:koseki-blocklist #:password-problem #:wipe-password!
                #:service-identifier #:%new-session-credential
                #:normalized-display-name
                #:list-sessions #:find-live-session #:rotate-session! #:revoke-session!
                #:account #:account-subject #:account-login-name #:account-display-name
                #:account-permissions #:account-state #:account-revision #:account-created-at
                #:account-updated-at
                #:find-account #:list-accounts #:replace-account!
                #:change-password! #:+stored-permissions+
                ;; WP28 to WP30
                #:new-credential #:setup-token-lifetime #:api-token-maximum
                #:look-up-keyed-request #:call-with-keyed-transaction
                #:setup-token #:setup-token-id #:setup-token-issued-at #:setup-token-expires-at
                #:setup-token-generation #:issue-setup-token! #:redeem-setup-token!
                #:api-token #:api-token-id #:api-token-subject #:api-token-label
                #:api-token-permissions #:api-token-issued-at #:api-token-last-used-at
                #:api-token-expires-at #:api-token-generation #:api-token-revoked-at
                #:api-token-state #:create-api-token! #:rotate-api-token! #:revoke-api-token!
                #:find-api-token #:list-api-tokens #:authenticate-api-token!
                #:provision-account! #:set-account-state!
                ;; WP32
                #:+audit-event-kinds+ #:audit-event #:audit-event-id #:audit-event-kind
                #:audit-event-outcome #:audit-event-subject #:audit-event-resource
                #:audit-event-actor #:audit-event-request-id #:audit-event-created-at
                #:list-audit-events
                ;; WP34 to WP37
                #:%not-built
                #:+deletion-trigger-texts+ #:+deletion-state-texts+ #:+participant-status-texts+
                #:deletion-participant-id #:deletion-participant-status
                #:deletion-operation #:deletion-operation-id #:deletion-operation-subject
                #:deletion-operation-trigger #:deletion-operation-state
                #:deletion-operation-reason #:deletion-operation-created-at
                #:deletion-operation-completed-at #:deletion-operation-participants
                #:find-deletion-operation #:list-deletion-operations #:find-tombstone
                #:request-deletion! #:delete-own-account! #:resume-deletion!
                #:service-deletion-participants
                #:deleted-account #:deleted-account-subject #:deleted-account-deleted-at)
  (:export #:koseki-manifest #:koseki-fragment
           ;; authentication.lisp
           #:koseki-authenticator #:presented-session-text
           ;; bearer.lisp, token-authentication.lisp
           #:presented-bearer-text #:token-answer
           ;; keyed.lisp, for every operation that takes an idempotency key
           #:koseki-gate #:stored-answer #:not-replayable-response #:replayed-answer
           #:record-answer
           ;; sign-in-route.lisp and what it answers
           #:admit-sign-in! #:sign-in-validator #:sign-in-stages #:session-body
           ;; cookie.lisp
           #:session-cookie #:cleared-session-cookie
           ;; the group of accounts in the administration capability
           #:koseki-administration-manifest #:koseki-administration-fragment
           ;; pages.lisp, for every list of this service
           #:list-page-scope #:read-list-page #:list-page-after #:list-page-answer
           #:path-identifier-issue
           ;; session-routes.lisp
           #:presented-session?
           ;; account-body.lisp and account-input.lisp
           #:account-body #:account-entity-tag #:account-changes-validator
           ;; password-route.lisp
           #:password-change-validator #:admit-password-change!
           ;; setup-token-routes.lisp
           #:setup-token-metadata #:issued-setup-token-body #:admit-redemption!
           #:redemption-validator
           ;; api-token-body.lisp
           #:api-token-metadata #:api-token-body #:api-token-creation-validator
           ;; subject-routes.lisp
           #:subject-creation-validator #:subject-state-validator
           ;; audit-routes.lisp
           #:audit-event-body
           ;; deletion-body.lisp, own-deletion-route.lisp and deletion-routes.lisp
           #:deletion-operation-body #:deletion-accepted-body #:own-deletion-validator
           #:delete-own-account-stages #:request-deletion-stages
           #:list-deletion-operations-stages #:deletion-operation-stages #:resume-deletion-stages))
