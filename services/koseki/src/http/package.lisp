(defpackage #:konbini.service.koseki.http
  (:documentation "The HTTP facet of konbini.service.koseki: the authenticator, the session cookie
and the operations of the capability accounts and of its group in the administration capability.
Loading this system registers nothing: the application reads the manifests and the fragments.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http
                #:collection-envelope #:created-response #:encode-cursor #:if-match?
                #:make-body-validator #:make-cursor-scope #:make-entity-tag #:make-operation-stages
                #:make-refusal #:make-validation-issue #:no-content-response #:outcome-refusal
                #:page-request-after #:page-request-limit #:read-page-request #:refusal-issues
                #:retrieval-response)
  (:import-from #:konbini.lib.identity #:context-subject-id)
  (:import-from #:konbini.lib.identity.constructor #:make-request-context)
  (:import-from #:konbini.lib.json
                #:format-wire-timestamp #:json-array? #:json-array-from-list
                #:json-object-from-alist #:json-object-get #:json-object?)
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
                #:change-password! #:+stored-permissions+)
  (:export #:koseki-manifest #:koseki-fragment
           ;; authentication.lisp
           #:koseki-authenticator #:presented-session-text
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
           #:password-change-validator #:admit-password-change!))
