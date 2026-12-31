(defpackage #:konbini.service.koseki.http
  (:documentation "The HTTP facet of konbini.service.koseki: the authenticator, the session cookie
and the operations of the capability accounts. Loading this system registers nothing: the
application reads the manifest and the fragment.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http
                #:created-response #:make-body-validator #:make-operation-stages #:make-refusal
                #:make-validation-issue)
  (:import-from #:konbini.lib.identity.constructor #:make-request-context)
  (:import-from #:konbini.lib.json
                #:format-wire-timestamp #:json-object-from-alist #:json-object-get #:json-object?)
  (:import-from #:konbini.lib.sqlite #:with-pooled-connection)
  (:import-from #:konbini.service.koseki
                #:%require-unprinted #:koseki #:koseki-pool #:koseki-verifier-keys
                #:koseki-attempt-budget #:reserve-attempt! #:settle-attempt!
                #:make-password #:normalized-login-name #:hash-capacity-unavailable
                #:parse-credential #:credential-text #:wipe-credential!
                #:csrf-token #:csrf-token-matches?
                #:authenticate-session! #:remaining-session-seconds
                #:session-id #:session-subject #:session-permissions #:session-generation
                #:session-issued-at #:session-last-used-at
                #:service-now #:session-lifetimes #:log-service-event! #:sign-in!)
  (:export #:koseki-manifest #:koseki-fragment
           ;; authentication.lisp
           #:koseki-authenticator #:presented-session-text
           ;; sign-in-route.lisp and what it answers
           #:admit-sign-in! #:sign-in-validator #:sign-in-stages #:session-body
           ;; cookie.lisp
           #:session-cookie #:cleared-session-cookie))
